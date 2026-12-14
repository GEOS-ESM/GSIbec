/*
 * gsi_persist_comm.c
 *
 * Production C MPI Persistent Communication Backends & Hardware-Agnostic
 * MPI/OpenMP Placement Auditor for NOAA/NCEP GSI general_sub2grid_mod.
 */

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif

#include <ctype.h>
#include <mpi.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#ifdef _OPENMP
#  include <omp.h>
#endif

#ifdef __linux__
#  include <dirent.h>
#  include <sched.h>
#  include <sys/syscall.h>
#  include <unistd.h>
#endif

/* Auto-detect MPI-4 MPI_Alltoallv_init or Open MPI 4.x MPIX_Alltoallv_init */
#if !defined(HAVE_MPI_ALLTOALLV_INIT)
#  if (defined(MPI_VERSION) && (MPI_VERSION >= 4)) || \
      (defined(OMPI_MAJOR_VERSION) && (OMPI_MAJOR_VERSION >= 5))
#    define HAVE_MPI_ALLTOALLV_INIT 1
#    define GSI_ALLTOALLV_INIT_FN   MPI_Alltoallv_init
#  elif defined(OMPI_MAJOR_VERSION) && (OMPI_MAJOR_VERSION == 4)
#    include <mpi-ext.h>
#    define HAVE_MPI_ALLTOALLV_INIT 1
#    define GSI_ALLTOALLV_INIT_FN   MPIX_Alltoallv_init
#  else
#    define HAVE_MPI_ALLTOALLV_INIT 0
#  endif
#endif

typedef struct GsiPersistHandle_s GsiPersistHandle;
typedef int (*gsi_step_fn_t)(GsiPersistHandle *h);

struct GsiPersistHandle_s {
    MPI_Comm     global_comm;
    MPI_Comm     local_comm;
    int          rank;
    int          size;
    int          mode;
    int         *is_local_rank;

    const void  *sendbuf;
    void        *recvbuf;

    MPI_Win      win;
    MPI_Aint     win_size;
    int          win_no_locks;
    int          win_is_separate;
    int          win_locked_all;
    int          owns_win;
    int          rma_batch_size;

    MPI_Aint    *sendcounts_bytes;
    MPI_Aint    *sdispls_bytes;
    MPI_Aint    *put_displs_bytes;

    int         *active_targets;
    int          num_active;
    int         *remote_targets;
    int          num_remote;
    int         *local_targets;
    int          num_local;

    MPI_Request *recv_reqs;
    int          num_recv_reqs;
    MPI_Request *send_reqs;
    int          num_send_reqs;
    MPI_Request *win_reqs;
    int         *win_orig_idx;
    int         *done_indices;
    int          p2p_win_size;
    int          p2p_tag;
    int          in_flight_sends;
    MPI_Request  coll_req;
    MPI_Datatype elem_type;

    gsi_step_fn_t start_fn;
    gsi_step_fn_t wait_fn;
};

static int g_gsi_p2p_tag = 31100;

/* -------------------------------------------------------------------------
 * Runtime Environment Query Helpers for Production Escape Hatches
 * ------------------------------------------------------------------------- */

/* GSI_SLAB_SPREAD: default 1 (enabled); set GSI_SLAB_SPREAD=0 to disable */
int gsi_env_slab_spread_f(void) {
    const char *v = getenv("GSI_SLAB_SPREAD");
    if (!v || !*v) return 1;
    if (strcmp(v, "0") == 0 || strcasecmp(v, "false") == 0 ||
        strcasecmp(v, "no") == 0 || strcasecmp(v, "off") == 0) {
        return 0;
    }
    return 1;
}

/*
 * GSI_SUB2GRID_MODE override:
 *   Returns -99 if unset (use caller's mode, e.g. GSI_COMM_AUTO = -1 or ALLTOALLV = 1)
 *   "auto"      -> -1
 *   "alltoallv" ->  1
 *   "p2p"       ->  3
 *   "rma_fence" ->  4
 *   "rma_hier"  ->  5
 *   "rma_lock"  ->  6
 *   "mpi4"      ->  7
 */
int gsi_env_comm_mode_f(void) {
    const char *v = getenv("GSI_SUB2GRID_MODE");
    if (!v || !*v) return -99;
    if (strcasecmp(v, "auto") == 0)      return -1;
    if (strcasecmp(v, "alltoallv") == 0) return 1;
    if (strcasecmp(v, "p2p") == 0)       return 3;
    if (strcasecmp(v, "rma_fence") == 0) return 4;
    if (strcasecmp(v, "rma_hier") == 0)  return 5;
    if (strcasecmp(v, "rma_lock") == 0)  return 6;
    if (strcasecmp(v, "mpi4") == 0)      return 7;
    return atoi(v);
}

static void prewarm_rdma_mr_cache(MPI_Comm comm,
                                  const char *sbuf, MPI_Aint total_send_b,
                                  char *rbuf, MPI_Aint total_recv_b)
{
    if (total_send_b < 32768 && total_recv_b < 32768) return;

    MPI_Info info;
    MPI_Info_create(&info);
    MPI_Info_set(info, "no_locks", "true");

    MPI_Win warm_win_s = MPI_WIN_NULL;
    MPI_Win warm_win_r = MPI_WIN_NULL;

    MPI_Win_create((void *)sbuf, (total_send_b > 0) ? total_send_b : 0, 1,
                   info, comm, &warm_win_s);
    MPI_Win_create((void *)rbuf, (total_recv_b > 0) ? total_recv_b : 0, 1,
                   info, comm, &warm_win_r);

    if (warm_win_s != MPI_WIN_NULL) MPI_Win_free(&warm_win_s);
    if (warm_win_r != MPI_WIN_NULL) MPI_Win_free(&warm_win_r);
    MPI_Info_free(&info);
}

/* -------------------------------------------------------------------------
 * Persistent P2P Non-Blocking Sliding-Window Engine (mode == 3)
 * ------------------------------------------------------------------------- */
static int p2p_start(GsiPersistHandle *h) {
    if (h->num_recv_reqs > 0) {
        MPI_Startall(h->num_recv_reqs, h->recv_reqs);
    }
    if (h->num_send_reqs == 0) {
        h->in_flight_sends = 0;
        return MPI_SUCCESS;
    }
    if (h->p2p_win_size <= 0 || h->num_send_reqs <= h->p2p_win_size) {
        MPI_Startall(h->num_send_reqs, h->send_reqs);
        h->in_flight_sends = h->num_send_reqs;
        return MPI_SUCCESS;
    }

    int W = h->p2p_win_size;
    MPI_Startall(W, h->send_reqs);
    for (int s = 0; s < W; s++) {
        h->win_reqs[s]     = h->send_reqs[s];
        h->win_orig_idx[s] = s;
    }

    int next_send = W;
    while (next_send < h->num_send_reqs) {
        int outcount = 0;
        MPI_Testsome(W, h->win_reqs, &outcount, h->done_indices, MPI_STATUSES_IGNORE);

        if (outcount == MPI_UNDEFINED) break;

        if (outcount == 0) {
            int flag = 0;
            MPI_Iprobe(MPI_ANY_SOURCE, h->p2p_tag, h->global_comm, &flag, MPI_STATUS_IGNORE);
            if (h->num_recv_reqs > 0) {
                int r_done = 0;
                MPI_Testany(h->num_recv_reqs, h->recv_reqs, &r_done, &flag, MPI_STATUS_IGNORE);
            }
            continue;
        }

        for (int i = 0; i < outcount; i++) {
            int slot     = h->done_indices[i];
            int prev_idx = h->win_orig_idx[slot];
            h->send_reqs[prev_idx] = h->win_reqs[slot];

            if (next_send < h->num_send_reqs) {
                MPI_Start(&h->send_reqs[next_send]);
                h->win_reqs[slot]     = h->send_reqs[next_send];
                h->win_orig_idx[slot] = next_send;
                next_send++;
            } else {
                h->win_reqs[slot]     = MPI_REQUEST_NULL;
                h->win_orig_idx[slot] = -1;
            }
        }
    }

    h->in_flight_sends = W;
    return MPI_SUCCESS;
}

static int p2p_wait(GsiPersistHandle *h) {
    if (h->num_send_reqs > 0) {
        if (h->p2p_win_size <= 0 || h->num_send_reqs <= h->p2p_win_size) {
            MPI_Waitall(h->num_send_reqs, h->send_reqs, MPI_STATUSES_IGNORE);
        } else if (h->in_flight_sends > 0) {
            int sends_done = 0, recvs_done = (h->num_recv_reqs == 0) ? 1 : 0;
            while (!sends_done || !recvs_done) {
                if (!sends_done) {
                    MPI_Testall(h->in_flight_sends, h->win_reqs, &sends_done, MPI_STATUSES_IGNORE);
                }
                if (!recvs_done) {
                    MPI_Testall(h->num_recv_reqs, h->recv_reqs, &recvs_done, MPI_STATUSES_IGNORE);
                }
            }
            for (int s = 0; s < h->in_flight_sends; s++) {
                int orig = h->win_orig_idx[s];
                if (orig >= 0) {
                    h->send_reqs[orig] = h->win_reqs[s];
                }
            }
            h->in_flight_sends = 0;
            return MPI_SUCCESS;
        }
    }
    if (h->num_recv_reqs > 0) {
        MPI_Waitall(h->num_recv_reqs, h->recv_reqs, MPI_STATUSES_IGNORE);
    }
    return MPI_SUCCESS;
}

/* -------------------------------------------------------------------------
 * Persistent RMA Fence, Hierarchy & Lock Engines (modes 4, 5, 6)
 * ------------------------------------------------------------------------- */
static int rma_fence_start(GsiPersistHandle *h) {
    const char *sbuf = (const char *)h->sendbuf;
    MPI_Win_fence(MPI_MODE_NOPRECEDE, h->win);
    for (int k = 0; k < h->num_active; k++) {
        int p   = h->active_targets[k];
        int cnt = (int)h->sendcounts_bytes[p];
        MPI_Put(sbuf + h->sdispls_bytes[p], cnt, MPI_BYTE,
                p, h->put_displs_bytes[p], cnt, MPI_BYTE, h->win);
    }
    return MPI_SUCCESS;
}

static int rma_hier_start(GsiPersistHandle *h) {
    const char *sbuf = (const char *)h->sendbuf;
    MPI_Win_fence(MPI_MODE_NOPRECEDE, h->win);
    for (int k = 0; k < h->num_remote; k++) {
        int p   = h->remote_targets[k];
        int cnt = (int)h->sendcounts_bytes[p];
        MPI_Put(sbuf + h->sdispls_bytes[p], cnt, MPI_BYTE,
                p, h->put_displs_bytes[p], cnt, MPI_BYTE, h->win);
    }
    for (int k = 0; k < h->num_local; k++) {
        int p   = h->local_targets[k];
        int cnt = (int)h->sendcounts_bytes[p];
        MPI_Put(sbuf + h->sdispls_bytes[p], cnt, MPI_BYTE,
                p, h->put_displs_bytes[p], cnt, MPI_BYTE, h->win);
    }
    return MPI_SUCCESS;
}

static int rma_fence_wait(GsiPersistHandle *h) {
    return MPI_Win_fence(MPI_MODE_NOPUT | MPI_MODE_NOSUCCEED, h->win);
}

static int rma_lock_start(GsiPersistHandle *h) {
    const char *sbuf = (const char *)h->sendbuf;
    const int batch  = h->rma_batch_size;

    MPI_Barrier(h->global_comm);
    if (h->win_is_separate) {
        MPI_Win_sync(h->win);
    }

    if (batch <= 0) {
        for (int k = 0; k < h->num_active; k++) {
            int p   = h->active_targets[k];
            int cnt = (int)h->sendcounts_bytes[p];
            MPI_Put(sbuf + h->sdispls_bytes[p], cnt, MPI_BYTE,
                    p, h->put_displs_bytes[p], cnt, MPI_BYTE, h->win);
        }
    } else {
        for (int k = 0; k < h->num_active; k++) {
            int p   = h->active_targets[k];
            int cnt = (int)h->sendcounts_bytes[p];
            MPI_Put(sbuf + h->sdispls_bytes[p], cnt, MPI_BYTE,
                    p, h->put_displs_bytes[p], cnt, MPI_BYTE, h->win);
            if (((k + 1) % batch == 0) && (k + 1 < h->num_active)) {
                MPI_Win_flush_local_all(h->win);
            }
        }
    }
    return MPI_SUCCESS;
}

static int rma_lock_wait(GsiPersistHandle *h) {
    MPI_Win_flush_all(h->win);
    MPI_Barrier(h->global_comm);
    if (h->win_is_separate) {
        MPI_Win_sync(h->win);
    }
    return MPI_SUCCESS;
}

#if HAVE_MPI_ALLTOALLV_INIT
static int mpi4_coll_start(GsiPersistHandle *h) {
    return MPI_Start(&h->coll_req);
}

static int mpi4_coll_wait(GsiPersistHandle *h) {
    return MPI_Wait(&h->coll_req, MPI_STATUS_IGNORE);
}
#endif

int gsi_persist_has_mpi4_f(void) {
    return HAVE_MPI_ALLTOALLV_INIT;
}

void *gsi_persist_alloc_bytes(size_t nbytes) {
    MPI_Aint sz = (MPI_Aint)(nbytes > 0 ? nbytes : 64);
    void *ptr = NULL;
    MPI_Alloc_mem(sz, MPI_INFO_NULL, &ptr);
    return ptr;
}

void gsi_persist_free_bytes(void *ptr) {
    if (ptr) {
        MPI_Free_mem(ptr);
    }
}

int gsi_persist_init_f(
    int f_comm, int mode, int p2p_throttle, int elem_bytes,
    const void *sendbuf, const int *sendcounts, const int *sdispls,
    void *recvbuf, const int *recvcounts, const int *rdispls,
    void **handle_out)
{
    MPI_Comm parent_comm = MPI_Comm_f2c((MPI_Fint)f_comm);
    GsiPersistHandle *h  = (GsiPersistHandle *)calloc(1, sizeof(GsiPersistHandle));

    h->global_comm    = parent_comm;
    h->local_comm     = MPI_COMM_NULL;
    h->win            = MPI_WIN_NULL;
    h->coll_req       = MPI_REQUEST_NULL;
    h->elem_type      = MPI_DATATYPE_NULL;
    h->win_locked_all = 0;

    MPI_Comm_rank(h->global_comm, &h->rank);
    MPI_Comm_size(h->global_comm, &h->size);
    h->mode          = mode;
    h->sendbuf       = sendbuf;
    h->recvbuf       = recvbuf;

    int P    = h->size;
    int rank = h->rank;

    if (mode == 7) {
#if HAVE_MPI_ALLTOALLV_INIT
        MPI_Type_contiguous(elem_bytes, MPI_BYTE, &h->elem_type);
        MPI_Type_commit(&h->elem_type);

        GSI_ALLTOALLV_INIT_FN(sendbuf, sendcounts, sdispls, h->elem_type,
                              recvbuf, recvcounts, rdispls, h->elem_type,
                              h->global_comm, MPI_INFO_NULL, &h->coll_req);

        h->start_fn = mpi4_coll_start;
        h->wait_fn  = mpi4_coll_wait;
        *handle_out = (void *)h;
        return MPI_SUCCESS;
#else
        free(h);
        *handle_out = NULL;
        return MPI_ERR_UNSUPPORTED_OPERATION;
#endif
    }

    if (mode == 3) {
        int tag = g_gsi_p2p_tag++;
        if (g_gsi_p2p_tag > 32700) g_gsi_p2p_tag = 31100;
        h->p2p_tag = tag;

        const char *sbuf = (const char *)sendbuf;
        char       *rbuf = (char *)recvbuf;

        int n_send = 0, n_recv = 0;
        MPI_Aint max_send_b   = 0;
        MPI_Aint total_send_b = 0;
        MPI_Aint total_recv_b = 0;

        for (int p = 0; p < P; p++) {
            if (sendcounts[p] > 0) {
                n_send++;
                MPI_Aint cb  = (MPI_Aint)sendcounts[p] * (MPI_Aint)elem_bytes;
                MPI_Aint end = (MPI_Aint)sdispls[p]    * (MPI_Aint)elem_bytes + cb;
                if (cb > max_send_b)    max_send_b   = cb;
                if (end > total_send_b) total_send_b = end;
            }
            if (recvcounts[p] > 0) {
                n_recv++;
                MPI_Aint cb  = (MPI_Aint)recvcounts[p] * (MPI_Aint)elem_bytes;
                MPI_Aint end = (MPI_Aint)rdispls[p]    * (MPI_Aint)elem_bytes + cb;
                if (end > total_recv_b) total_recv_b = end;
            }
        }

        MPI_Aint glob_max_send_b = 0;
        MPI_Allreduce(&max_send_b, &glob_max_send_b, 1, MPI_AINT, MPI_MAX, h->global_comm);
        if (glob_max_send_b >= 32768) {
            prewarm_rdma_mr_cache(h->global_comm, sbuf, total_send_b, rbuf, total_recv_b);
        }

        h->num_recv_reqs = n_recv;
        h->num_send_reqs = n_send;
        h->recv_reqs = (MPI_Request *)malloc((size_t)(n_recv > 0 ? n_recv : 1) * sizeof(MPI_Request));
        h->send_reqs = (MPI_Request *)malloc((size_t)(n_send > 0 ? n_send : 1) * sizeof(MPI_Request));
        h->recv_reqs[0] = MPI_REQUEST_NULL;
        h->send_reqs[0] = MPI_REQUEST_NULL;

        int r_idx = 0;
        for (int step = 0; step < P; step++) {
            int src = (rank - step + P) % P;
            if (recvcounts[src] > 0) {
                int cnt_b = recvcounts[src] * elem_bytes;
                MPI_Aint disp_b = (MPI_Aint)rdispls[src] * (MPI_Aint)elem_bytes;
                MPI_Recv_init(rbuf + disp_b, cnt_b, MPI_BYTE, src, tag,
                              h->global_comm, &h->recv_reqs[r_idx++]);
            }
        }

        int s_idx = 0;
        for (int step = 0; step < P; step++) {
            int dst = (rank + step) % P;
            if (sendcounts[dst] > 0) {
                int cnt_b = sendcounts[dst] * elem_bytes;
                MPI_Aint disp_b = (MPI_Aint)sdispls[dst] * (MPI_Aint)elem_bytes;
                MPI_Send_init(sbuf + disp_b, cnt_b, MPI_BYTE, dst, tag,
                              h->global_comm, &h->send_reqs[s_idx++]);
            }
        }

        int eff_win = p2p_throttle;
        if (eff_win > 0 && max_send_b >= 32768 && eff_win < 64) {
            eff_win = 64;
        }

        if (eff_win > 0 && n_send > eff_win) {
            h->p2p_win_size = eff_win;
            h->win_reqs     = (MPI_Request *)malloc((size_t)eff_win * sizeof(MPI_Request));
            h->win_orig_idx = (int *)malloc((size_t)eff_win * sizeof(int));
            h->done_indices = (int *)malloc((size_t)eff_win * sizeof(int));
        } else {
            h->p2p_win_size = 0;
        }

        h->start_fn = p2p_start;
        h->wait_fn  = p2p_wait;
        *handle_out = (void *)h;
        return MPI_SUCCESS;
    }

    int no_locks = (mode == 6) ? 0 : 1;
    h->owns_win       = 1;
    h->win_no_locks   = no_locks;
    h->rma_batch_size = 0;
    const char *env_batch = getenv("GSI_RMA_BATCH_SIZE");
    if (env_batch && *env_batch) {
        int bval = atoi(env_batch);
        if (bval > 0) h->rma_batch_size = bval;
    }

    h->sendcounts_bytes = (MPI_Aint *)malloc((size_t)P * sizeof(MPI_Aint));
    h->sdispls_bytes    = (MPI_Aint *)malloc((size_t)P * sizeof(MPI_Aint));
    h->put_displs_bytes = (MPI_Aint *)malloc((size_t)P * sizeof(MPI_Aint));
    h->active_targets   = (int *)malloc((size_t)P * sizeof(int));
    h->num_active       = 0;

    MPI_Aint *rdispls_bytes  = (MPI_Aint *)malloc((size_t)P * sizeof(MPI_Aint));
    MPI_Aint *recv_bytes_arr = (MPI_Aint *)malloc((size_t)P * sizeof(MPI_Aint));

    MPI_Aint total_recv_bytes = 0;
    for (int i = 0; i < P; i++) {
        h->sendcounts_bytes[i] = (MPI_Aint)sendcounts[i] * (MPI_Aint)elem_bytes;
        h->sdispls_bytes[i]    = (MPI_Aint)sdispls[i]    * (MPI_Aint)elem_bytes;
        recv_bytes_arr[i]      = (MPI_Aint)recvcounts[i] * (MPI_Aint)elem_bytes;
        rdispls_bytes[i]       = (MPI_Aint)rdispls[i]    * (MPI_Aint)elem_bytes;

        MPI_Aint end_b = rdispls_bytes[i] + recv_bytes_arr[i];
        if (end_b > total_recv_bytes) total_recv_bytes = end_b;
    }

    for (int step = 0; step < P; step++) {
        int p = (rank + step) % P;
        if (h->sendcounts_bytes[p] > 0) {
            h->active_targets[h->num_active++] = p;
        }
    }

    MPI_Aint min_sz = 0, max_sz = 0;
    MPI_Allreduce(&total_recv_bytes, &min_sz, 1, MPI_AINT, MPI_MIN, h->global_comm);
    MPI_Allreduce(&total_recv_bytes, &max_sz, 1, MPI_AINT, MPI_MAX, h->global_comm);

    MPI_Info win_info;
    MPI_Info_create(&win_info);
    MPI_Info_set(win_info, "accumulate_ops", "same_op_no_op");
    MPI_Info_set(win_info, "same_disp_unit", "true");
    if (min_sz == max_sz) {
        MPI_Info_set(win_info, "same_size", "true");
    }
    if (no_locks) {
        MPI_Info_set(win_info, "no_locks", "true");
    }

    void *win_ptr = (total_recv_bytes > 0) ? recvbuf : MPI_BOTTOM;
    MPI_Win_create(win_ptr, total_recv_bytes, 1, win_info, h->global_comm, &h->win);
    MPI_Info_free(&win_info);
    h->win_size = total_recv_bytes;

    int *model_ptr = NULL;
    int attr_flag  = 0;
    MPI_Win_get_attr(h->win, MPI_WIN_MODEL, &model_ptr, &attr_flag);
    h->win_is_separate = (attr_flag && model_ptr && *model_ptr == MPI_WIN_SEPARATE) ? 1 : 0;

    MPI_Alltoall(rdispls_bytes, 1, MPI_AINT,
                 h->put_displs_bytes, 1, MPI_AINT, h->global_comm);

    free(rdispls_bytes);
    free(recv_bytes_arr);

    if (mode == 5) {
        MPI_Comm_split_type(h->global_comm, MPI_COMM_TYPE_SHARED, rank,
                            MPI_INFO_NULL, &h->local_comm);
        int local_size = 0;
        MPI_Comm_size(h->local_comm, &local_size);

        MPI_Group global_grp, local_grp;
        MPI_Comm_group(h->global_comm, &global_grp);
        MPI_Comm_group(h->local_comm, &local_grp);

        int *local_ranks  = (int *)malloc((size_t)local_size * sizeof(int));
        int *global_ranks = (int *)malloc((size_t)local_size * sizeof(int));
        for (int i = 0; i < local_size; i++) local_ranks[i] = i;
        MPI_Group_translate_ranks(local_grp, local_size, local_ranks, global_grp, global_ranks);

        h->is_local_rank = (int *)calloc((size_t)P, sizeof(int));
        for (int i = 0; i < local_size; i++) {
            if (global_ranks[i] >= 0 && global_ranks[i] < P) {
                h->is_local_rank[global_ranks[i]] = 1;
            }
        }
        free(local_ranks);
        free(global_ranks);
        MPI_Group_free(&local_grp);
        MPI_Group_free(&global_grp);

        h->remote_targets = (int *)malloc((size_t)P * sizeof(int));
        h->local_targets  = (int *)malloc((size_t)P * sizeof(int));
        h->num_remote     = 0;
        h->num_local      = 0;
        for (int k = 0; k < h->num_active; k++) {
            int p = h->active_targets[k];
            if (h->is_local_rank[p]) h->local_targets[h->num_local++]   = p;
            else                     h->remote_targets[h->num_remote++] = p;
        }
        h->start_fn = rma_hier_start;
        h->wait_fn  = rma_fence_wait;
    } else if (mode == 6) {
        MPI_Win_lock_all(MPI_MODE_NOCHECK, h->win);
        h->win_locked_all = 1;
        MPI_Barrier(h->global_comm);
        h->start_fn = rma_lock_start;
        h->wait_fn  = rma_lock_wait;
    } else {
        h->start_fn = rma_fence_start;
        h->wait_fn  = rma_fence_wait;
    }

    *handle_out = (void *)h;
    return MPI_SUCCESS;
}

int gsi_persist_exec_f(void *handle_ptr) {
    if (!handle_ptr) return MPI_ERR_ARG;
    GsiPersistHandle *h = (GsiPersistHandle *)handle_ptr;
    int rc = h->start_fn(h);
    if (rc != MPI_SUCCESS) return rc;
    return h->wait_fn(h);
}

void gsi_persist_free_f(void **handle_ptr) {
    if (!handle_ptr || !*handle_ptr) return;
    GsiPersistHandle *h = (GsiPersistHandle *)(*handle_ptr);

    if (h->coll_req != MPI_REQUEST_NULL) {
        MPI_Request_free(&h->coll_req);
        h->coll_req = MPI_REQUEST_NULL;
    }
    if (h->elem_type != MPI_DATATYPE_NULL) {
        MPI_Type_free(&h->elem_type);
        h->elem_type = MPI_DATATYPE_NULL;
    }
    if (h->recv_reqs) {
        for (int i = 0; i < h->num_recv_reqs; i++) {
            if (h->recv_reqs[i] != MPI_REQUEST_NULL) {
                MPI_Request_free(&h->recv_reqs[i]);
            }
        }
    }
    if (h->send_reqs) {
        for (int i = 0; i < h->num_send_reqs; i++) {
            if (h->send_reqs[i] != MPI_REQUEST_NULL) {
                MPI_Request_free(&h->send_reqs[i]);
            }
        }
    }
    if (h->owns_win && h->win != MPI_WIN_NULL) {
        if (h->win_locked_all) {
            MPI_Win_unlock_all(h->win);
            h->win_locked_all = 0;
        }
        MPI_Win_free(&h->win);
        h->win      = MPI_WIN_NULL;
        h->owns_win = 0;
    }
    if (h->local_comm != MPI_COMM_NULL) {
        MPI_Comm_free(&h->local_comm);
        h->local_comm = MPI_COMM_NULL;
    }
    h->global_comm = MPI_COMM_NULL;

    free(h->is_local_rank);
    free(h->sendcounts_bytes);
    free(h->sdispls_bytes);
    free(h->put_displs_bytes);
    free(h->active_targets);
    free(h->remote_targets);
    free(h->local_targets);
    free(h->recv_reqs);
    free(h->send_reqs);
    free(h->win_reqs);
    free(h->win_orig_idx);
    free(h->done_indices);
    free(h);
    *handle_ptr = NULL;
}

/* -------------------------------------------------------------------------
 * Hardware-Agnostic MPI + OpenMP Placement & Pinning Auditor
 * ------------------------------------------------------------------------- */
#ifdef __linux__

static void gsi_get_cpu_and_numa(int *cpu_out, int *numa_out) {
    unsigned int u_cpu = 0, u_node = 0;

#if defined(SYS_getcpu)
    if (syscall(SYS_getcpu, &u_cpu, &u_node, NULL) == 0) {
        *cpu_out  = (int)u_cpu;
        *numa_out = (int)u_node;
        return;
    }
#endif

    int cpu = sched_getcpu();
    *cpu_out  = cpu;
    *numa_out = -1;
    if (cpu < 0) return;

    char dirpath[128];
    snprintf(dirpath, sizeof(dirpath), "/sys/devices/system/cpu/cpu%d", cpu);
    DIR *d = opendir(dirpath);
    if (!d) return;

    struct dirent *ent;
    while ((ent = readdir(d)) != NULL) {
        if (strncmp(ent->d_name, "node", 4) == 0 && isdigit((unsigned char)ent->d_name[4])) {
            *numa_out = atoi(ent->d_name + 4);
            break;
        }
    }
    closedir(d);
}

static int gsi_parse_cpulist_file(const char *path, int *out_cpus, int max_out) {
    FILE *fp = fopen(path, "r");
    if (!fp) return 0;

    char buf[4096];
    if (!fgets(buf, sizeof(buf), fp)) {
        fclose(fp);
        return 0;
    }
    fclose(fp);

    int count = 0;
    const char *p = buf;
    while (*p) {
        while (*p && !isdigit((unsigned char)*p)) p++;
        if (!*p) break;
        int start = (int)strtol(p, (char **)&p, 10);
        int end   = start;
        if (*p == '-') {
            p++;
            end = (int)strtol(p, (char **)&p, 10);
        }
        for (int c = start; c <= end; c++) {
            if (out_cpus && count < max_out) out_cpus[count] = c;
            count++;
        }
    }
    return count;
}

static int gsi_physical_core_leader(int cpu, int *smt_way_out) {
    if (cpu < 0) {
        if (smt_way_out) *smt_way_out = 1;
        return -1;
    }
    char path[160];
    snprintf(path, sizeof(path),
             "/sys/devices/system/cpu/cpu%d/topology/thread_siblings_list", cpu);
    int sibs[16];
    int n_sibs = gsi_parse_cpulist_file(path, sibs, 16);
    if (n_sibs <= 0) {
        if (smt_way_out) *smt_way_out = 1;
        return cpu;
    }
    int leader = sibs[0];
    for (int i = 1; i < n_sibs && i < 16; i++) {
        if (sibs[i] < leader) leader = sibs[i];
    }
    if (smt_way_out) *smt_way_out = n_sibs;
    return leader;
}

static int gsi_cmp_int(const void *a, const void *b) {
    int ia = *(const int *)a;
    int ib = *(const int *)b;
    return (ia > ib) - (ia < ib);
}

static void gsi_print_dynamic_pals_cpulist(int world_size, int ppn, int nthreads) {
    DIR *d = opendir("/sys/devices/system/node");
    if (!d) return;

    int *numa_ids = NULL;
    int n_alloc = 0, n_numas = 0;
    struct dirent *ent;
    while ((ent = readdir(d)) != NULL) {
        if (strncmp(ent->d_name, "node", 4) == 0 && isdigit((unsigned char)ent->d_name[4])) {
            int nid = atoi(ent->d_name + 4);
            char clist_path[160];
            snprintf(clist_path, sizeof(clist_path),
                     "/sys/devices/system/node/node%d/cpulist", nid);
            if (gsi_parse_cpulist_file(clist_path, NULL, 0) > 0) {
                if (n_numas == n_alloc) {
                    n_alloc  = (n_alloc == 0) ? 16 : n_alloc * 2;
                    numa_ids = (int *)realloc(numa_ids, (size_t)n_alloc * sizeof(int));
                }
                numa_ids[n_numas++] = nid;
            }
        }
    }
    closedir(d);

    if (n_numas <= 0 || ppn <= 0 || nthreads <= 0) {
        free(numa_ids);
        return;
    }
    qsort(numa_ids, (size_t)n_numas, sizeof(int), gsi_cmp_int);

    int base_ranks_per_numa = ppn / n_numas;
    int rem_ranks           = ppn % n_numas;

    printf("     CPU_LIST=\"");
    int printed_ranks = 0;
    int feasible      = 1;

    for (int i = 0; i < n_numas; i++) {
        int ranks_here = base_ranks_per_numa + ((i < rem_ranks) ? 1 : 0);
        if (ranks_here == 0) continue;

        char clist_path[160];
        snprintf(clist_path, sizeof(clist_path),
                 "/sys/devices/system/node/node%d/cpulist", numa_ids[i]);
        int n_logical = gsi_parse_cpulist_file(clist_path, NULL, 0);
        int *lcpus    = (int *)malloc((size_t)(n_logical > 0 ? n_logical : 1) * sizeof(int));
        gsi_parse_cpulist_file(clist_path, lcpus, n_logical);

        int n_phys = 0;
        for (int k = 0; k < n_logical; k++) {
            if (gsi_physical_core_leader(lcpus[k], NULL) == lcpus[k]) {
                lcpus[n_phys++] = lcpus[k];
            }
        }

        if (ranks_here * nthreads > n_phys) {
            feasible = 0;
            free(lcpus);
            break;
        }

        for (int r = 0; r < ranks_here; r++) {
            int c0 = lcpus[r * nthreads];
            int c1 = lcpus[r * nthreads + nthreads - 1];
            if (printed_ranks > 0) printf(":");
            if (c1 == c0 + nthreads - 1) {
                printf("%d-%d", c0, c1);
            } else {
                for (int t = 0; t < nthreads; t++) {
                    printf("%s%d", (t > 0) ? "," : "", lcpus[r * nthreads + t]);
                }
            }
            printed_ranks++;
        }
        free(lcpus);
    }

    if (feasible && printed_ranks == ppn) {
        printf("\"\n     mpiexec -n %d -ppn %d --cpu-bind list:${CPU_LIST} ...\n",
               world_size, ppn);
    } else {
        printf("\"\n     # Note: %d ppn x %d threads cannot pack cleanly inside %d NUMA domains without straddling.\n",
               ppn, nthreads, n_numas);
        printf("     # Consider ppn=%d (1 rank/NUMA) or ppn=%d (2 ranks/NUMA) with --cpu-bind core --depth <thr>.\n",
               n_numas, 2 * n_numas);
    }

    free(numa_ids);
}

#endif /* __linux__ */

void gsi_audit_placement_f(int f_comm, int auto_fix_threads, int verbose,
                           int *local_ppn_out, int *pinning_ok_out, int *rec_mode_out)
{
    MPI_Comm comm = MPI_Comm_f2c((MPI_Fint)f_comm);
    int world_rank = 0, world_size = 1;
    MPI_Comm_rank(comm, &world_rank);
    MPI_Comm_size(comm, &world_size);

    /* Runtime control: GSI_AUDIT_PINNING = 0 (silent), 1 (default: audit + auto-heal), 2 (warn only) */
    const char *env_audit = getenv("GSI_AUDIT_PINNING");
    if (env_audit && *env_audit) {
        int aval = atoi(env_audit);
        if (aval == 0) {
            verbose          = 0;
            auto_fix_threads = 0;
        } else if (aval == 2) {
            auto_fix_threads = 0;
        }
    }

    MPI_Comm node_comm = MPI_COMM_NULL;
    MPI_Comm_split_type(comm, MPI_COMM_TYPE_SHARED, world_rank, MPI_INFO_NULL, &node_comm);
    int local_rank = 0, local_ppn = 1;
    MPI_Comm_rank(node_comm, &local_rank);
    MPI_Comm_size(node_comm, &local_ppn);

#if !defined(__linux__)
    int g_max_ppn = local_ppn;
    MPI_Allreduce(&local_ppn, &g_max_ppn, 1, MPI_INT, MPI_MAX, comm);
    MPI_Comm_free(&node_comm);
    *local_ppn_out  = g_max_ppn;
    *pinning_ok_out = 1;
    *rec_mode_out   = (g_max_ppn <= 12) ? 3 : 1;
    (void)auto_fix_threads;
    (void)verbose;
    (void)world_size;
    return;
#else
    int hw_logical_cpus = (int)sysconf(_SC_NPROCESSORS_ONLN);
    if (hw_logical_cpus < 1) hw_logical_cpus = 1;
    int max_cpus = (hw_logical_cpus > 1024) ? hw_logical_cpus * 2 : 1024;
    size_t setsize = CPU_ALLOC_SIZE(max_cpus);

    int smt_ways = 1;
    (void)gsi_physical_core_leader(0, &smt_ways);
    if (smt_ways < 1) smt_ways = 1;
    int hw_phys_cores = hw_logical_cpus / smt_ways;
    if (hw_phys_cores < 1) hw_phys_cores = hw_logical_cpus;

#ifdef _OPENMP
    int nthreads = omp_get_max_threads();
#else
    int nthreads = 1;
    const char *env_omp = getenv("OMP_NUM_THREADS");
    if (env_omp && *env_omp) nthreads = atoi(env_omp);
#endif
    if (nthreads < 1) nthreads = 1;

    cpu_set_t *rank_mask = CPU_ALLOC(max_cpus);
    CPU_ZERO_S(setsize, rank_mask);
    sched_getaffinity(0, setsize, rank_mask);
    int rank_mask_width = CPU_COUNT_S(setsize, rank_mask);

    int auto_pinned = 0;
#ifdef _OPENMP
    if (auto_fix_threads && nthreads > 1 &&
        (rank_mask_width == nthreads || rank_mask_width == nthreads * smt_ways)) {
        int any_unpinned = 0;
        #pragma omp parallel reduction(|:any_unpinned)
        {
            cpu_set_t *tmask = CPU_ALLOC(max_cpus);
            CPU_ZERO_S(setsize, tmask);
            sched_getaffinity(0, setsize, tmask);
            if (CPU_COUNT_S(setsize, tmask) > smt_ways) any_unpinned = 1;
            CPU_FREE(tmask);
        }
        if (any_unpinned) {
            int *phys_avail = (int *)malloc((size_t)rank_mask_width * sizeof(int));
            int nc = 0;
            for (int c = 0; c < max_cpus && nc < rank_mask_width; c++) {
                if (CPU_ISSET_S(c, setsize, rank_mask)) {
                    if (smt_ways == 1 || gsi_physical_core_leader(c, NULL) == c) {
                        phys_avail[nc++] = c;
                    }
                }
            }
            if (nc < nthreads) {
                nc = 0;
                for (int c = 0; c < max_cpus && nc < rank_mask_width; c++) {
                    if (CPU_ISSET_S(c, setsize, rank_mask)) phys_avail[nc++] = c;
                }
            }
            if (nc >= nthreads) {
                #pragma omp parallel
                {
                    int tid = omp_get_thread_num();
                    if (tid < nc) {
                        cpu_set_t *target = CPU_ALLOC(max_cpus);
                        CPU_ZERO_S(setsize, target);
                        CPU_SET_S(phys_avail[tid], setsize, target);
                        sched_setaffinity(0, setsize, target);
                        CPU_FREE(target);
                    }
                }
                auto_pinned = 1;
            }
            free(phys_avail);
        }
    }
#endif
    CPU_FREE(rank_mask);

    int *t_phys_core = (int *)calloc((size_t)nthreads, sizeof(int));
    int *t_wid       = (int *)calloc((size_t)nthreads, sizeof(int));
    int *t_numa      = (int *)calloc((size_t)nthreads, sizeof(int));

#ifdef _OPENMP
    #pragma omp parallel
    {
        int tid = omp_get_thread_num();
        if (tid < nthreads) {
            cpu_set_t *tmask = CPU_ALLOC(max_cpus);
            CPU_ZERO_S(setsize, tmask);
            sched_getaffinity(0, setsize, tmask);

            int c_id = -1, n_id = -1;
            gsi_get_cpu_and_numa(&c_id, &n_id);

            t_phys_core[tid] = c_id;
            t_wid[tid]       = CPU_COUNT_S(setsize, tmask);
            t_numa[tid]      = n_id;
            CPU_FREE(tmask);
        }
    }
#else
    {
        cpu_set_t *tmask = CPU_ALLOC(max_cpus);
        CPU_ZERO_S(setsize, tmask);
        sched_getaffinity(0, setsize, tmask);
        int c_id = -1, n_id = -1;
        gsi_get_cpu_and_numa(&c_id, &n_id);
        for (int t = 0; t < nthreads; t++) {
            t_phys_core[t] = c_id;
            t_wid[t]       = CPU_COUNT_S(setsize, tmask);
            t_numa[t]      = n_id;
        }
        CPU_FREE(tmask);
    }
#endif

    int sample_thr = 1;
#ifdef _OPENMP
    sample_thr = nthreads;
#endif
    for (int t = 0; t < sample_thr; t++) {
        t_phys_core[t] = gsi_physical_core_leader(t_phys_core[t], NULL);
    }

    int err_unpinned   = 0;
    int err_numa_split = 0;
    int base_numa      = t_numa[0];
    for (int t = 0; t < sample_thr; t++) {
        if (t_wid[t] > smt_ways) err_unpinned = 1;
        if (base_numa >= 0 && t_numa[t] >= 0 && t_numa[t] != base_numa) err_numa_split = 1;
    }

    int total_node_thr = local_ppn * sample_thr;
    int *node_cores = (int *)malloc((size_t)total_node_thr * sizeof(int));
    MPI_Allgather(t_phys_core, sample_thr, MPI_INT, node_cores, sample_thr, MPI_INT, node_comm);

    qsort(node_cores, (size_t)total_node_thr, sizeof(int), gsi_cmp_int);
    int err_collision = 0;
    for (int i = 1; i < total_node_thr; i++) {
        if (node_cores[i] >= 0 && node_cores[i] == node_cores[i - 1]) {
            err_collision = 1;
            break;
        }
    }

    int err_oversub = (local_ppn * nthreads > hw_phys_cores) ? 1 : 0;
    int idle_cores  = (hw_phys_cores > local_ppn * nthreads) ? (hw_phys_cores - local_ppn * nthreads) : 0;

    int mr_cache_off = 0;
    const char *fi_mon = getenv("FI_MR_CACHE_MONITOR");
    if (fi_mon && (strcmp(fi_mon, "disabled") == 0 || strcmp(fi_mon, "0") == 0)) {
        mr_cache_off = 1;
    }

    int loc_flags[8] = {
        err_unpinned, err_collision, err_numa_split, err_oversub,
        auto_pinned,  local_ppn,     idle_cores,     mr_cache_off
    };
    int glob_flags[8] = {0};
    MPI_Allreduce(loc_flags, glob_flags, 8, MPI_INT, MPI_MAX, comm);

    int g_unpinned   = glob_flags[0];
    int g_collision  = glob_flags[1];
    int g_numa_split = glob_flags[2];
    int g_oversub    = glob_flags[3];
    int g_autopinned = glob_flags[4];
    int g_max_ppn    = glob_flags[5];
    int g_idle_cores = glob_flags[6];
    int g_mrcacheoff = glob_flags[7];

    int healthy  = (!g_unpinned && !g_collision && !g_numa_split && !g_oversub) ? 1 : 0;
    int rec_mode = (healthy && !g_mrcacheoff && g_max_ppn <= 12) ? 3 : 1;

    /* Skip noisy warnings on tiny developer/CTest jobs (e.g., world_size <= 8 on shared node) */
    if (verbose && world_rank == 0 && world_size > 8) {
        const char *is_slurm = getenv("SLURM_JOB_ID");
        if (!healthy || g_autopinned || g_mrcacheoff) {
            printf("\n================================================================================\n");
            printf(" [GSI MPI/OMP PLACEMENT AUDIT] Suboptimal Process/Thread Configuration Detected\n");
            printf("   Geometry: %d ranks (%d ppn x %d OMP thr) on %d-physical-core nodes (SMT=%d)\n",
                   world_size, g_max_ppn, nthreads, hw_phys_cores, smt_ways);
            if (g_autopinned)
                printf("   * AUTO-HEALED: OpenMP threads were unpinned; GSI pinned threads 1-to-1 inside rank cpuset.\n");
            if (g_unpinned)
                printf("   * UNPINNED THREADS: Thread mask > 1 physical core (missing OMP_PROC_BIND=close / --cpu-bind).\n");
            if (g_collision)
                printf("   * CORE COLLISION: Multiple threads share the same physical CPU core (or SMT sibling).\n");
            if (g_numa_split)
                printf("   * NUMA STRADDLING: Threads within a single MPI rank cross NUMA domain boundaries.\n");
            if (g_oversub)
                printf("   * OVERSUBSCRIBED: %d threads/node exceeds %d physical cores/node.\n",
                       g_max_ppn * nthreads, hw_phys_cores);
            if (g_mrcacheoff)
                printf("   * RDMA CACHE OFF: FI_MR_CACHE_MONITOR=disabled detected (adds ~1-2s P2P init cost).\n");
            if (rec_mode == 1)
                printf("   * SELF-DEFENSE: Selecting MPI_Alltoallv (GSI_COMM_ALLTOALLV) for maximum resilience.\n");

            printf("\n   Recommended Launch Settings for This Hardware:\n");
            printf("     export OMP_NUM_THREADS=%d OMP_PLACES=cores OMP_PROC_BIND=close KMP_BLOCKTIME=0\n",
                   nthreads);
            if (is_slurm) {
                printf("     srun --ntasks=%d --ntasks-per-node=%d --cpus-per-task=%d "
                       "--distribution=block:block --cpu-bind=cores ...\n",
                       world_size, g_max_ppn, nthreads * smt_ways);
            } else if (g_max_ppn > 0 && (hw_phys_cores % (g_max_ppn * nthreads) == 0) && !g_numa_split) {
                printf("     mpiexec -n %d -ppn %d --cpu-bind core --depth %d ...\n",
                       world_size, g_max_ppn, nthreads * smt_ways);
            } else {
                gsi_print_dynamic_pals_cpulist(world_size, g_max_ppn, nthreads);
            }
            printf("================================================================================\n\n");
            fflush(stdout);
        } else {
            printf(" [GSI Placement Audit] PASS: Verified 1-to-1 physical-core pinning & single-NUMA locality "
                   "(%d ppn x %d thr on %d-core nodes, %d idle cores/node -> rec_mode=%s).\n",
                   g_max_ppn, nthreads, hw_phys_cores, g_idle_cores,
                   (rec_mode == 3) ? "PersistP2P(grd_loc)+Alltoallv" : "Alltoallv");
            fflush(stdout);
        }
    }

    free(t_phys_core);
    free(t_wid);
    free(t_numa);
    free(node_cores);
    MPI_Comm_free(&node_comm);

    *local_ppn_out  = g_max_ppn;
    *pinning_ok_out = healthy;
    *rec_mode_out   = rec_mode;
#endif
}
