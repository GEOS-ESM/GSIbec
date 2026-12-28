/*
 * Fast raw-chunk HDF5 reader + coalesced POSIX pread + OpenMP parallel zlib
 * decompression for 4D slab-chunked (1, 1, ny, nx) float32 NetCDF-4 / HDF5 fields.
 *
 * Returns:
 *   0 : Success (data populated in out_buf)
 *   1 : Dataset layout/type/filters not eligible -> caller falls back to nf90_get_var
 *  <0 : Hard I/O or decompression error
 */

#define _POSIX_C_SOURCE 200809L

#include <errno.h>
#include <fcntl.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>
#include <hdf5.h>
#include <zlib.h>

#ifdef _OPENMP
#include <omp.h>
#endif

static void unshuffle_float32(const uint8_t *src, uint8_t *dst, size_t nelems) {
    const uint8_t *b0 = src;
    const uint8_t *b1 = src + nelems;
    const uint8_t *b2 = src + 2 * nelems;
    const uint8_t *b3 = src + 3 * nelems;
    for (size_t i = 0; i < nelems; ++i) {
        dst[4 * i + 0] = b0[i];
        dst[4 * i + 1] = b1[i];
        dst[4 * i + 2] = b2[i];
        dst[4 * i + 3] = b3[i];
    }
}

int read_deflated_3d_slabs_c(const char *filename,
                             const char *varname,
                             int nx,
                             int ny,
                             int lbegin,   /* 1-based inclusive */
                             int lend,     /* 1-based inclusive */
                             float *out_buf)
{
    const int nlev = lend - lbegin + 1;
    if (nlev <= 0 || nx <= 0 || ny <= 0) return 1;

    /* Suppress HDF5 automatic stderr stack traces during capability checks */
    H5E_auto2_t old_func;
    void *old_client_data;
    H5Eget_auto2(H5E_DEFAULT, &old_func, &old_client_data);
    H5Eset_auto2(H5E_DEFAULT, NULL, NULL);

    hid_t fapl = H5Pcreate(H5P_FILE_ACCESS);
    /* Disable HDF5 raw data chunk cache since we bypass HDF5 chunk reads */
    H5Pset_cache(fapl, 0, 0, 0, 0.0);

    hid_t file_id = H5Fopen(filename, H5F_ACC_RDONLY, fapl);
    H5Pclose(fapl);
    if (file_id < 0) {
        H5Eset_auto2(H5E_DEFAULT, old_func, old_client_data);
        return -1;
    }

    hid_t dset_id = H5Dopen2(file_id, varname, H5P_DEFAULT);
    if (dset_id < 0) {
        H5Fclose(file_id);
        H5Eset_auto2(H5E_DEFAULT, old_func, old_client_data);
        return 1;
    }

    int ret_code = 1; /* Default to fallback unless all eligibility checks pass */
    hid_t space_id = H5Dget_space(dset_id);
    hid_t type_id  = H5Dget_type(dset_id);
    hid_t dcpl_id  = H5Dget_create_plist(dset_id);

    /* 1. Verify 32-bit native float datatype */
    if (H5Tget_class(type_id) == H5T_FLOAT && H5Tget_size(type_id) == 4 &&
        H5Tequal(type_id, H5T_NATIVE_FLOAT) > 0) {

        /* 2. Verify 4D shape (time, pfull, ny, nx) in C row-major order */
        int ndims = H5Sget_simple_extent_ndims(space_id);
        hsize_t dims[4] = {0, 0, 0, 0};
        hsize_t chunk_dims[4] = {0, 0, 0, 0};

        if (ndims == 4 && H5Pget_layout(dcpl_id) == H5D_CHUNKED) {
            H5Sget_simple_extent_dims(space_id, dims, NULL);
            H5Pget_chunk(dcpl_id, 4, chunk_dims);

            if (dims[0] >= 1 &&
                (int)dims[1] >= lend &&
                (int)dims[2] == ny &&
                (int)dims[3] == nx &&
                chunk_dims[0] == 1 &&
                chunk_dims[1] == 1 &&
                (int)chunk_dims[2] == ny &&
                (int)chunk_dims[3] == nx) {

                /* 3. Inspect filter pipeline: allow ONLY deflate (with optional shuffle before it) */
                int nfilters = H5Pget_nfilters(dcpl_id);
                int has_deflate = 0;
                int has_shuffle = 0;
                int unsupported_filter = 0;

                for (int f = 0; f < nfilters; ++f) {
                    unsigned int flags = 0;
                    size_t cd_nelmts = 0;
                    H5Z_filter_t filt = H5Pget_filter2(dcpl_id, (unsigned)f, &flags,
                                                       &cd_nelmts, NULL, 0, NULL, NULL);
                    if (filt == H5Z_FILTER_DEFLATE) {
                        has_deflate = 1;
                    } else if (filt == H5Z_FILTER_SHUFFLE && !has_deflate) {
                        has_shuffle = 1; /* Shuffle applied prior to deflate */
                    } else {
                        unsupported_filter = 1;
                    }
                }

                if (has_deflate && !unsupported_filter) {
                    const size_t slab_elems = (size_t)nx * (size_t)ny;
                    const size_t slab_bytes = slab_elems * sizeof(float);

                    haddr_t  *addrs      = (haddr_t *)calloc((size_t)nlev, sizeof(haddr_t));
                    hsize_t  *raw_sizes  = (hsize_t *)calloc((size_t)nlev, sizeof(hsize_t));
                    uint32_t *filt_masks = (uint32_t *)calloc((size_t)nlev, sizeof(uint32_t));
                    uint8_t **raw_ptrs   = (uint8_t **)calloc((size_t)nlev, sizeof(uint8_t *));
                    uint8_t  *arena      = NULL;

                    if (addrs && raw_sizes && filt_masks && raw_ptrs) {
                        int io_err = 0;
                        size_t total_alloc = 0;

                        /* Phase A.1: Query file byte offset, compressed size, and filter mask once */
                        for (int idx = 0; idx < nlev; ++idx) {
                            hsize_t offset[4] = {0, (hsize_t)(lbegin - 1 + idx), 0, 0};
                            if (H5Dget_chunk_info_by_coord(dset_id, offset, &filt_masks[idx],
                                                           &addrs[idx], &raw_sizes[idx]) < 0 ||
                                addrs[idx] == HADDR_UNDEF || raw_sizes[idx] == 0) {
                                io_err = 1; /* Unallocated fill-value chunk -> fall back to nf90_get_var */
                                break;
                            }
                        }

                        /* Phase A.2: Coalesce contiguous/near-contiguous disk runs into large pread() calls */
                        if (io_err == 0) {
                            const haddr_t MAX_GAP = 65536; /* Coalesce across <= 64 KB HDF5 B-tree gaps */
                            int fd = open(filename, O_RDONLY);
                            if (fd < 0) {
                                io_err = -2;
                            } else {
                                int run_start = 0;
                                while (run_start < nlev) {
                                    haddr_t r_begin = addrs[run_start];
                                    haddr_t r_end   = r_begin + raw_sizes[run_start];
                                    int run_end = run_start + 1;
                                    while (run_end < nlev && addrs[run_end] >= r_end &&
                                           (addrs[run_end] - r_end) <= MAX_GAP) {
                                        r_end = addrs[run_end] + raw_sizes[run_end];
                                        run_end++;
                                    }
                                    total_alloc += (size_t)(r_end - r_begin);
                                    run_start = run_end;
                                }

                                arena = (uint8_t *)malloc(total_alloc);
                                if (!arena) {
                                    io_err = -3;
                                } else {
                                    size_t cursor = 0;
                                    run_start = 0;
                                    while (run_start < nlev && io_err == 0) {
                                        haddr_t r_begin = addrs[run_start];
                                        haddr_t r_end   = r_begin + raw_sizes[run_start];
                                        int run_end = run_start + 1;
                                        while (run_end < nlev && addrs[run_end] >= r_end &&
                                               (addrs[run_end] - r_end) <= MAX_GAP) {
                                            r_end = addrs[run_end] + raw_sizes[run_end];
                                            run_end++;
                                        }

                                        size_t run_bytes = (size_t)(r_end - r_begin);
                                        uint8_t *dst = arena + cursor;
                                        size_t done = 0;
                                        while (done < run_bytes) {
                                            ssize_t nrd = pread(fd, dst + done, run_bytes - done,
                                                                (off_t)(r_begin + done));
                                            if (nrd < 0) {
                                                if (errno == EINTR) continue; /* Safe under perf/HPCToolkit signals! */
                                                io_err = -4;
                                                break;
                                            }
                                            if (nrd == 0) {
                                                io_err = -4; /* Unexpected EOF */
                                                break;
                                            }
                                            done += (size_t)nrd;
                                        }

                                        for (int idx = run_start; idx < run_end; ++idx) {
                                            raw_ptrs[idx] = dst + (size_t)(addrs[idx] - r_begin);
                                        }
                                        cursor += run_bytes;
                                        run_start = run_end;
                                    }
                                }
                                close(fd);
                            }
                        }

                        /* Phase B (OpenMP parallel across all threads): zlib inflate (+ unshuffle) */
                        if (io_err == 0) {
                            int decomp_err = 0;

                            #pragma omp parallel for schedule(dynamic, 1) reduction(|:decomp_err)
                            for (int idx = 0; idx < nlev; ++idx) {
                                if (decomp_err) continue;

                                uint8_t *dst_slab = (uint8_t *)(out_buf + (size_t)idx * slab_elems);
                                uint32_t mask = filt_masks[idx];

                                /* Check per-chunk filter_mask bits in case HDF5 skipped a filter */
                                int chunk_shuffled = has_shuffle && ((mask & (1u << 0)) == 0);
                                int chunk_deflated = has_deflate &&
                                    ((mask & (1u << (has_shuffle ? 1 : 0))) == 0);

                                if (!chunk_deflated && !chunk_shuffled) {
                                    if ((size_t)raw_sizes[idx] == slab_bytes) {
                                        memcpy(dst_slab, raw_ptrs[idx], slab_bytes);
                                    } else {
                                        decomp_err = 1;
                                    }
                                } else if (chunk_deflated && !chunk_shuffled) {
                                    uLongf dest_len = (uLongf)slab_bytes;
                                    int zrc = uncompress((Bytef *)dst_slab, &dest_len,
                                                         (const Bytef *)raw_ptrs[idx],
                                                         (uLong)raw_sizes[idx]);
                                    if (zrc != Z_OK || (size_t)dest_len != slab_bytes) {
                                        decomp_err = 1;
                                    }
                                } else if (chunk_deflated && chunk_shuffled) {
                                    uint8_t *tmp_shuf = (uint8_t *)malloc(slab_bytes);
                                    if (!tmp_shuf) {
                                        decomp_err = 1;
                                    } else {
                                        uLongf dest_len = (uLongf)slab_bytes;
                                        int zrc = uncompress((Bytef *)tmp_shuf, &dest_len,
                                                             (const Bytef *)raw_ptrs[idx],
                                                             (uLong)raw_sizes[idx]);
                                        if (zrc != Z_OK || (size_t)dest_len != slab_bytes) {
                                            decomp_err = 1;
                                        } else {
                                            unshuffle_float32(tmp_shuf, dst_slab, slab_elems);
                                        }
                                        free(tmp_shuf);
                                    }
                                } else {
                                    /* Shuffled without deflate */
                                    if ((size_t)raw_sizes[idx] == slab_bytes) {
                                        unshuffle_float32(raw_ptrs[idx], dst_slab, slab_elems);
                                    } else {
                                        decomp_err = 1;
                                    }
                                }
                            }

                            ret_code = (decomp_err == 0) ? 0 : 1;
                        } else {
                            /* Fall back cleanly to nf90_get_var if an unallocated chunk was seen */
                            ret_code = (io_err > 0) ? 1 : io_err;
                        }
                    }

                    free(arena);
                    free(raw_ptrs);
                    free(addrs);
                    free(raw_sizes);
                    free(filt_masks);
                }
            }
        }
    }

    H5Pclose(dcpl_id);
    H5Tclose(type_id);
    H5Sclose(space_id);
    H5Dclose(dset_id);
    H5Fclose(file_id);
    H5Eset_auto2(H5E_DEFAULT, old_func, old_client_data);
    return ret_code;
}
