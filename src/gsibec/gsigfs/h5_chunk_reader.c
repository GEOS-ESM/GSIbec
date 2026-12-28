/*
 * Fast raw-chunk HDF5 reader + OpenMP parallel zlib decompression for 4D
 * slab-chunked (1, 1, ny, nx) float32 NetCDF-4 / HDF5 atmospheric fields.
 *
 * Returns:
 *   0 : Success (data populated in out_buf)
 *   1 : Dataset layout/type/filters not eligible -> caller falls back to nf90_get_var
 *  <0 : Hard I/O or decompression error
 */

#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <hdf5.h>
#include <hdf5_hl.h>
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
    /* Disable HDF5 raw data chunk cache since we bypass it via H5Dread_chunk */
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

                    uint8_t **raw_chunks = (uint8_t **)calloc((size_t)nlev, sizeof(uint8_t *));
                    hsize_t  *raw_sizes  = (hsize_t *)calloc((size_t)nlev, sizeof(hsize_t));
                    uint32_t *filt_masks = (uint32_t *)calloc((size_t)nlev, sizeof(uint32_t));

                    if (raw_chunks && raw_sizes && filt_masks) {
                        int io_err = 0;

                        /* Phase A (Serial on rank thread 0): sequential raw chunk reads from Lustre */
                        for (int idx = 0; idx < nlev; ++idx) {
                            hsize_t offset[4] = {0, (hsize_t)(lbegin - 1 + idx), 0, 0};
                            hsize_t cbytes = 0;

                            if (H5Dget_chunk_storage_size(dset_id, offset, &cbytes) < 0 || cbytes == 0) {
                                io_err = 1;
                                break;
                            }
                            raw_sizes[idx] = cbytes;
                            raw_chunks[idx] = (uint8_t *)malloc((size_t)cbytes);
                            if (!raw_chunks[idx]) {
                                io_err = -2;
                                break;
                            }
                            if (H5Dread_chunk(dset_id, H5P_DEFAULT, offset,
                                              &filt_masks[idx], raw_chunks[idx]) < 0) {
                                io_err = -3;
                                break;
                            }
                        }

                        /* Phase B (OpenMP parallel across all 8 threads): zlib inflate (+ unshuffle) */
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
                                        memcpy(dst_slab, raw_chunks[idx], slab_bytes);
                                    } else {
                                        decomp_err = 1;
                                    }
                                } else if (chunk_deflated && !chunk_shuffled) {
                                    uLongf dest_len = (uLongf)slab_bytes;
                                    int zrc = uncompress((Bytef *)dst_slab, &dest_len,
                                                         (const Bytef *)raw_chunks[idx],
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
                                                             (const Bytef *)raw_chunks[idx],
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
                                        unshuffle_float32(raw_chunks[idx], dst_slab, slab_elems);
                                    } else {
                                        decomp_err = 1;
                                    }
                                }
                            }

                            ret_code = (decomp_err == 0) ? 0 : 1;
                        } else {
                            /* Fall back cleanly to nf90_get_var if chunk storage query returned 0 */
                            ret_code = (io_err > 0) ? 1 : io_err;
                        }
                    }

                    if (raw_chunks) {
                        for (int idx = 0; idx < nlev; ++idx) {
                            free(raw_chunks[idx]);
                        }
                        free(raw_chunks);
                    }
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
