#include <ffi.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

/* Type tags matching cli/src/FFIPrim.hs */
#define OPUS_FFI_VOID 0
#define OPUS_FFI_I32  1
#define OPUS_FFI_I64  2
#define OPUS_FFI_F64  3
#define OPUS_FFI_PTR  4

typedef struct {
    ffi_cif cif;
    int nargs;
    int ret_type;
    int *arg_types;
    ffi_type **ffi_arg_types;
} opus_ffi_sig;

static ffi_type *to_ffi_type(int tag) {
    switch (tag) {
        case OPUS_FFI_VOID: return &ffi_type_void;
        case OPUS_FFI_I32:  return &ffi_type_sint32;
        case OPUS_FFI_I64:  return &ffi_type_sint64;
        case OPUS_FFI_F64:  return &ffi_type_double;
        case OPUS_FFI_PTR:  return &ffi_type_pointer;
        default:            return NULL;
    }
}

void *opus_ffi_prep(int nargs, const int *arg_types, int ret_type) {
    if (nargs < 0) return NULL;
    opus_ffi_sig *sig = (opus_ffi_sig *)malloc(sizeof(opus_ffi_sig));
    if (!sig) return NULL;

    sig->nargs = nargs;
    sig->ret_type = ret_type;
    sig->arg_types = NULL;
    sig->ffi_arg_types = NULL;

    if (nargs > 0) {
        sig->arg_types = (int *)malloc(sizeof(int) * (size_t)nargs);
        sig->ffi_arg_types = (ffi_type **)malloc(sizeof(ffi_type *) * (size_t)nargs);
        if (!sig->arg_types || !sig->ffi_arg_types) {
            free(sig->arg_types);
            free(sig->ffi_arg_types);
            free(sig);
            return NULL;
        }
        for (int i = 0; i < nargs; i++) {
            sig->arg_types[i] = arg_types[i];
            sig->ffi_arg_types[i] = to_ffi_type(arg_types[i]);
            if (!sig->ffi_arg_types[i] || arg_types[i] == OPUS_FFI_VOID) {
                free(sig->arg_types);
                free(sig->ffi_arg_types);
                free(sig);
                return NULL;
            }
        }
    }

    ffi_type *rtype = to_ffi_type(ret_type);
    if (!rtype) {
        free(sig->arg_types);
        free(sig->ffi_arg_types);
        free(sig);
        return NULL;
    }

    if (ffi_prep_cif(&sig->cif, FFI_DEFAULT_ABI, (unsigned int)nargs, rtype, sig->ffi_arg_types) != FFI_OK) {
        free(sig->arg_types);
        free(sig->ffi_arg_types);
        free(sig);
        return NULL;
    }

    return sig;
}

void opus_ffi_call(void *sig_ptr, void *fn_ptr, const uint64_t *arg_bits, uint64_t *ret_bits) {
    opus_ffi_sig *sig = (opus_ffi_sig *)sig_ptr;
    int n = sig->nargs;

    int32_t *i32_vals = NULL;
    int64_t *i64_vals = NULL;
    double *f64_vals = NULL;
    void **ptr_vals = NULL;
    void **avalues = NULL;

    if (n > 0) {
        i32_vals = (int32_t *)malloc(sizeof(int32_t) * (size_t)n);
        i64_vals = (int64_t *)malloc(sizeof(int64_t) * (size_t)n);
        f64_vals = (double *)malloc(sizeof(double) * (size_t)n);
        ptr_vals = (void **)malloc(sizeof(void *) * (size_t)n);
        avalues = (void **)malloc(sizeof(void *) * (size_t)n);

        for (int i = 0; i < n; i++) {
            switch (sig->arg_types[i]) {
                case OPUS_FFI_I32:
                    i32_vals[i] = (int32_t)arg_bits[i];
                    avalues[i] = &i32_vals[i];
                    break;
                case OPUS_FFI_I64:
                    i64_vals[i] = (int64_t)arg_bits[i];
                    avalues[i] = &i64_vals[i];
                    break;
                case OPUS_FFI_F64:
                    memcpy(&f64_vals[i], &arg_bits[i], sizeof(double));
                    avalues[i] = &f64_vals[i];
                    break;
                case OPUS_FFI_PTR:
                    ptr_vals[i] = (void *)(uintptr_t)arg_bits[i];
                    avalues[i] = &ptr_vals[i];
                    break;
            }
        }
    }

    switch (sig->ret_type) {
        case OPUS_FFI_VOID: {
            ffi_call(&sig->cif, FFI_FN(fn_ptr), NULL, avalues);
            *ret_bits = 0;
            break;
        }
        case OPUS_FFI_I32: {
            ffi_sarg r = 0;
            ffi_call(&sig->cif, FFI_FN(fn_ptr), &r, avalues);
            *ret_bits = (uint64_t)(int64_t)(int32_t)r;
            break;
        }
        case OPUS_FFI_I64: {
            int64_t r = 0;
            ffi_call(&sig->cif, FFI_FN(fn_ptr), &r, avalues);
            *ret_bits = (uint64_t)r;
            break;
        }
        case OPUS_FFI_F64: {
            double r = 0.0;
            ffi_call(&sig->cif, FFI_FN(fn_ptr), &r, avalues);
            memcpy(ret_bits, &r, sizeof(double));
            break;
        }
        case OPUS_FFI_PTR: {
            void *r = NULL;
            ffi_call(&sig->cif, FFI_FN(fn_ptr), &r, avalues);
            *ret_bits = (uint64_t)(uintptr_t)r;
            break;
        }
    }

    free(i32_vals);
    free(i64_vals);
    free(f64_vals);
    free(ptr_vals);
    free(avalues);
}
