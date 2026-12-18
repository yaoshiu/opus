/* rt_ffi.h - Dynamic C FFI via libffi */
/* Dynamic C FFI via libffi (matches Haskell cli/src/FFIPrim.hs API!) */
enum { FFI_T_I32 = 0, FFI_T_I64 = 1, FFI_T_F64 = 2, FFI_T_STR = 3, FFI_T_PTR = 4, FFI_T_VOID = 5 };

typedef struct {
    ffi_cif cif;
    void *fn_ptr;
    int nargs;
    int ret_tag;
    int *arg_tags;
    ffi_type **arg_types;
} FFISymBox;

static int rt_ffi_parse_tag(Val s) {
    if (s.tag != T_SYM) rt_die("FFI type must be a symbol");
    if (strcmp(s.as.sym, "i32") == 0) return FFI_T_I32;
    if (strcmp(s.as.sym, "i64") == 0) return FFI_T_I64;
    if (strcmp(s.as.sym, "f64") == 0) return FFI_T_F64;
    if (strcmp(s.as.sym, "str") == 0) return FFI_T_STR;
    if (strcmp(s.as.sym, "ptr") == 0) return FFI_T_PTR;
    if (strcmp(s.as.sym, "void") == 0) return FFI_T_VOID;
    rt_die("unknown FFI type");
    return FFI_T_VOID;
}

static ffi_type *rt_ffi_type_of(int tag) {
    switch (tag) {
        case FFI_T_I32:  return &ffi_type_sint32;
        case FFI_T_I64:  return &ffi_type_sint64;
        case FFI_T_F64:  return &ffi_type_double;
        case FFI_T_STR:  return &ffi_type_pointer;
        case FFI_T_PTR:  return &ffi_type_pointer;
        default:         return &ffi_type_void;
    }
}

static Val p_ffi_open(Env *e, Val a) {
    (void)e;
    char *path = v_to_cstr(v_car(a));
    uv_lib_t *lib = (uv_lib_t *)malloc(sizeof(uv_lib_t));
    if (uv_dlopen(path, lib) != 0) {
        fprintf(stderr, "RuntimeError: ffi-open! failed for %s: %s\n", path, uv_dlerror(lib));
        free(lib);
        free(path);
        exit(1);
    }
    free(path);
    return v_cons(v_sym("__ffi_lib"), v_int((int64_t)(uintptr_t)lib));
}

static Val p_ffi_try_open(Env *e, Val a) {
    (void)e;
    char *path = v_to_cstr(v_car(a));
    uv_lib_t *lib = (uv_lib_t *)malloc(sizeof(uv_lib_t));
    if (uv_dlopen(path, lib) != 0) {
        uv_dlclose(lib);
        free(lib);
        free(path);
        return v_bool(0);
    }
    free(path);
    return v_cons(v_sym("__ffi_lib"), v_int((int64_t)(uintptr_t)lib));
}

static Val p_ffi_close(Env *e, Val a) {
    (void)e;
    Val h = v_car(a);
    if (h.tag != T_PAIR || h.as.pair->head.tag != T_SYM || strcmp(h.as.pair->head.as.sym, "__ffi_lib") != 0)
        rt_die("ffi-close! expects an ffi-lib handle");
    uv_lib_t *lib = (uv_lib_t *)(uintptr_t)h.as.pair->tail.as.i;
    uv_dlclose(lib);
    free(lib);
    return v_nil();
}

static Val p_ffi_invoke(Env *clos_env, Val args) {
    FFISymBox *box = (FFISymBox *)(uintptr_t)rt_env_get(clos_env, "__ffi_box").as.i;
    int n = box->nargs;
    void *avalues[32];
    int32_t i32s[32];
    int64_t i64s[32];
    double f64s[32];
    char *strs[32];
    void *ptrs[32];
    int str_count = 0;
    if (n > 32) rt_die("ffi-call!: max 32 arguments");
    Val cur = args;
    for (int i = 0; i < n; i++) {
        if (cur.tag != T_PAIR) rt_die("ffi-call!: arity mismatch");
        Val v = cur.as.pair->head;
        cur = cur.as.pair->tail;
        switch (box->arg_tags[i]) {
            case FFI_T_I32: i32s[i] = (int32_t)v.as.i; avalues[i] = &i32s[i]; break;
            case FFI_T_I64: i64s[i] = v.as.i; avalues[i] = &i64s[i]; break;
            case FFI_T_F64: f64s[i] = v_to_double(v); avalues[i] = &f64s[i]; break;
            case FFI_T_STR: strs[str_count] = v_to_cstr(v); avalues[i] = &strs[str_count]; str_count++; break;
            case FFI_T_PTR:
                if (v.tag == T_PAIR && v.as.pair->head.tag == T_SYM && strcmp(v.as.pair->head.as.sym, "__ffi_ptr") == 0)
                    ptrs[i] = (void *)(uintptr_t)v.as.pair->tail.as.i;
                else
                    ptrs[i] = (void *)(uintptr_t)v.as.i;
                avalues[i] = &ptrs[i];
                break;
            default: avalues[i] = NULL; break;
        }
    }
    Val out = v_nil();
    if (box->ret_tag == FFI_T_I32) {
        int32_t r = 0;
        ffi_call(&box->cif, FFI_FN(box->fn_ptr), &r, avalues);
        out = v_int((int64_t)r);
    } else if (box->ret_tag == FFI_T_I64) {
        int64_t r = 0;
        ffi_call(&box->cif, FFI_FN(box->fn_ptr), &r, avalues);
        out = v_int(r);
    } else if (box->ret_tag == FFI_T_F64) {
        double r = 0.0;
        ffi_call(&box->cif, FFI_FN(box->fn_ptr), &r, avalues);
        out = v_float(r);
    } else if (box->ret_tag == FFI_T_STR) {
        char *r = NULL;
        ffi_call(&box->cif, FFI_FN(box->fn_ptr), &r, avalues);
        out = r ? v_str(r) : v_nil();
    } else if (box->ret_tag == FFI_T_PTR) {
        void *r = NULL;
        ffi_call(&box->cif, FFI_FN(box->fn_ptr), &r, avalues);
        out = v_cons(v_sym("__ffi_ptr"), v_int((int64_t)(uintptr_t)r));
    } else {
        ffi_call(&box->cif, FFI_FN(box->fn_ptr), NULL, avalues);
        out = v_nil();
    }
    for (int i = 0; i < str_count; i++) free(strs[i]);
    return out;
}

static Val p_ffi_sym(Env *e, Val a) {
    Val h = v_car(a);
    Val name_v = v_car(v_cdr(a));
    Val sig = v_car(v_cdr(v_cdr(a)));
    if (h.tag != T_PAIR || h.as.pair->head.tag != T_SYM || strcmp(h.as.pair->head.as.sym, "__ffi_lib") != 0)
        rt_die("ffi-sym! expects an ffi-lib handle");
    uv_lib_t *lib = (uv_lib_t *)(uintptr_t)h.as.pair->tail.as.i;
    char *sym_name = v_to_cstr(name_v);
    void *fn_ptr = NULL;
    if (uv_dlsym(lib, sym_name, &fn_ptr) != 0 || !fn_ptr) {
        fprintf(stderr, "RuntimeError: dlsym failed for %s\n", sym_name);
        free(sym_name);
        exit(1);
    }
    free(sym_name);
    int arg_tags[32];
    int nargs = 0;
    int ret_tag = FFI_T_VOID;
    Val cur = sig;
    while (cur.tag == T_PAIR) {
        Val item = cur.as.pair->head;
        if (item.tag == T_SYM && strcmp(item.as.sym, "->") == 0) {
            ret_tag = rt_ffi_parse_tag(v_car(cur.as.pair->tail));
            break;
        }
        if (nargs >= 32) rt_die("ffi-sym!: max 32 arguments");
        arg_tags[nargs++] = rt_ffi_parse_tag(item);
        cur = cur.as.pair->tail;
    }
    FFISymBox *box = (FFISymBox *)malloc(sizeof(FFISymBox));
    box->fn_ptr = fn_ptr;
    box->nargs = nargs;
    box->ret_tag = ret_tag;
    box->arg_tags = (int *)malloc((size_t)(nargs > 0 ? nargs : 1) * sizeof(int));
    box->arg_types = (ffi_type **)malloc((size_t)(nargs > 0 ? nargs : 1) * sizeof(ffi_type *));
    for (int i = 0; i < nargs; i++) {
        box->arg_tags[i] = arg_tags[i];
        box->arg_types[i] = rt_ffi_type_of(arg_tags[i]);
    }
    if (ffi_prep_cif(&box->cif, FFI_DEFAULT_ABI, (unsigned)nargs, rt_ffi_type_of(ret_tag), box->arg_types) != FFI_OK)
        rt_die("ffi_prep_cif failed");
    Env *ce = rt_env_new(e);
    rt_env_define(ce, "__ffi_box", v_int((int64_t)(uintptr_t)box));
    return v_clos(p_ffi_invoke, ce);
}

static Val p_now_ms(Env *e, Val a) {
    (void)e; (void)a;
    return v_int((int64_t)(uv_hrtime() / 1000000ULL));
}

