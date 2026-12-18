/* rt_init.h - Direct-call inline wrappers, pure-prim table & rt_init */
/* Direct-call un-consed wrappers for unified direct-fns table (zero rt_env_get!) */
static inline Val rt_now_ms(void) { return p_now_ms(NULL, v_nil()); }
static inline Val rt_newline(void) { return p_newline(NULL, v_nil()); }
static inline Val rt_dict_new(void) { return p_dict_new(NULL, v_nil()); }
static inline Val rt_cli_args(void) { return p_cli_args(NULL, v_nil()); }
static inline Val rt_num_cpus(void) { return p_num_cpus(NULL, v_nil()); }
static inline Val rt_read_line(void) { return p_read_line(NULL, v_nil()); }
static inline Val rt_display(Val x) { return p_display(NULL, v_cons(x, v_nil())); }
static inline Val rt_show(Val x) { return p_show(NULL, v_cons(x, v_nil())); }
static inline Val rt_ref(Val x) { return p_ref(NULL, v_cons(x, v_nil())); }
static inline Val rt_deref(Val r) { return r.as.ref->val; }
static inline Val rt_ref_set(Val r, Val v) { r.as.ref->val = v; return v_nil(); }
static inline Val rt_atomic_add(Val r, Val d) { return p_atomic_add(NULL, v_cons(r, v_cons(d, v_nil()))); }
static inline Val rt_neq(Val a, Val b) { return v_bool(!v_eq(a, b)); }
static inline Val rt_mod(Val a, Val b) { return p_mod(NULL, v_cons(a, v_cons(b, v_nil()))); }
static inline Val rt_neg(Val x) { return x.tag == T_FLOAT ? v_float(-x.as.f) : (x.tag == T_INT ? v_int(-x.as.i) : p_neg(NULL, v_cons(x, v_nil()))); }
static inline Val rt_abs(Val x) { return x.tag == T_FLOAT ? v_float(fabs(x.as.f)) : p_abs(NULL, v_cons(x, v_nil())); }
static inline Val rt_min(Val a, Val b) { return p_min(NULL, v_cons(a, v_cons(b, v_nil()))); }
static inline Val rt_max(Val a, Val b) { return p_max(NULL, v_cons(a, v_cons(b, v_nil()))); }
static inline Val rt_even(Val x) { return p_even(NULL, v_cons(x, v_nil())); }
static inline Val rt_odd(Val x) { return p_odd(NULL, v_cons(x, v_nil())); }
static inline Val rt_sqrt(Val x) { return v_float(sqrt(v_to_double(x))); }
static inline Val rt_sin(Val x) { return v_float(sin(v_to_double(x))); }
static inline Val rt_cos(Val x) { return v_float(cos(v_to_double(x))); }
static inline Val rt_tan(Val x) { return v_float(tan(v_to_double(x))); }
static inline Val rt_exp(Val x) { return v_float(exp(v_to_double(x))); }
static inline Val rt_log(Val x) { return v_float(log(v_to_double(x))); }
static inline Val rt_pow(Val a, Val b) { return v_float(pow(v_to_double(a), v_to_double(b))); }
static inline Val rt_floor(Val x) { return v_int((int64_t)floor(v_to_double(x))); }
static inline Val rt_ceil(Val x) { return v_int((int64_t)ceil(v_to_double(x))); }
static inline Val rt_round(Val x) { return v_int((int64_t)llround(v_to_double(x))); }
static inline Val rt_int2float(Val x) { return v_float(v_to_double(x)); }
static inline Val rt_float2int(Val x) { return v_int((int64_t)v_to_double(x)); }
static inline Val rt_cadr(Val x) { return v_car(v_cdr(x)); }
static inline Val rt_caddr(Val x) { return v_car(v_cdr(v_cdr(x))); }
static inline Val rt_pairq(Val x) { return v_bool(x.tag == T_PAIR); }
static inline Val rt_symq(Val x) { return v_bool(x.tag == T_SYM); }
static inline Val rt_intq(Val x) { return v_bool(x.tag == T_INT || x.tag == T_BIGINT); }
static inline Val rt_floatq(Val x) { return v_bool(x.tag == T_FLOAT); }
static inline Val rt_charq(Val x) { return v_bool(x.tag == T_CHAR); }
static inline Val rt_boolq(Val x) { return v_bool(x.tag == T_BOOL); }
static inline Val rt_textq(Val x) { return v_bool(x.tag == T_TEXT); }
static inline Val rt_sym2str(Val x) { return v_str(x.as.sym); }
static inline Val rt_str2sym(Val x) { return p_str2sym(NULL, v_cons(x, v_nil())); }
static inline Val rt_char2int(Val x) { return v_int(x.as.c); }
static inline Val rt_int2char(Val x) { return v_char((int32_t)x.as.i); }
static inline Val rt_str_len(Val x) { return rt_text_len(x); }
static inline Val rt_str2int(Val x) { return p_str2int(NULL, v_cons(x, v_nil())); }
static inline Val rt_str2float(Val x) { return p_str2float(NULL, v_cons(x, v_nil())); }
static inline Val rt_str_starts_with(Val a, Val b) { return rt_text_starts_with(a, b); }
static inline Val rt_str_split(Val a, Val b) { return rt_text_split(a, b); }
static inline Val rt_str_append2(Val a, Val b) { return rt_text_append2(a, b); }
static inline Val rt_str_append3(Val a, Val b, Val c) { return rt_text_append3(a, b, c); }
static inline Val rt_vec_new(Val n, Val init) { return p_vec_new(NULL, v_cons(n, v_cons(init, v_nil()))); }
static inline Val rt_dict_len(Val d) { return v_int((int64_t)d.as.dict->len); }
static inline Val rt_dict_del(Val d, Val k) { return p_dict_del(NULL, v_cons(d, v_cons(k, v_nil()))); }
static inline Val rt_getenv(Val k) { return p_getenv(NULL, v_cons(k, v_nil())); }
static inline Val rt_read_file(Val p) { return p_read_file(NULL, v_cons(p, v_nil())); }
static inline Val rt_write_file(Val p, Val c) { return p_write_file(NULL, v_cons(p, v_cons(c, v_nil()))); }
static inline Val rt_file_exists(Val p) { return p_file_exists(NULL, v_cons(p, v_nil())); }
static inline Val rt_exit(Val c) { return p_exit(NULL, v_cons(c, v_nil())); }

static inline Val rt_member(Val x, Val xs) {
    while (xs.tag == T_PAIR) {
        if (v_eq(x, v_car(xs))) return v_bool(1);
        xs = v_cdr(xs);
    }
    return v_bool(0);
}
static Val p_member(Env *e, Val a) { (void)e; return rt_member(v_car(a), v_car(v_cdr(a))); }

static inline Val rt_str_join(Val sep, Val xs) {
    if (xs.tag == T_NIL) return v_str("");
    StrBuf sb; sb_init(&sb);
    char *sbuf = v_to_cstr(sep);
    int first = 1;
    while (xs.tag == T_PAIR) {
        if (!first && sbuf[0] != '\0') sb_puts(&sb, sbuf);
        first = 0;
        char *buf = v_to_cstr(v_car(xs));
        sb_puts(&sb, buf);
        free(buf);
        xs = v_cdr(xs);
    }
    free(sbuf);
    Val r = v_str(sb.data);
    free(sb.data);
    return r;
}
static Val p_str_join(Env *e, Val a) { (void)e; return rt_str_join(v_car(a), v_car(v_cdr(a))); }

#ifdef OPUS_RT_MOD
extern Env *rt_pure_env;
extern Env *rt_root_env;
#else
Env *rt_pure_env = NULL;
Env *rt_root_env = NULL;
#endif

static void rt_def_pure(Env *g, const char *name, OpusFn fn) {
    Val c = v_clos(fn, g);
    rt_env_define(g, name, c);
    rt_env_define(rt_pure_env, name, c);
}

static int rt_env_lookup_local(Env *tbl, const char *k, Val *out) {
    if (!tbl) return 0;
    for (Binding *b = tbl->head; b; b = b->next) {
        if (b->name == k) {
            if (out) *out = b->val;
            return 1;
        }
    }
    return 0;
}

static Val p_pure_primq(Env *e, Val a) {
    (void)e;
    Val s = v_car(a);
    if (s.tag != T_SYM) return v_bool(0);
    return v_bool(rt_env_lookup_local(rt_pure_env, s.as.sym, NULL));
}

static Val rt_try_apply_in(Env *tbl, Val s, Val args) {
    Val fn;
    if (s.tag != T_SYM || !rt_env_lookup_local(tbl, s.as.sym, &fn) || fn.tag != T_CLOSURE) return v_bool(0);
    int prev = rt_try_active;
    jmp_buf saved;
    if (prev) memcpy(&saved, &rt_try_jb, sizeof(jmp_buf));
    rt_try_active = 1;
    if (setjmp(rt_try_jb) == 0) {
        Val r = fn.as.clos->fn(fn.as.clos->env, args);
        rt_try_active = prev;
        if (prev) memcpy(&rt_try_jb, &saved, sizeof(jmp_buf));
        return v_cons(v_sym("static"), r);
    } else {
        rt_try_active = prev;
        if (prev) memcpy(&rt_try_jb, &saved, sizeof(jmp_buf));
        return v_bool(0);
    }
}

static Val p_try_apply_pure(Env *e, Val a) {
    (void)e;
    return rt_try_apply_in(rt_pure_env, v_car(a), v_car(v_cdr(a)));
}

static Val p_try_apply_prim(Env *e, Val a) {
    (void)e;
    return rt_try_apply_in(rt_root_env, v_car(a), v_car(v_cdr(a)));
}

static Val p_error(Env *e, Val a) {
    (void)e;
    Val v = v_car(a);
    if (v.tag == T_TEXT) {
        rt_die(v.as.txt->data);
    } else {
        char *s = v_to_cstr(v);
        rt_die(s);
    }
    return v_nil();
}

static Val p_set_error_hook(Env *e, Val a) {
    (void)e;
    Val prev = rt_error_hook;
    rt_error_hook = v_car(a);
    return prev;
}

static Env *rt_init(int argc, char **argv) {
#ifdef OPUS_USE_GC
    GC_INIT();
    mp_set_memory_functions(rt_gmp_alloc, rt_gmp_realloc, rt_gmp_free);
#endif
#ifdef SIGPIPE
    signal(SIGPIPE, SIG_IGN);
#endif
    {
        uint64_t ns = uv_hrtime();
        rt_sip_k0 ^= ns ^ (uint64_t)uv_os_getpid();
        rt_sip_k1 ^= (ns >> 32) ^ (uint64_t)(uintptr_t)&ns;
    }
    rt_argc = argc;
    rt_argv = argv;
    Env *g = rt_env_new(NULL);
    rt_root_env = g;
    rt_pure_env = rt_env_new(NULL);
    rt_env_define(g, "true", v_bool(1));
    rt_env_define(g, "false", v_bool(0));
    rt_env_define(g, "else", v_bool(1));
    rt_env_define(g, "wrap", v_clos(p_wrap, g));
    rt_env_define(g, "child", v_clos(p_child, g));
    rt_env_define(g, "call/cc", v_clos(p_callcc, g));
    rt_env_define(g, "error!", v_clos(p_error, g));
    rt_env_define(g, "set-error-hook!", v_clos(p_set_error_hook, g));
    rt_env_define(g, "pure-prim?", v_clos(p_pure_primq, g));
    rt_env_define(g, "try-apply-pure", v_clos(p_try_apply_pure, g));
    rt_env_define(g, "try-apply-prim", v_clos(p_try_apply_prim, g));
    rt_def_pure(g, "+", p_add);
    rt_def_pure(g, "-", p_sub);
    rt_def_pure(g, "*", p_mul);
    rt_def_pure(g, "/", p_div);
    rt_def_pure(g, "mod", p_mod);
    rt_def_pure(g, "neg", p_neg);
    rt_def_pure(g, "abs", p_abs);
    rt_def_pure(g, "min", p_min);
    rt_def_pure(g, "max", p_max);
    rt_def_pure(g, "even?", p_even);
    rt_def_pure(g, "odd?", p_odd);
    rt_def_pure(g, "=", p_eq);
    rt_def_pure(g, "!=", p_neq);
    rt_def_pure(g, "<", p_lt);
    rt_def_pure(g, "<=", p_le);
    rt_def_pure(g, ">", p_gt);
    rt_def_pure(g, ">=", p_ge);
    rt_env_define(g, "not", v_clos(p_not, g));
    rt_env_define(g, "id", v_clos(p_id, g));
    rt_def_pure(g, "cons", p_cons);
    rt_def_pure(g, "car", p_car);
    rt_def_pure(g, "cdr", p_cdr);
    rt_env_define(g, "cadr", v_clos(p_cadr, g));
    rt_env_define(g, "caddr", v_clos(p_caddr, g));
    rt_env_define(g, "null?", v_clos(p_null, g));
    rt_env_define(g, "list", v_clos(p_list, g));
    rt_env_define(g, "@", v_clos(p_list, g));
    rt_def_pure(g, "pair?", p_pairq);
    rt_def_pure(g, "sym?", p_symq);
    rt_def_pure(g, "int?", p_intq);
    rt_def_pure(g, "char?", p_charq);
    rt_def_pure(g, "bool?", p_boolq);
    rt_def_pure(g, "sym->string", p_sym2str);
    rt_def_pure(g, "string->sym", p_str2sym);
    rt_def_pure(g, "char->int", p_char2int);
    rt_def_pure(g, "int->char", p_int2char);
    rt_env_define(g, "reverse", v_clos(p_reverse, g));
    rt_env_define(g, "length", v_clos(p_length, g));
    rt_env_define(g, "nth", v_clos(p_nth, g));
    rt_env_define(g, "append", v_clos(p_append, g));
    rt_env_define(g, "map", v_clos(p_map, g));
    rt_env_define(g, "filter", v_clos(p_filter, g));
    rt_env_define(g, "foldl", v_clos(p_foldl, g));
    rt_env_define(g, "foldr", v_clos(p_foldr, g));
    rt_env_define(g, "range", v_clos(p_range, g));
    rt_env_define(g, "take", v_clos(p_take, g));
    rt_env_define(g, "drop", v_clos(p_drop, g));
    rt_env_define(g, "zip", v_clos(p_zip, g));
    rt_env_define(g, "any?", v_clos(p_any, g));
    rt_env_define(g, "all?", v_clos(p_all, g));
    rt_env_define(g, "member?", v_clos(p_member, g));
    rt_env_define(g, "for-each!", v_clos(p_foreach, g));
    rt_env_define(g, "pmap", v_clos(p_pmap, g));
    rt_def_pure(g, "show", p_show);
    rt_def_pure(g, "string?", p_stringq);
    rt_def_pure(g, "string->chars", p_str_to_chars);
    rt_def_pure(g, "chars->string", p_chars_to_str);
    rt_def_pure(g, "string-drop", p_str_drop);
    rt_def_pure(g, "string-append", p_text_append);
    rt_env_define(g, "string-join", v_clos(p_str_join, g));
    rt_def_pure(g, "string-split", p_text_split);
    rt_def_pure(g, "string-starts-with?", p_text_starts_with);
    rt_def_pure(g, "string-length", p_text_len);
    rt_def_pure(g, "string->int", p_str2int);
    rt_def_pure(g, "float?", p_floatq);
    rt_def_pure(g, "int->float", p_int2float);
    rt_def_pure(g, "float->int", p_float2int);
    rt_def_pure(g, "string->float", p_str2float);
    rt_def_pure(g, "sqrt", p_sqrt);
    rt_def_pure(g, "sin", p_sin);
    rt_def_pure(g, "cos", p_cos);
    rt_def_pure(g, "tan", p_tan);
    rt_def_pure(g, "exp", p_exp);
    rt_def_pure(g, "log", p_log);
    rt_def_pure(g, "pow", p_pow);
    rt_def_pure(g, "floor", p_floor);
    rt_def_pure(g, "ceil", p_ceil);
    rt_def_pure(g, "round", p_round);
    rt_env_define(g, "io/display!", v_clos(p_display, g));
    rt_env_define(g, "io/displayln!", v_clos(p_displayln, g));
    rt_env_define(g, "io/newline!", v_clos(p_newline, g));
    rt_env_define(g, "ref", v_clos(p_ref, g));
    rt_env_define(g, "deref", v_clos(p_deref, g));
    rt_env_define(g, "ref-set!", v_clos(p_refset, g));
    rt_env_define(g, "atomic-add!", v_clos(p_atomic_add, g));
    rt_env_define(g, "vec", v_clos(p_vec_new, g));
    rt_env_define(g, "list->vec", v_clos(p_list2vec, g));
    rt_env_define(g, "vec-get", v_clos(p_vec_get, g));
    rt_env_define(g, "vec-set!", v_clos(p_vec_set, g));
    rt_env_define(g, "vec-len", v_clos(p_vec_len, g));
    rt_env_define(g, "vec->list", v_clos(p_vec2list, g));
    rt_env_define(g, "dict", v_clos(p_dict_new, g));
    rt_env_define(g, "dict-get", v_clos(p_dict_get, g));
    rt_env_define(g, "dict-has?", v_clos(p_dict_has, g));
    rt_env_define(g, "dict-set!", v_clos(p_dict_set, g));
    rt_env_define(g, "dict-del!", v_clos(p_dict_del, g));
    rt_env_define(g, "dict-len", v_clos(p_dict_len, g));
    rt_env_define(g, "dict-keys", v_clos(p_dict_keys, g));
    rt_env_define(g, "chan", v_clos(p_chan_new, g));
    rt_env_define(g, "send!", v_clos(p_send, g));
    rt_env_define(g, "recv!", v_clos(p_recv, g));
    rt_env_define(g, "mvar", v_clos(p_mvar_new, g));
    rt_env_define(g, "mvar-empty", v_clos(p_mvar_empty, g));
    rt_env_define(g, "take!", v_clos(p_mvar_take, g));
    rt_env_define(g, "try-take!", v_clos(p_try_take, g));
    rt_env_define(g, "put!", v_clos(p_put, g));
    rt_env_define(g, "os/sleep!", v_clos(p_sleep, g));
    rt_env_define(g, "os/num-cpus", v_clos(p_num_cpus, g));
    rt_env_define(g, "spawn!", v_clos(p_spawn, g));
    rt_env_define(g, "tcp-listen!", v_clos(p_tcp_listen, g));
    rt_env_define(g, "tcp-accept!", v_clos(p_tcp_accept, g));
    rt_env_define(g, "tcp-connect!", v_clos(p_tcp_connect, g));
    rt_env_define(g, "tcp-recv!", v_clos(p_tcp_recv, g));
    rt_env_define(g, "tcp-send!", v_clos(p_tcp_send, g));
    rt_env_define(g, "tcp-close!", v_clos(p_tcp_close, g));
    rt_env_define(g, "tcp-port!", v_clos(p_tcp_port, g));
    rt_env_define(g, "io/loop-new", v_clos(p_io_loop_new, g));
    rt_env_define(g, "io/loop-close!", v_clos(p_io_loop_close, g));
    rt_env_define(g, "io/loop-step!", v_clos(p_io_loop_step, g));
    rt_env_define(g, "io/tcp-listen!", v_clos(p_io_tcp_listen, g));
    rt_env_define(g, "io/tcp-accept!", v_clos(p_io_tcp_accept, g));
    rt_env_define(g, "io/tcp-connect!", v_clos(p_io_tcp_connect, g));
    rt_env_define(g, "io/tcp-read!", v_clos(p_io_tcp_read, g));
    rt_env_define(g, "io/tcp-write!", v_clos(p_io_tcp_write, g));
    rt_env_define(g, "io/tcp-close!", v_clos(p_io_tcp_close, g));
    rt_env_define(g, "os/env", v_clos(p_getenv, g));
    rt_env_define(g, "fs/read", v_clos(p_read_file, g));
    rt_env_define(g, "fs/write!", v_clos(p_write_file, g));
    rt_env_define(g, "fs/append!", v_clos(p_append_file, g));
    rt_env_define(g, "fs/exists?", v_clos(p_file_exists, g));
    rt_env_define(g, "fs/list-dir", v_clos(p_list_dir, g));
    rt_env_define(g, "fs/mkdir-p!", v_clos(p_mkdir_p, g));
    rt_def_pure(g, "str-hash", p_str_hash);
    rt_env_define(g, "fs/remove!", v_clos(p_remove_file, g));
    rt_env_define(g, "io/read-line", v_clos(p_read_line, g));
    rt_env_define(g, "ffi/open!", v_clos(p_ffi_open, g));
    rt_env_define(g, "ffi/try-open!", v_clos(p_ffi_try_open, g));
    rt_env_define(g, "ffi/sym", v_clos(p_ffi_sym, g));
    rt_env_define(g, "ffi/close!", v_clos(p_ffi_close, g));
    rt_env_define(g, "os/exec!", v_clos(p_exec, g));
    rt_env_define(g, "os/args", v_clos(p_cli_args, g));
    rt_env_define(g, "os/exit!", v_clos(p_exit, g));
    rt_env_define(g, "os/now-ms", v_clos(p_now_ms, g));
    rt_env_define(g, "raw-def!", v_sym("raw-def!"));
    rt_env_define(g, "$define!", v_sym("$define!"));
    rt_env_define(g, "$begin", v_sym("$begin"));
    rt_env_define(g, "$if", v_sym("$if"));
    rt_env_define(g, "$quote", v_sym("$quote"));
    return g;
}

