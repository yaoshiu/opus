/* opus_rt_api.h - Lightweight header for generated C units linking against precompiled opus_rt.o.
 * Includes only <stdint.h>, <stddef.h>, and <math.h> for minimal clang parse/compile latency,
 * while keeping hot value/arithmetic/call fast paths inline for zero runtime overhead.
 */
#ifndef OPUS_RT_API_H
#define OPUS_RT_API_H

#include <stdint.h>
#include <stddef.h>
#include <math.h>

typedef enum {
    T_NIL = 0,
    T_INT,
    T_BIGINT,
    T_FLOAT,
    T_BOOL,
    T_CHAR,
    T_SYM,
    T_TEXT,
    T_PAIR,
    T_CLOSURE,
    T_REF,
    T_VEC,
    T_DICT,
    T_THREAD,
    T_CHAN,
    T_MVAR,
    T_ENV,
    T_VAU,
    T_CONT
} ValTag;

typedef struct Val Val;
typedef struct Pair Pair;
typedef struct Env Env;
typedef struct Binding Binding;
typedef struct Closure Closure;
typedef struct RefBox RefBox;
typedef struct VecBox VecBox;
typedef struct DictBox DictBox;
typedef struct ThreadBox ThreadBox;
typedef struct ChanBox ChanBox;
typedef struct MVarBox MVarBox;
typedef struct VauBox VauBox;
typedef struct ContBox ContBox;
typedef struct BigBox BigBox;
typedef struct TextBox TextBox;

struct Val {
    ValTag tag;
    union {
        int64_t i;
        BigBox *big;
        double f;
        int b;
        int32_t c;
        const char *sym;
        TextBox *txt;
        Pair *pair;
        Closure *clos;
        RefBox *ref;
        VecBox *vec;
        DictBox *dict;
        ThreadBox *thr;
        ChanBox *chan;
        MVarBox *mvar;
        Env *env;
        VauBox *vau;
        ContBox *cont;
    } as;
};

struct TextBox { size_t len; char data[]; };
struct Pair { Val head; Val tail; };
typedef Val (*OpusFn)(Env *env, Val args);
struct Closure { OpusFn fn; Env *env; };
struct RefBox { Val val; };
struct VecBox { size_t len; Val *data; };

/* Shared backtrace ring buffer defined in opus_rt.o */
#define RT_BT_CAP 16
extern _Thread_local const char *rt_bt_ring[RT_BT_CAP];
extern _Thread_local uint32_t rt_bt_pos;

static inline void rt_bt_record(const char *fn) {
    rt_bt_ring[rt_bt_pos++ & (RT_BT_CAP - 1)] = fn;
}

/* External ABI entrypoints provided by precompiled opus_rt.o */
extern void opus_abi_rt_die(const char *msg);
extern void opus_abi_rt_set_stack_base(void *p);
extern Env *opus_abi_rt_init(int argc, char **argv);
extern double opus_abi_v_to_double(Val v);
extern Val opus_abi_v_bigint_str(const char *s);
extern Val opus_abi_v_sym(const char *s);
extern Val opus_abi_v_text_cstr(const char *s);
extern Val opus_abi_v_cons(Val h, Val t);
extern Val opus_abi_v_clos(OpusFn fn, Env *env);
extern Val opus_abi_v_vau(Env *static_env, Val params, Val env_param, Val body);
extern Env *opus_abi_rt_env_new(Env *parent);
extern Val opus_abi_rt_env_define(Env *e, const char *name, Val val);
extern Val opus_abi_rt_env_get(Env *e, const char *name);
extern Val opus_abi_rt_bind_ptree(Env *e, Val pat, Val val);
extern Val opus_abi_rt_callcc(Val fn);
extern Val opus_abi_rt_call(Val fn, Val args);
extern Val opus_abi_rt_apply_dyn(Env *caller_env, Val fn, Val raw_args);
extern Val opus_abi_rt_add(Val x, Val y);
extern Val opus_abi_rt_sub(Val x, Val y);
extern Val opus_abi_rt_mul(Val x, Val y);
extern Val opus_abi_rt_div(Val x, Val y);
extern Val opus_abi_rt_mod(Val a, Val b);
extern Val opus_abi_rt_neg(Val x);
extern Val opus_abi_rt_abs(Val x);
extern Val opus_abi_rt_min(Val a, Val b);
extern Val opus_abi_rt_max(Val a, Val b);
extern Val opus_abi_rt_even(Val x);
extern Val opus_abi_rt_odd(Val x);
extern Val opus_abi_rt_eq(Val x, Val y);
extern Val opus_abi_rt_neq(Val a, Val b);
extern Val opus_abi_rt_lt(Val x, Val y);
extern Val opus_abi_rt_le(Val x, Val y);
extern Val opus_abi_rt_gt(Val x, Val y);
extern Val opus_abi_rt_ge(Val x, Val y);
extern Val opus_abi_rt_ref(Val x);
extern Val opus_abi_rt_atomic_add(Val r, Val d);
extern Val opus_abi_rt_vec_new(Val n, Val init);
extern Val opus_abi_rt_dict_new(void);
extern Val opus_abi_rt_dict_get(Val dv, Val key);
extern Val opus_abi_rt_dict_has(Val dv, Val key);
extern Val opus_abi_rt_dict_set(Val dv, Val key, Val val);
extern Val opus_abi_rt_dict_del(Val d, Val k);
extern Val opus_abi_rt_dict_len(Val d);
extern Val opus_abi_rt_sym2str(Val x);
extern Val opus_abi_rt_str2sym(Val x);
extern Val opus_abi_rt_str_len(Val x);
extern Val opus_abi_rt_str2int(Val x);
extern Val opus_abi_rt_str2float(Val x);
extern Val opus_abi_rt_str_starts_with(Val a, Val b);
extern Val opus_abi_rt_str_split(Val a, Val b);
extern Val opus_abi_rt_str_append2(Val a, Val b);
extern Val opus_abi_rt_str_append3(Val a, Val b, Val c);
extern Val opus_abi_rt_str_to_chars(Val v);
extern Val opus_abi_rt_chars_to_str(Val v);
extern Val opus_abi_rt_str_drop(Val s, Val nval);
extern Val opus_abi_rt_str_join(Val sep, Val xs);
extern Val opus_abi_rt_member(Val x, Val xs);
extern Val opus_abi_rt_now_ms(void);
extern Val opus_abi_rt_newline(void);
extern Val opus_abi_rt_cli_args(void);
extern Val opus_abi_rt_num_cpus(void);
extern Val opus_abi_rt_read_line(void);
extern Val opus_abi_rt_display(Val x);
extern Val opus_abi_rt_show(Val x);
extern Val opus_abi_rt_getenv(Val k);
extern Val opus_abi_rt_read_file(Val p);
extern Val opus_abi_rt_write_file(Val p, Val c);
extern Val opus_abi_rt_file_exists(Val p);
extern Val opus_abi_rt_exit(Val c);

/* Inline hot value constructors & accessors */
static inline Val v_nil(void) { Val v; v.tag = T_NIL; v.as.i = 0; return v; }
static inline Val v_int(int64_t x) { Val v; v.tag = T_INT; v.as.i = x; return v; }
static inline Val v_float(double x) { Val v; v.tag = T_FLOAT; v.as.f = x; return v; }
static inline Val v_bool(int b) { Val v; v.tag = T_BOOL; v.as.b = b ? 1 : 0; return v; }
static inline Val v_char(int32_t c) { Val v; v.tag = T_CHAR; v.as.c = c; return v; }
static inline Val v_env(Env *e) { Val v; v.tag = T_ENV; v.as.env = e; return v; }
static inline int v_truthy(Val v) { return !(v.tag == T_BOOL && v.as.b == 0); }
static inline Val v_car(Val v) {
    if (__builtin_expect(v.tag != T_PAIR, 0)) opus_abi_rt_die("car: expected pair");
    return v.as.pair->head;
}
static inline Val v_cdr(Val v) {
    if (__builtin_expect(v.tag != T_PAIR, 0)) opus_abi_rt_die("cdr: expected pair");
    return v.as.pair->tail;
}
static inline double v_to_double(Val v) {
    if (__builtin_expect(v.tag == T_FLOAT, 1)) return v.as.f;
    if (v.tag == T_INT) return (double)v.as.i;
    return opus_abi_v_to_double(v);
}

/* Inline hot call & arithmetic/comparison fast paths */
static inline Val rt_call(Val fn, Val args) {
    if (__builtin_expect(fn.tag == T_CLOSURE, 1)) return fn.as.clos->fn(fn.as.clos->env, args);
    return opus_abi_rt_call(fn, args);
}
static inline Val rt_id(Val x) { return x; }
static inline Val rt_null(Val x) { return v_bool(x.tag == T_NIL); }
static inline Val rt_not(Val x) { return v_bool(!v_truthy(x)); }
static inline Val rt_pairq(Val x) { return v_bool(x.tag == T_PAIR); }
static inline Val rt_symq(Val x) { return v_bool(x.tag == T_SYM); }
static inline Val rt_intq(Val x) { return v_bool(x.tag == T_INT || x.tag == T_BIGINT); }
static inline Val rt_floatq(Val x) { return v_bool(x.tag == T_FLOAT); }
static inline Val rt_charq(Val x) { return v_bool(x.tag == T_CHAR); }
static inline Val rt_boolq(Val x) { return v_bool(x.tag == T_BOOL); }
static inline Val rt_stringq(Val x) { return v_bool(x.tag == T_TEXT); }
static inline Val rt_cadr(Val x) { return v_car(v_cdr(x)); }
static inline Val rt_caddr(Val x) { return v_car(v_cdr(v_cdr(x))); }
static inline Val rt_char2int(Val x) { return v_int(x.as.c); }
static inline Val rt_int2char(Val x) { return v_char((int32_t)x.as.i); }
static inline Val rt_int2float(Val x) { return v_float(v_to_double(x)); }
static inline Val rt_float2int(Val x) { return v_int((int64_t)v_to_double(x)); }
static inline Val rt_deref(Val r) { return r.as.ref->val; }
static inline Val rt_ref_set(Val r, Val v) { r.as.ref->val = v; return v_nil(); }
static inline Val rt_vec_len(Val v) { return v_int((int64_t)v.as.vec->len); }
static inline Val rt_vec_get(Val v, Val idx) {
    if (__builtin_expect(v.tag != T_VEC || idx.tag != T_INT || idx.as.i < 0 || (size_t)idx.as.i >= v.as.vec->len, 0))
        opus_abi_rt_die("vec-get: index out of bounds");
    return v.as.vec->data[idx.as.i];
}
static inline Val rt_vec_set(Val v, Val idx, Val val) {
    if (__builtin_expect(v.tag != T_VEC || idx.tag != T_INT || idx.as.i < 0 || (size_t)idx.as.i >= v.as.vec->len, 0))
        opus_abi_rt_die("vec-set!: index out of bounds");
    v.as.vec->data[idx.as.i] = val;
    return v_nil();
}
static inline Val rt_str_len(Val x) {
    if (__builtin_expect(x.tag == T_TEXT, 1)) return v_int((int64_t)x.as.txt->len);
    return opus_abi_rt_str_len(x);
}

static inline Val rt_add(Val x, Val y) {
    if (__builtin_expect(x.tag == T_INT && y.tag == T_INT, 1)) {
        int64_t r;
        if (__builtin_expect(!__builtin_add_overflow(x.as.i, y.as.i, &r), 1)) return v_int(r);
    }
    if (x.tag == T_FLOAT && y.tag == T_FLOAT) return v_float(x.as.f + y.as.f);
    return opus_abi_rt_add(x, y);
}
static inline Val rt_sub(Val x, Val y) {
    if (__builtin_expect(x.tag == T_INT && y.tag == T_INT, 1)) {
        int64_t r;
        if (__builtin_expect(!__builtin_sub_overflow(x.as.i, y.as.i, &r), 1)) return v_int(r);
    }
    if (x.tag == T_FLOAT && y.tag == T_FLOAT) return v_float(x.as.f - y.as.f);
    return opus_abi_rt_sub(x, y);
}
static inline Val rt_mul(Val x, Val y) {
    if (__builtin_expect(x.tag == T_INT && y.tag == T_INT, 1)) {
        int64_t r;
        if (__builtin_expect(!__builtin_mul_overflow(x.as.i, y.as.i, &r), 1)) return v_int(r);
    }
    if (x.tag == T_FLOAT && y.tag == T_FLOAT) return v_float(x.as.f * y.as.f);
    return opus_abi_rt_mul(x, y);
}
static inline Val rt_div(Val x, Val y) {
    if (x.tag == T_FLOAT && y.tag == T_FLOAT) return v_float(x.as.f / y.as.f);
    return opus_abi_rt_div(x, y);
}
static inline Val rt_lt(Val x, Val y) {
    if (__builtin_expect(x.tag == T_INT && y.tag == T_INT, 1)) return v_bool(x.as.i < y.as.i);
    if (x.tag == T_FLOAT && y.tag == T_FLOAT) return v_bool(x.as.f < y.as.f);
    return opus_abi_rt_lt(x, y);
}
static inline Val rt_le(Val x, Val y) {
    if (__builtin_expect(x.tag == T_INT && y.tag == T_INT, 1)) return v_bool(x.as.i <= y.as.i);
    if (x.tag == T_FLOAT && y.tag == T_FLOAT) return v_bool(x.as.f <= y.as.f);
    return opus_abi_rt_le(x, y);
}
static inline Val rt_gt(Val x, Val y) {
    if (__builtin_expect(x.tag == T_INT && y.tag == T_INT, 1)) return v_bool(x.as.i > y.as.i);
    if (x.tag == T_FLOAT && y.tag == T_FLOAT) return v_bool(x.as.f > y.as.f);
    return opus_abi_rt_gt(x, y);
}
static inline Val rt_ge(Val x, Val y) {
    if (__builtin_expect(x.tag == T_INT && y.tag == T_INT, 1)) return v_bool(x.as.i >= y.as.i);
    if (x.tag == T_FLOAT && y.tag == T_FLOAT) return v_bool(x.as.f >= y.as.f);
    return opus_abi_rt_ge(x, y);
}
static inline Val rt_eq(Val x, Val y) {
    if (__builtin_expect(x.tag == T_INT && y.tag == T_INT, 1)) return v_bool(x.as.i == y.as.i);
    if (x.tag == T_SYM && y.tag == T_SYM) return v_bool(x.as.sym == y.as.sym);
    if (x.tag == T_CHAR && y.tag == T_CHAR) return v_bool(x.as.c == y.as.c);
    if (x.tag == T_BOOL && y.tag == T_BOOL) return v_bool(x.as.b == y.as.b);
    return opus_abi_rt_eq(x, y);
}
static inline Val rt_neq(Val x, Val y) {
    if (__builtin_expect(x.tag == T_INT && y.tag == T_INT, 1)) return v_bool(x.as.i != y.as.i);
    if (x.tag == T_SYM && y.tag == T_SYM) return v_bool(x.as.sym != y.as.sym);
    return opus_abi_rt_neq(x, y);
}
static inline Val rt_neg(Val x) {
    if (x.tag == T_FLOAT) return v_float(-x.as.f);
    if (x.tag == T_INT && x.as.i != INT64_MIN) return v_int(-x.as.i);
    return opus_abi_rt_neg(x);
}
static inline Val rt_abs(Val x) {
    if (x.tag == T_FLOAT) return v_float(fabs(x.as.f));
    return opus_abi_rt_abs(x);
}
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

/* Unboxed checked integer arithmetic */
static inline int64_t rt_uadd(int64_t a, int64_t b, int *ovf) {
    int64_t r;
    if (__builtin_expect(__builtin_add_overflow(a, b, &r), 0)) { *ovf = 1; return 0; }
    return r;
}
static inline int64_t rt_usub(int64_t a, int64_t b, int *ovf) {
    int64_t r;
    if (__builtin_expect(__builtin_sub_overflow(a, b, &r), 0)) { *ovf = 1; return 0; }
    return r;
}
static inline int64_t rt_umul(int64_t a, int64_t b, int *ovf) {
    int64_t r;
    if (__builtin_expect(__builtin_mul_overflow(a, b, &r), 0)) { *ovf = 1; return 0; }
    return r;
}
static inline int64_t rt_udiv(int64_t a, int64_t b, int *ovf) {
    if (__builtin_expect(b == 0 || (a == INT64_MIN && b == -1) || (a % b != 0), 0)) { *ovf = 1; return 0; }
    return a / b;
}

/* Thin forwarding wrappers to opus_rt.o */
static inline void rt_set_stack_base(void *p) { opus_abi_rt_set_stack_base(p); }
static inline Env *rt_init(int argc, char **argv) { return opus_abi_rt_init(argc, argv); }
static inline Val v_bigint_str(const char *s) { return opus_abi_v_bigint_str(s); }
static inline Val v_sym(const char *s) { return opus_abi_v_sym(s); }
static inline Val v_text_cstr(const char *s) { return opus_abi_v_text_cstr(s); }
static inline Val v_cons(Val h, Val t) { return opus_abi_v_cons(h, t); }
static inline Val v_clos(OpusFn fn, Env *env) { return opus_abi_v_clos(fn, env); }
static inline Val v_vau(Env *static_env, Val params, Val env_param, Val body) { return opus_abi_v_vau(static_env, params, env_param, body); }
static inline Env *rt_env_new(Env *parent) { return opus_abi_rt_env_new(parent); }
static inline Val rt_env_define(Env *e, const char *name, Val val) { return opus_abi_rt_env_define(e, name, val); }
static inline Val rt_env_get(Env *e, const char *name) { return opus_abi_rt_env_get(e, name); }
static inline Val rt_bind_ptree(Env *e, Val pat, Val val) { return opus_abi_rt_bind_ptree(e, pat, val); }
static inline Val rt_callcc(Val fn) { return opus_abi_rt_callcc(fn); }
static inline Val rt_apply_dyn(Env *caller_env, Val fn, Val raw_args) { return opus_abi_rt_apply_dyn(caller_env, fn, raw_args); }
static inline Val rt_mod(Val a, Val b) { return opus_abi_rt_mod(a, b); }
static inline Val rt_min(Val a, Val b) { return opus_abi_rt_min(a, b); }
static inline Val rt_max(Val a, Val b) { return opus_abi_rt_max(a, b); }
static inline Val rt_even(Val x) { return opus_abi_rt_even(x); }
static inline Val rt_odd(Val x) { return opus_abi_rt_odd(x); }
static inline Val rt_ref(Val x) { return opus_abi_rt_ref(x); }
static inline Val rt_atomic_add(Val r, Val d) { return opus_abi_rt_atomic_add(r, d); }
static inline Val rt_vec_new(Val n, Val init) { return opus_abi_rt_vec_new(n, init); }
static inline Val rt_dict_new(void) { return opus_abi_rt_dict_new(); }
static inline Val rt_dict_get(Val dv, Val key) { return opus_abi_rt_dict_get(dv, key); }
static inline Val rt_dict_has(Val dv, Val key) { return opus_abi_rt_dict_has(dv, key); }
static inline Val rt_dict_set(Val dv, Val key, Val val) { return opus_abi_rt_dict_set(dv, key, val); }
static inline Val rt_dict_del(Val d, Val k) { return opus_abi_rt_dict_del(d, k); }
static inline Val rt_dict_len(Val d) { return opus_abi_rt_dict_len(d); }
static inline Val rt_sym2str(Val x) { return opus_abi_rt_sym2str(x); }
static inline Val rt_str2sym(Val x) { return opus_abi_rt_str2sym(x); }
static inline Val rt_str2int(Val x) { return opus_abi_rt_str2int(x); }
static inline Val rt_str2float(Val x) { return opus_abi_rt_str2float(x); }
static inline Val rt_str_starts_with(Val a, Val b) { return opus_abi_rt_str_starts_with(a, b); }
static inline Val rt_str_split(Val a, Val b) { return opus_abi_rt_str_split(a, b); }
static inline Val rt_str_append2(Val a, Val b) { return opus_abi_rt_str_append2(a, b); }
static inline Val rt_str_append3(Val a, Val b, Val c) { return opus_abi_rt_str_append3(a, b, c); }
static inline Val rt_str_to_chars(Val v) { return opus_abi_rt_str_to_chars(v); }
static inline Val rt_chars_to_str(Val v) { return opus_abi_rt_chars_to_str(v); }
static inline Val rt_str_drop(Val s, Val nval) { return opus_abi_rt_str_drop(s, nval); }
static inline Val rt_str_join(Val sep, Val xs) { return opus_abi_rt_str_join(sep, xs); }
static inline Val rt_member(Val x, Val xs) { return opus_abi_rt_member(x, xs); }
static inline Val rt_now_ms(void) { return opus_abi_rt_now_ms(); }
static inline Val rt_newline(void) { return opus_abi_rt_newline(); }
static inline Val rt_cli_args(void) { return opus_abi_rt_cli_args(); }
static inline Val rt_num_cpus(void) { return opus_abi_rt_num_cpus(); }
static inline Val rt_read_line(void) { return opus_abi_rt_read_line(); }
static inline Val rt_display(Val x) { return opus_abi_rt_display(x); }
static inline Val rt_show(Val x) { return opus_abi_rt_show(x); }
static inline Val rt_getenv(Val k) { return opus_abi_rt_getenv(k); }
static inline Val rt_read_file(Val p) { return opus_abi_rt_read_file(p); }
static inline Val rt_write_file(Val p, Val c) { return opus_abi_rt_write_file(p, c); }
static inline Val rt_file_exists(Val p) { return opus_abi_rt_file_exists(p); }
static inline Val rt_exit(Val c) { return opus_abi_rt_exit(c); }

#endif
