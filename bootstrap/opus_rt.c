/* opus_rt.c - Precompilable translation unit for the Opus AOT C11 runtime.
 * Compiled once into .opus-cache/opus_rt_<hash>.o and linked into all builds.
 */
#include "opus_rt.h"

/* Runtime lifecycle & error reporting */
void opus_abi_rt_die(const char *msg) { rt_die(msg); }
void opus_abi_rt_set_stack_base(void *p) { rt_set_stack_base(p); }
Env *opus_abi_rt_init(int argc, char **argv) { return rt_init(argc, argv); }

/* Value constructors & slow paths */
double opus_abi_v_to_double(Val v) { return v_to_double(v); }
Val opus_abi_v_bigint_str(const char *s) { return v_bigint_str(s); }
Val opus_abi_v_sym(const char *s) { return v_sym(s); }
Val opus_abi_v_text_cstr(const char *s) { return v_text_cstr(s); }
Val opus_abi_v_cons(Val h, Val t) { return v_cons(h, t); }
Val opus_abi_v_clos(OpusFn fn, Env *env) { return v_clos(fn, env); }
Val opus_abi_v_vau(Env *static_env, Val params, Val env_param, Val body) {
    return v_vau(static_env, params, env_param, body);
}

/* Environments, pattern binding, calls, call/cc */
Env *opus_abi_rt_env_new(Env *parent) { return rt_env_new(parent); }
Val opus_abi_rt_env_define(Env *e, const char *name, Val val) { return rt_env_define(e, name, val); }
Val opus_abi_rt_env_get(Env *e, const char *name) { return rt_env_get(e, name); }
Val opus_abi_rt_bind_ptree(Env *e, Val pat, Val val) { return rt_bind_ptree(e, pat, val); }
Val opus_abi_rt_callcc(Val fn) { return rt_callcc(fn); }
Val opus_abi_rt_call(Val fn, Val args) { return rt_call(fn, args); }
Val opus_abi_rt_apply_dyn(Env *caller_env, Val fn, Val raw_args) { return rt_apply_dyn(caller_env, fn, raw_args); }

/* Arithmetic & comparison slow paths */
Val opus_abi_rt_add(Val x, Val y) { return rt_add(x, y); }
Val opus_abi_rt_sub(Val x, Val y) { return rt_sub(x, y); }
Val opus_abi_rt_mul(Val x, Val y) { return rt_mul(x, y); }
Val opus_abi_rt_div(Val x, Val y) { return rt_div(x, y); }
Val opus_abi_rt_mod(Val a, Val b) { return rt_mod(a, b); }
Val opus_abi_rt_neg(Val x) { return rt_neg(x); }
Val opus_abi_rt_abs(Val x) { return rt_abs(x); }
Val opus_abi_rt_min(Val a, Val b) { return rt_min(a, b); }
Val opus_abi_rt_max(Val a, Val b) { return rt_max(a, b); }
Val opus_abi_rt_even(Val x) { return rt_even(x); }
Val opus_abi_rt_odd(Val x) { return rt_odd(x); }
Val opus_abi_rt_eq(Val x, Val y) { return rt_eq(x, y); }
Val opus_abi_rt_neq(Val a, Val b) { return rt_neq(a, b); }
Val opus_abi_rt_lt(Val x, Val y) { return rt_lt(x, y); }
Val opus_abi_rt_le(Val x, Val y) { return rt_le(x, y); }
Val opus_abi_rt_gt(Val x, Val y) { return rt_gt(x, y); }
Val opus_abi_rt_ge(Val x, Val y) { return rt_ge(x, y); }

/* Refs, vectors, dicts */
Val opus_abi_rt_ref(Val x) { return rt_ref(x); }
Val opus_abi_rt_atomic_add(Val r, Val d) { return rt_atomic_add(r, d); }
Val opus_abi_rt_vec_new(Val n, Val init) { return rt_vec_new(n, init); }
Val opus_abi_rt_dict_new(void) { return rt_dict_new(); }
Val opus_abi_rt_dict_get(Val dv, Val key) { return rt_dict_get(dv, key); }
Val opus_abi_rt_dict_has(Val dv, Val key) { return rt_dict_has(dv, key); }
Val opus_abi_rt_dict_set(Val dv, Val key, Val val) { return rt_dict_set(dv, key, val); }
Val opus_abi_rt_dict_del(Val d, Val k) { return rt_dict_del(d, k); }
Val opus_abi_rt_dict_len(Val d) { return rt_dict_len(d); }

/* Strings & symbols */
Val opus_abi_rt_sym2str(Val x) { return rt_sym2str(x); }
Val opus_abi_rt_str2sym(Val x) { return rt_str2sym(x); }
Val opus_abi_rt_str_len(Val x) { return rt_str_len(x); }
Val opus_abi_rt_str2int(Val x) { return rt_str2int(x); }
Val opus_abi_rt_str2float(Val x) { return rt_str2float(x); }
Val opus_abi_rt_str_starts_with(Val a, Val b) { return rt_str_starts_with(a, b); }
Val opus_abi_rt_str_split(Val a, Val b) { return rt_str_split(a, b); }
Val opus_abi_rt_str_append2(Val a, Val b) { return rt_str_append2(a, b); }
Val opus_abi_rt_str_append3(Val a, Val b, Val c) { return rt_str_append3(a, b, c); }
Val opus_abi_rt_str_to_chars(Val v) { return rt_str_to_chars(v); }
Val opus_abi_rt_chars_to_str(Val v) { return rt_chars_to_str(v); }
Val opus_abi_rt_str_drop(Val s, Val nval) { return rt_str_drop(s, nval); }
Val opus_abi_rt_str_join(Val sep, Val xs) { return rt_str_join(sep, xs); }
Val opus_abi_rt_member(Val x, Val xs) { return rt_member(x, xs); }

/* I/O & OS */
Val opus_abi_rt_now_ms(void) { return rt_now_ms(); }
Val opus_abi_rt_newline(void) { return rt_newline(); }
Val opus_abi_rt_cli_args(void) { return rt_cli_args(); }
Val opus_abi_rt_num_cpus(void) { return rt_num_cpus(); }
Val opus_abi_rt_read_line(void) { return rt_read_line(); }
Val opus_abi_rt_display(Val x) { return rt_display(x); }
Val opus_abi_rt_show(Val x) { return rt_show(x); }
Val opus_abi_rt_getenv(Val k) { return rt_getenv(k); }
Val opus_abi_rt_read_file(Val p) { return rt_read_file(p); }
Val opus_abi_rt_write_file(Val p, Val c) { return rt_write_file(p, c); }
Val opus_abi_rt_file_exists(Val p) { return rt_file_exists(p); }
Val opus_abi_rt_exit(Val c) { return rt_exit(c); }
