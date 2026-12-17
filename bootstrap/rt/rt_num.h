/* rt_num.h - Arbitrary-precision GMP, float, unboxed int64_t arithmetic & basic primitives */
/* Arbitrary-precision + floating-point arithmetic with int64 fast path */
static Val p_add(Env *e, Val a) {
    (void)e;
    Val x = v_car(a), y = v_car(v_cdr(a));
    if (x.tag == T_INT && y.tag == T_INT) {
        int64_t r;
        if (!__builtin_add_overflow(x.as.i, y.as.i, &r)) return v_int(r);
    }
    if (x.tag == T_FLOAT || y.tag == T_FLOAT) return v_float(v_to_double(x) + v_to_double(y));
    mpz_t zx, zy, zr;
    v_to_mpz(x, zx); v_to_mpz(y, zy); mpz_init(zr);
    mpz_add(zr, zx, zy);
    Val out = v_big_from_mpz(zr);
    mpz_clear(zx); mpz_clear(zy); mpz_clear(zr);
    return out;
}

static Val p_sub(Env *e, Val a) {
    (void)e;
    Val x = v_car(a), y = v_car(v_cdr(a));
    if (x.tag == T_INT && y.tag == T_INT) {
        int64_t r;
        if (!__builtin_sub_overflow(x.as.i, y.as.i, &r)) return v_int(r);
    }
    if (x.tag == T_FLOAT || y.tag == T_FLOAT) return v_float(v_to_double(x) - v_to_double(y));
    mpz_t zx, zy, zr;
    v_to_mpz(x, zx); v_to_mpz(y, zy); mpz_init(zr);
    mpz_sub(zr, zx, zy);
    Val out = v_big_from_mpz(zr);
    mpz_clear(zx); mpz_clear(zy); mpz_clear(zr);
    return out;
}

static Val p_mul(Env *e, Val a) {
    (void)e;
    Val x = v_car(a), y = v_car(v_cdr(a));
    if (x.tag == T_INT && y.tag == T_INT) {
        int64_t r;
        if (!__builtin_mul_overflow(x.as.i, y.as.i, &r)) return v_int(r);
    }
    if (x.tag == T_FLOAT || y.tag == T_FLOAT) return v_float(v_to_double(x) * v_to_double(y));
    mpz_t zx, zy, zr;
    v_to_mpz(x, zx); v_to_mpz(y, zy); mpz_init(zr);
    mpz_mul(zr, zx, zy);
    Val out = v_big_from_mpz(zr);
    mpz_clear(zx); mpz_clear(zy); mpz_clear(zr);
    return out;
}

static Val p_div(Env *e, Val a) {
    (void)e;
    Val x = v_car(a), y = v_car(v_cdr(a));
    if (x.tag == T_INT && y.tag == T_INT) {
        if (y.as.i == 0) rt_die("divide by zero");
        if (!(x.as.i == INT64_MIN && y.as.i == -1)) return v_int(x.as.i / y.as.i);
    }
    if (x.tag == T_FLOAT || y.tag == T_FLOAT) {
        double dy = v_to_double(y);
        if (dy == 0.0) rt_die("divide by zero");
        return v_float(v_to_double(x) / dy);
    }
    mpz_t zx, zy, zr;
    v_to_mpz(x, zx); v_to_mpz(y, zy);
    if (mpz_sgn(zy) == 0) { mpz_clear(zx); mpz_clear(zy); rt_die("divide by zero"); }
    mpz_init(zr);
    mpz_tdiv_q(zr, zx, zy);
    Val out = v_big_from_mpz(zr);
    mpz_clear(zx); mpz_clear(zy); mpz_clear(zr);
    return out;
}

static Val p_mod(Env *e, Val a) {
    (void)e;
    Val x = v_car(a), y = v_car(v_cdr(a));
    if (x.tag == T_INT && y.tag == T_INT) {
        if (y.as.i == 0) rt_die("divide by zero");
        if (!(x.as.i == INT64_MIN && y.as.i == -1)) return v_int(x.as.i % y.as.i);
    }
    mpz_t zx, zy, zr;
    v_to_mpz(x, zx); v_to_mpz(y, zy);
    if (mpz_sgn(zy) == 0) { mpz_clear(zx); mpz_clear(zy); rt_die("divide by zero"); }
    mpz_init(zr);
    mpz_tdiv_r(zr, zx, zy);
    Val out = v_big_from_mpz(zr);
    mpz_clear(zx); mpz_clear(zy); mpz_clear(zr);
    return out;
}

static Val p_neg(Env *e, Val a) {
    (void)e;
    Val x = v_car(a);
    if (x.tag == T_INT && x.as.i != INT64_MIN) return v_int(-x.as.i);
    if (x.tag == T_FLOAT) return v_float(-x.as.f);
    mpz_t zx;
    v_to_mpz(x, zx);
    mpz_neg(zx, zx);
    Val out = v_big_from_mpz(zx);
    mpz_clear(zx);
    return out;
}

static int v_cmp_num(Val x, Val y) {
    if (x.tag == T_INT && y.tag == T_INT) {
        return (x.as.i > y.as.i) - (x.as.i < y.as.i);
    }
    if (x.tag == T_FLOAT || y.tag == T_FLOAT) {
        double dx = v_to_double(x), dy = v_to_double(y);
        return (dx > dy) - (dx < dy);
    }
    mpz_t zx, zy;
    v_to_mpz(x, zx); v_to_mpz(y, zy);
    int c = mpz_cmp(zx, zy);
    mpz_clear(zx); mpz_clear(zy);
    return c;
}

static Val p_floatq(Env *e, Val a) { (void)e; return v_bool(v_car(a).tag == T_FLOAT); }
static Val p_int2float(Env *e, Val a) { (void)e; return v_float(v_to_double(v_car(a))); }
static Val p_float2int(Env *e, Val a) { (void)e; return v_int((int64_t)v_to_double(v_car(a))); }
static Val p_str2float(Env *e, Val a) {
    (void)e;
    char *s = v_to_cstr(v_car(a));
    size_t i = (s[0] == '-' || s[0] == '+') ? 1 : 0;
    if (s[i] < '0' || s[i] > '9') { free(s); return v_bool(0); }
    char *end = NULL;
    double d = strtod(s, &end);
    int ok = (end && *end == '\0');
    free(s);
    return ok ? v_float(d) : v_bool(0);
}
static Val p_sqrt(Env *e, Val a) { (void)e; return v_float(sqrt(v_to_double(v_car(a)))); }
static Val p_sin(Env *e, Val a) { (void)e; return v_float(sin(v_to_double(v_car(a)))); }
static Val p_cos(Env *e, Val a) { (void)e; return v_float(cos(v_to_double(v_car(a)))); }
static Val p_tan(Env *e, Val a) { (void)e; return v_float(tan(v_to_double(v_car(a)))); }
static Val p_exp(Env *e, Val a) { (void)e; return v_float(exp(v_to_double(v_car(a)))); }
static Val p_log(Env *e, Val a) { (void)e; return v_float(log(v_to_double(v_car(a)))); }
static Val p_pow(Env *e, Val a) { (void)e; return v_float(pow(v_to_double(v_car(a)), v_to_double(v_car(v_cdr(a))))); }
static Val p_floor(Env *e, Val a) { (void)e; return v_int((int64_t)floor(v_to_double(v_car(a)))); }
static Val p_ceil(Env *e, Val a) { (void)e; return v_int((int64_t)ceil(v_to_double(v_car(a)))); }
static Val p_round(Env *e, Val a) { (void)e; return v_int((int64_t)llround(v_to_double(v_car(a)))); }

static Val p_eq(Env *e, Val a) { (void)e; return v_bool(v_eq(v_car(a), v_car(v_cdr(a)))); }
static Val p_neq(Env *e, Val a) { (void)e; return v_bool(!v_eq(v_car(a), v_car(v_cdr(a)))); }
static Val p_lt(Env *e, Val a) { (void)e; return v_bool(v_cmp_num(v_car(a), v_car(v_cdr(a))) < 0); }
static Val p_le(Env *e, Val a) { (void)e; return v_bool(v_cmp_num(v_car(a), v_car(v_cdr(a))) <= 0); }
static Val p_gt(Env *e, Val a) { (void)e; return v_bool(v_cmp_num(v_car(a), v_car(v_cdr(a))) > 0); }
static Val p_ge(Env *e, Val a) { (void)e; return v_bool(v_cmp_num(v_car(a), v_car(v_cdr(a))) >= 0); }
static Val p_not(Env *e, Val a) { (void)e; return v_bool(!v_truthy(v_car(a))); }
static Val p_id(Env *e, Val a) { (void)e; return v_car(a); }
static inline Val rt_id(Val x) { return x; }

/* Zero-allocation static inline fast paths for AOT codegen */
static inline Val rt_add(Val x, Val y) {
    if (__builtin_expect(x.tag == T_INT && y.tag == T_INT, 1)) {
        int64_t r;
        if (__builtin_expect(!__builtin_add_overflow(x.as.i, y.as.i, &r), 1)) return v_int(r);
    }
    return p_add(NULL, v_cons(x, v_cons(y, v_nil())));
}

static inline Val rt_sub(Val x, Val y) {
    if (__builtin_expect(x.tag == T_INT && y.tag == T_INT, 1)) {
        int64_t r;
        if (__builtin_expect(!__builtin_sub_overflow(x.as.i, y.as.i, &r), 1)) return v_int(r);
    }
    return p_sub(NULL, v_cons(x, v_cons(y, v_nil())));
}

static inline Val rt_mul(Val x, Val y) {
    if (__builtin_expect(x.tag == T_INT && y.tag == T_INT, 1)) {
        int64_t r;
        if (__builtin_expect(!__builtin_mul_overflow(x.as.i, y.as.i, &r), 1)) return v_int(r);
    }
    return p_mul(NULL, v_cons(x, v_cons(y, v_nil())));
}

static inline Val rt_div(Val x, Val y) {
    if (__builtin_expect(x.tag == T_INT && y.tag == T_INT && y.as.i != 0 && !(x.as.i == INT64_MIN && y.as.i == -1), 1)) {
        return v_int(x.as.i / y.as.i);
    }
    return p_div(NULL, v_cons(x, v_cons(y, v_nil())));
}

static inline Val rt_eq(Val x, Val y) {
    if (y.tag == T_NIL) return v_bool(x.tag == T_NIL);
    if (x.tag == T_NIL) return v_bool(y.tag == T_NIL);
    if (__builtin_expect(x.tag == T_INT && y.tag == T_INT, 1)) return v_bool(x.as.i == y.as.i);
    return v_bool(v_eq(x, y));
}

static inline Val rt_lt(Val x, Val y) {
    if (__builtin_expect(x.tag == T_INT && y.tag == T_INT, 1)) return v_bool(x.as.i < y.as.i);
    return v_bool(v_cmp_num(x, y) < 0);
}

static inline Val rt_le(Val x, Val y) {
    if (__builtin_expect(x.tag == T_INT && y.tag == T_INT, 1)) return v_bool(x.as.i <= y.as.i);
    return v_bool(v_cmp_num(x, y) <= 0);
}

static inline Val rt_gt(Val x, Val y) {
    if (__builtin_expect(x.tag == T_INT && y.tag == T_INT, 1)) return v_bool(x.as.i > y.as.i);
    return v_bool(v_cmp_num(x, y) > 0);
}

static inline Val rt_ge(Val x, Val y) {
    if (__builtin_expect(x.tag == T_INT && y.tag == T_INT, 1)) return v_bool(x.as.i >= y.as.i);
    return v_bool(v_cmp_num(x, y) >= 0);
}

static inline Val rt_null(Val x) { return v_bool(x.tag == T_NIL); }
static inline Val rt_not(Val x) { return v_bool(!v_truthy(x)); }

/* Unboxed int64_t overflow-checked helpers (set *_ovf = 1 on overflow/div0 for seamless BigInt deopt) */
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
    if (__builtin_expect(b == 0 || (a == INT64_MIN && b == -1), 0)) { *ovf = 1; return 0; }
    return a / b;
}
static Val p_abs(Env *e, Val a) { Val x = v_car(a); return v_cmp_num(x, v_int(0)) < 0 ? p_neg(e, a) : x; }
static Val p_min(Env *e, Val a) { (void)e; Val x = v_car(a), y = v_car(v_cdr(a)); return v_cmp_num(x, y) < 0 ? x : y; }
static Val p_max(Env *e, Val a) { (void)e; Val x = v_car(a), y = v_car(v_cdr(a)); return v_cmp_num(x, y) > 0 ? x : y; }
static Val p_even(Env *e, Val a) { Val m = p_mod(e, v_cons(v_car(a), v_cons(v_int(2), v_nil()))); return v_bool(v_eq(m, v_int(0))); }
static Val p_odd(Env *e, Val a) { Val m = p_mod(e, v_cons(v_car(a), v_cons(v_int(2), v_nil()))); return v_bool(!v_eq(m, v_int(0))); }

static Val p_cons(Env *e, Val a) { (void)e; return v_cons(v_car(a), v_car(v_cdr(a))); }
static Val p_car(Env *e, Val a) { (void)e; return v_car(v_car(a)); }
static Val p_cdr(Env *e, Val a) { (void)e; return v_cdr(v_car(a)); }
static Val p_cadr(Env *e, Val a) { (void)e; return v_car(v_cdr(v_car(a))); }
static Val p_caddr(Env *e, Val a) { (void)e; return v_car(v_cdr(v_cdr(v_car(a)))); }
static Val p_null(Env *e, Val a) { (void)e; return v_bool(v_car(a).tag == T_NIL); }
static Val p_list(Env *e, Val a) { (void)e; return a; }

static Val p_pairq(Env *e, Val a) { (void)e; return v_bool(v_car(a).tag == T_PAIR); }
static Val p_symq(Env *e, Val a) { (void)e; return v_bool(v_car(a).tag == T_SYM); }
static Val p_intq(Env *e, Val a) { (void)e; Val v = v_car(a); return v_bool(v.tag == T_INT || v.tag == T_BIGINT); }
static Val p_charq(Env *e, Val a) { (void)e; return v_bool(v_car(a).tag == T_CHAR); }
static Val p_boolq(Env *e, Val a) { (void)e; return v_bool(v_car(a).tag == T_BOOL); }
static Val p_sym2str(Env *e, Val a) { (void)e; return v_str(v_car(a).as.sym); }
static Val p_str2sym(Env *e, Val a) { (void)e; char *s = v_to_cstr(v_car(a)); Val r = v_sym(s); free(s); return r; }
static Val p_char2int(Env *e, Val a) { (void)e; return v_int(v_car(a).as.c); }
static Val p_int2char(Env *e, Val a) { (void)e; return v_char((int32_t)v_car(a).as.i); }

static Val p_wrap_trampoline(Env *clos_env, Val args) {
    Val op = rt_env_get(clos_env, "__wrapped_op");
    if (op.tag == T_VAU) {
        VauBox *vb = op.as.vau;
        Env *call_env = rt_env_new(vb->static_env);
        rt_bind_ptree(call_env, vb->params, args);
        return rt_eval(call_env, vb->body);
    }
    return rt_call(op, args);
}

static Val p_wrap(Env *e, Val a) {
    Env *ce = rt_env_new(e);
    rt_env_define(ce, "__wrapped_op", v_car(a));
    return v_clos(p_wrap_trampoline, ce);
}

static Val p_child(Env *e, Val a) {
    (void)e;
    Val p = v_car(a);
    if (p.tag != T_ENV) rt_die("child expects an environment");
    return v_env(rt_env_new(p.as.env));
}

static Val p_reverse(Env *e, Val a) {
    (void)e;
    Val lst = v_car(a), acc = v_nil();
    while (lst.tag == T_PAIR) {
        acc = v_cons(lst.as.pair->head, acc);
        lst = lst.as.pair->tail;
    }
    return acc;
}

static Val p_length(Env *e, Val a) {
    (void)e;
    int64_t n = 0;
    Val lst = v_car(a);
    while (lst.tag == T_PAIR) { n++; lst = lst.as.pair->tail; }
    return v_int(n);
}

static Val p_nth(Env *e, Val a) {
    (void)e;
    Val lst = v_car(a);
    int64_t n = v_car(v_cdr(a)).as.i;
    while (n > 0 && lst.tag == T_PAIR) { lst = lst.as.pair->tail; n--; }
    return v_car(lst);
}

static Val p_append(Env *e, Val a) {
    (void)e;
    Val x = v_car(a), y = v_car(v_cdr(a));
    Val rev = v_nil();
    while (x.tag == T_PAIR) { rev = v_cons(x.as.pair->head, rev); x = x.as.pair->tail; }
    Val acc = y;
    while (rev.tag == T_PAIR) { acc = v_cons(rev.as.pair->head, acc); rev = rev.as.pair->tail; }
    return acc;
}

static Val p_map(Env *e, Val a) {
    (void)e;
    Val fn = v_car(a), lst = v_car(v_cdr(a)), rev = v_nil();
    while (lst.tag == T_PAIR) {
        rev = v_cons(rt_call(fn, v_cons(lst.as.pair->head, v_nil())), rev);
        lst = lst.as.pair->tail;
    }
    Val acc = v_nil();
    while (rev.tag == T_PAIR) { acc = v_cons(rev.as.pair->head, acc); rev = rev.as.pair->tail; }
    return acc;
}

static Val p_filter(Env *e, Val a) {
    (void)e;
    Val pred = v_car(a), lst = v_car(v_cdr(a)), rev = v_nil();
    while (lst.tag == T_PAIR) {
        if (v_truthy(rt_call(pred, v_cons(lst.as.pair->head, v_nil())))) {
            rev = v_cons(lst.as.pair->head, rev);
        }
        lst = lst.as.pair->tail;
    }
    Val acc = v_nil();
    while (rev.tag == T_PAIR) { acc = v_cons(rev.as.pair->head, acc); rev = rev.as.pair->tail; }
    return acc;
}

static Val p_foldl(Env *e, Val a) {
    (void)e;
    Val fn = v_car(a), acc = v_car(v_cdr(a)), lst = v_car(v_cdr(v_cdr(a)));
    while (lst.tag == T_PAIR) {
        acc = rt_call(fn, v_cons(acc, v_cons(lst.as.pair->head, v_nil())));
        lst = lst.as.pair->tail;
    }
    return acc;
}

static Val p_foldr(Env *e, Val a) {
    Val fn = v_car(a), acc = v_car(v_cdr(a)), lst = p_reverse(e, v_cons(v_car(v_cdr(v_cdr(a))), v_nil()));
    while (lst.tag == T_PAIR) {
        acc = rt_call(fn, v_cons(lst.as.pair->head, v_cons(acc, v_nil())));
        lst = lst.as.pair->tail;
    }
    return acc;
}

static Val p_range(Env *e, Val a) {
    (void)e;
    int64_t n = v_car(a).as.i;
    Val acc = v_nil();
    for (int64_t i = n - 1; i >= 0; i--) acc = v_cons(v_int(i), acc);
    return acc;
}

static Val p_take(Env *e, Val a) {
    (void)e;
    int64_t n = v_car(a).as.i;
    Val lst = v_car(v_cdr(a)), rev = v_nil();
    while (n > 0 && lst.tag == T_PAIR) { rev = v_cons(lst.as.pair->head, rev); lst = lst.as.pair->tail; n--; }
    Val acc = v_nil();
    while (rev.tag == T_PAIR) { acc = v_cons(rev.as.pair->head, acc); rev = rev.as.pair->tail; }
    return acc;
}

static Val p_drop(Env *e, Val a) {
    (void)e;
    int64_t n = v_car(a).as.i;
    Val lst = v_car(v_cdr(a));
    while (n > 0 && lst.tag == T_PAIR) { lst = lst.as.pair->tail; n--; }
    return lst;
}

static Val p_zip(Env *e, Val a) {
    (void)e;
    Val xs = v_car(a), ys = v_car(v_cdr(a)), rev = v_nil();
    while (xs.tag == T_PAIR && ys.tag == T_PAIR) {
        rev = v_cons(v_cons(xs.as.pair->head, v_cons(ys.as.pair->head, v_nil())), rev);
        xs = xs.as.pair->tail;
        ys = ys.as.pair->tail;
    }
    Val acc = v_nil();
    while (rev.tag == T_PAIR) { acc = v_cons(rev.as.pair->head, acc); rev = rev.as.pair->tail; }
    return acc;
}

static Val p_any(Env *e, Val a) {
    (void)e;
    Val pred = v_car(a), lst = v_car(v_cdr(a));
    while (lst.tag == T_PAIR) {
        if (v_truthy(rt_call(pred, v_cons(lst.as.pair->head, v_nil())))) return v_bool(1);
        lst = lst.as.pair->tail;
    }
    return v_bool(0);
}

static Val p_all(Env *e, Val a) {
    (void)e;
    Val pred = v_car(a), lst = v_car(v_cdr(a));
    while (lst.tag == T_PAIR) {
        if (!v_truthy(rt_call(pred, v_cons(lst.as.pair->head, v_nil())))) return v_bool(0);
        lst = lst.as.pair->tail;
    }
    return v_bool(1);
}

static Val p_foreach(Env *e, Val a) {
    (void)e;
    Val fn = v_car(a), lst = v_car(v_cdr(a));
    while (lst.tag == T_PAIR) {
        rt_call(fn, v_cons(lst.as.pair->head, v_nil()));
        lst = lst.as.pair->tail;
    }
    return v_nil();
}

static Val p_show(Env *e, Val a) {
    (void)e;
    StrBuf sb;
    sb_init(&sb);
    v_render(&sb, v_car(a));
    Val r = v_str(sb.data);
    free(sb.data);
    return r;
}

static Val p_str2int(Env *e, Val a) {
    (void)e;
    char *s = v_to_cstr(v_car(a));
    if (s[0] == '\0') { free(s); return v_bool(0); }
    size_t i = (s[0] == '-' || s[0] == '+') ? 1 : 0;
    if (s[i] == '\0') { free(s); return v_bool(0); }
    for (; s[i]; i++) {
        if (s[i] < '0' || s[i] > '9') { free(s); return v_bool(0); }
    }
    mpz_t z;
    mpz_init(z);
    mpz_set_str(z, s, 10);
    free(s);
    Val r = v_big_from_mpz(z);
    mpz_clear(z);
    return r;
}

static Val p_display(Env *e, Val a) {
    (void)e;
    StrBuf sb;
    sb_init(&sb);
    v_render(&sb, v_car(a));
    fputs(sb.data, stdout);
    fflush(stdout);
    free(sb.data);
    return v_nil();
}

static Val p_displayln(Env *e, Val a) {
    p_display(e, a);
    fputc('\n', stdout);
    fflush(stdout);
    return v_nil();
}

static Val p_newline(Env *e, Val a) { (void)e; (void)a; fputc('\n', stdout); fflush(stdout); return v_nil(); }

static Val p_ref(Env *e, Val a) { (void)e; return v_ref(v_car(a)); }
static Val p_deref(Env *e, Val a) { (void)e; return v_car(a).as.ref->val; }
static Val p_refset(Env *e, Val a) { (void)e; Val r = v_car(a), v = v_car(v_cdr(a)); r.as.ref->val = v; return v; }
static Val p_atomic_add(Env *e, Val a) {
    (void)e;
    Val r = v_car(a), d = v_car(v_cdr(a));
    int64_t next = __atomic_add_fetch(&r.as.ref->val.as.i, d.as.i, __ATOMIC_SEQ_CST);
    return v_int(next);
}

