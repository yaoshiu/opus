#ifndef OPUS_RT_H
#define OPUS_RT_H

#define _POSIX_C_SOURCE 200809L
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <limits.h>
#include <math.h>
#include <time.h>
#include <unistd.h>
#include <signal.h>
#include <setjmp.h>
#include <pthread.h>
#include <sys/wait.h>
#include <sys/socket.h>
#include <sys/epoll.h>
#include <fcntl.h>
#include <errno.h>
#include <netinet/in.h>
#include <arpa/inet.h>
#include <dirent.h>
#include <dlfcn.h>
#include <ffi.h>
#include <gmp.h>

#ifdef OPUS_USE_GC
#define GC_THREADS
#include <gc/gc.h>
#define RT_ALLOC(sz)        GC_MALLOC(sz)
#define RT_ALLOC_ATOMIC(sz) GC_MALLOC_ATOMIC(sz)
#define RT_REALLOC(p, sz)   GC_REALLOC((p), (sz))
static void *rt_gmp_alloc(size_t sz) { return GC_MALLOC_ATOMIC(sz); }
static void *rt_gmp_realloc(void *ptr, size_t old_sz, size_t new_sz) { (void)old_sz; return GC_REALLOC(ptr, new_sz); }
static void rt_gmp_free(void *ptr, size_t sz) { (void)ptr; (void)sz; }
#else
#define RT_ALLOC(sz)        calloc(1, (sz))
#define RT_ALLOC_ATOMIC(sz) malloc(sz)
#define RT_REALLOC(p, sz)   realloc((p), (sz))
#endif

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

struct BigBox { mpz_t z; };
struct TextBox { size_t len; char data[]; };
struct Pair { Val head; Val tail; };
struct Binding { const char *name; Val val; Binding *next; };
struct Env { Env *parent; Binding *head; pthread_mutex_t mu; };
typedef Val (*OpusFn)(Env *env, Val args);
struct Closure { OpusFn fn; Env *env; };
struct RefBox { Val val; };
struct ContBox {
    jmp_buf jb;
    void *stack_lo;
    size_t stack_len;
    void *stack_copy;
    pthread_t owner;
};
struct VecBox { size_t len; Val *data; };

typedef struct DictEntry {
    uint64_t hash;
    Val key;
    Val val;
    struct DictEntry *next;
} DictEntry;

struct DictBox {
    pthread_mutex_t mu;
    DictEntry **buckets;
    size_t cap;
    size_t len;
};

struct ThreadBox {
    pthread_mutex_t mu;
    pthread_cond_t cv;
    int done;
    Val result;
};

typedef struct ChanNode {
    Val val;
    struct ChanNode *next;
} ChanNode;

struct ChanBox {
    pthread_mutex_t mu;
    pthread_cond_t cv;
    ChanNode *head;
    ChanNode *tail;
};

struct MVarBox {
    pthread_mutex_t mu;
    pthread_cond_t cv_full;
    pthread_cond_t cv_empty;
    int full;
    Val val;
};

struct VauBox {
    Env *static_env;
    Val params;
    Val env_param;
    Val body;
};

static inline Val v_nil(void) { Val v; v.tag = T_NIL; v.as.i = 0; return v; }
static inline Val v_int(int64_t x) { Val v; v.tag = T_INT; v.as.i = x; return v; }
static inline Val v_float(double x) { Val v; v.tag = T_FLOAT; v.as.f = x; return v; }
static inline Val v_bool(int b) { Val v; v.tag = T_BOOL; v.as.b = b ? 1 : 0; return v; }
static inline Val v_char(int32_t c) { Val v; v.tag = T_CHAR; v.as.c = c; return v; }
static inline Val v_env(Env *e) { Val v; v.tag = T_ENV; v.as.env = e; return v; }

#define RT_BT_CAP 16
static _Thread_local const char *rt_bt_ring[RT_BT_CAP];
static _Thread_local uint32_t rt_bt_pos = 0;

static inline void rt_bt_record(const char *fn) {
    rt_bt_ring[rt_bt_pos++ & (RT_BT_CAP - 1)] = fn;
}

static void rt_print_backtrace(void) {
    uint32_t count = rt_bt_pos < RT_BT_CAP ? rt_bt_pos : RT_BT_CAP;
    if (count == 0) return;
    fprintf(stderr, "Call trace (most recent calls first):\n");
    const char *prev = NULL;
    for (uint32_t i = 0; i < count; i++) {
        uint32_t idx = (rt_bt_pos - 1 - i) & (RT_BT_CAP - 1);
        const char *fn = rt_bt_ring[idx];
        if (fn && fn != prev) {
            fprintf(stderr, "  at %s\n", fn);
            prev = fn;
        }
    }
}

static __thread int rt_try_active = 0;
static __thread jmp_buf rt_try_jb;

static void rt_die(const char *msg) {
    if (rt_try_active) longjmp(rt_try_jb, 1);
    fprintf(stderr, "RuntimeError: %s\n", msg);
    rt_print_backtrace();
    exit(1);
}

static inline int v_is_num(Val v) {
    return v.tag == T_INT || v.tag == T_BIGINT || v.tag == T_FLOAT;
}

static inline double v_to_double(Val v) {
    if (v.tag == T_FLOAT) return v.as.f;
    if (v.tag == T_INT) return (double)v.as.i;
    if (v.tag == T_BIGINT) return mpz_get_d(v.as.big->z);
    rt_die("expected number");
    return 0.0;
}

static Val v_big_from_mpz(const mpz_t z) {
    if (mpz_fits_slong_p(z)) {
        return v_int((int64_t)mpz_get_si(z));
    }
    BigBox *b = (BigBox *)RT_ALLOC(sizeof(BigBox));
    mpz_init_set(b->z, z);
    Val v;
    v.tag = T_BIGINT;
    v.as.big = b;
    return v;
}

static Val v_bigint_str(const char *s) {
    mpz_t z;
    mpz_init(z);
    if (mpz_set_str(z, s, 10) != 0) {
        mpz_clear(z);
        rt_die("invalid bigint literal");
    }
    Val r = v_big_from_mpz(z);
    mpz_clear(z);
    return r;
}

static void v_to_mpz(Val v, mpz_t out) {
    if (v.tag == T_INT) {
        mpz_init_set_si(out, (long)v.as.i);
    } else if (v.tag == T_BIGINT) {
        mpz_init_set(out, v.as.big->z);
    } else {
        rt_die("expected integer");
    }
}

/* Thread-safe symbol interning */
typedef struct SymNode {
    char *text;
    struct SymNode *next;
} SymNode;

static SymNode *rt_sym_buckets[4096];
static pthread_mutex_t rt_sym_mu = PTHREAD_MUTEX_INITIALIZER;

static const char *rt_intern(const char *s) {
    uint32_t h = 2166136261u;
    for (const unsigned char *p = (const unsigned char *)s; *p; p++) {
        h ^= *p;
        h *= 16777619u;
    }
    uint32_t idx = h & 4095u;
    pthread_mutex_lock(&rt_sym_mu);
    for (SymNode *n = rt_sym_buckets[idx]; n; n = n->next) {
        if (strcmp(n->text, s) == 0) {
            const char *res = n->text;
            pthread_mutex_unlock(&rt_sym_mu);
            return res;
        }
    }
    SymNode *n = (SymNode *)malloc(sizeof(SymNode));
    n->text = strdup(s);
    n->next = rt_sym_buckets[idx];
    rt_sym_buckets[idx] = n;
    const char *res = n->text;
    pthread_mutex_unlock(&rt_sym_mu);
    return res;
}

static inline Val v_sym(const char *s) {
    Val v;
    v.tag = T_SYM;
    v.as.sym = rt_intern(s);
    return v;
}

static inline Val v_cons(Val h, Val t) {
    Pair *p = (Pair *)RT_ALLOC(sizeof(Pair));
    p->head = h;
    p->tail = t;
    Val v;
    v.tag = T_PAIR;
    v.as.pair = p;
    return v;
}

static inline Val v_clos(OpusFn fn, Env *env) {
    Closure *c = (Closure *)RT_ALLOC(sizeof(Closure));
    c->fn = fn;
    c->env = env;
    Val v;
    v.tag = T_CLOSURE;
    v.as.clos = c;
    return v;
}

static inline Val v_vau(Env *static_env, Val params, Val env_param, Val body) {
    VauBox *vb = (VauBox *)RT_ALLOC(sizeof(VauBox));
    vb->static_env = static_env;
    vb->params = params;
    vb->env_param = env_param;
    vb->body = body;
    Val v;
    v.tag = T_VAU;
    v.as.vau = vb;
    return v;
}

static inline Val v_ref(Val init) {
    RefBox *r = (RefBox *)RT_ALLOC(sizeof(RefBox));
    r->val = init;
    Val v;
    v.tag = T_REF;
    v.as.ref = r;
    return v;
}

static inline int v_truthy(Val v) {
    return !(v.tag == T_BOOL && v.as.b == 0);
}

static inline Val v_car(Val v) {
    if (v.tag != T_PAIR) rt_die("car expects a pair");
    return v.as.pair->head;
}

static inline Val v_cdr(Val v) {
    if (v.tag != T_PAIR) rt_die("cdr expects a pair");
    return v.as.pair->tail;
}

/* Environments */
static Env *rt_env_new(Env *parent) {
    Env *e = (Env *)RT_ALLOC(sizeof(Env));
    e->parent = parent;
    e->head = NULL;
    pthread_mutex_init(&e->mu, NULL);
    return e;
}

static Val rt_env_define(Env *e, const char *name, Val val) {
    const char *k = rt_intern(name);
    pthread_mutex_lock(&e->mu);
    for (Binding *b = e->head; b; b = b->next) {
        if (b->name == k) {
            b->val = val;
            pthread_mutex_unlock(&e->mu);
            return v_nil();
        }
    }
    Binding *b = (Binding *)RT_ALLOC(sizeof(Binding));
    b->name = k;
    b->val = val;
    b->next = e->head;
    e->head = b;
    pthread_mutex_unlock(&e->mu);
    return v_nil();
}

static Val rt_env_get(Env *e, const char *name) {
    const char *k = rt_intern(name);
    for (Env *cur = e; cur; cur = cur->parent) {
        pthread_mutex_lock(&cur->mu);
        for (Binding *b = cur->head; b; b = b->next) {
            if (b->name == k) {
                Val r = b->val;
                pthread_mutex_unlock(&cur->mu);
                return r;
            }
        }
        pthread_mutex_unlock(&cur->mu);
    }
    fprintf(stderr, "RuntimeError: '%s' not found\n", name);
    rt_print_backtrace();
    exit(1);
}

/* Recursive Kernel PTree destructuring bind */
static Val rt_bind_ptree(Env *e, Val pat, Val val) {
    if (pat.tag == T_NIL) {
        if (val.tag != T_NIL) rt_die("pattern match failed: expected ()");
        return v_nil();
    }
    if (pat.tag == T_SYM) {
        if (strcmp(pat.as.sym, "_") != 0) {
            rt_env_define(e, pat.as.sym, val);
        }
        return v_nil();
    }
    if (pat.tag == T_PAIR) {
        if (val.tag != T_PAIR) rt_die("pattern match failed: expected pair");
        rt_bind_ptree(e, pat.as.pair->head, val.as.pair->head);
        rt_bind_ptree(e, pat.as.pair->tail, val.as.pair->tail);
        return v_nil();
    }
    rt_die("invalid parameter pattern");
    return v_nil();
}

/* Forward declarations for dynamic fallback evaluator */
static Val rt_eval(Env *env, Val expr);
static Val rt_call(Val fn, Val args);

/* Idempotent thread future join */
static Val rt_thread_join(ThreadBox *tb) {
    pthread_mutex_lock(&tb->mu);
    while (!tb->done) {
        pthread_cond_wait(&tb->cv, &tb->mu);
    }
    Val r = tb->result;
    pthread_mutex_unlock(&tb->mu);
    return r;
}

/* ============================================================
 * First-class multi-shot continuations (call/cc) via C stack copying
 * Zero overhead for code that does not invoke call/cc!
 * ============================================================ */
static _Thread_local void *rt_stack_base = NULL;
static _Thread_local Val rt_cc_val;
static _Thread_local ContBox *rt_cc_target = NULL;

static void rt_set_stack_base(void *p) {
    rt_stack_base = p;
}

#if defined(__clang__)
#define RT_CC_NOOPT __attribute__((noinline, optnone))
#else
#define RT_CC_NOOPT __attribute__((noinline, optimize("O0")))
#endif

RT_CC_NOOPT
static void rt_cont_restore_trampoline(void) {
    volatile char pad[4096];
    pad[0] = 0;
    void *cur_sp = (void *)&pad[0];
#if defined(__x86_64__)
    __asm__ volatile ("mov %%rsp, %0" : "=r"(cur_sp));
#endif
    ContBox *target = rt_cc_target;
    /* Ensure our current stack frame (and memcpy's frame) sit strictly below target->stack_lo */
    if ((char *)cur_sp >= (char *)target->stack_lo - 2048) {
        rt_cont_restore_trampoline();
    }
    memcpy(target->stack_lo, target->stack_copy, target->stack_len);
    longjmp(target->jb, 1);
}

RT_CC_NOOPT
static Val rt_cont_invoke(ContBox *cb, Val val) {
    if (!pthread_equal(cb->owner, pthread_self())) {
        rt_die("call/cc: cannot invoke continuation from a different thread");
    }
    rt_cc_val = val;
    rt_cc_target = cb;
    rt_cont_restore_trampoline();
    return v_nil(); /* unreachable */
}

RT_CC_NOOPT
static Val rt_callcc(Val fn) {
    volatile char sp_marker = 0;
    if (!rt_stack_base) {
        rt_die("call/cc: stack base not initialized");
    }
    ContBox *cb = (ContBox *)RT_ALLOC(sizeof(ContBox));
    cb->owner = pthread_self();
    void *cur_sp = (void *)&sp_marker;
#if defined(__x86_64__)
    __asm__ volatile ("mov %%rsp, %0" : "=r"(cur_sp));
#endif
    char *hi = (char *)rt_stack_base;
    char *lo = (char *)cur_sp - 128;
    if (hi <= lo) {
        rt_die("call/cc: unexpected stack growth direction");
    }
    size_t len = (size_t)(hi - lo);
    cb->stack_lo = lo;
    cb->stack_len = len;
    cb->stack_copy = RT_ALLOC(len);
    if (setjmp(cb->jb) == 0) {
        memcpy(cb->stack_copy, cb->stack_lo, cb->stack_len);
        Val k;
        k.tag = T_CONT;
        k.as.cont = cb;
        return rt_call(fn, v_cons(k, v_nil()));
    } else {
        return rt_cc_val;
    }
}

static Val p_callcc(Env *e, Val a) {
    (void)e;
    return rt_callcc(v_car(a));
}

static Val rt_call(Val fn, Val args) {
    if (fn.tag == T_CLOSURE) {
        return fn.as.clos->fn(fn.as.clos->env, args);
    }
    if (fn.tag == T_CONT) {
        Val arg = (args.tag == T_PAIR) ? args.as.pair->head : v_nil();
        return rt_cont_invoke(fn.as.cont, arg);
    }
    if (fn.tag == T_THREAD) {
        if (args.tag != T_NIL) rt_die("thread future expects 0 arguments");
        return rt_thread_join(fn.as.thr);
    }
    if (fn.tag == T_ENV) {
        return rt_eval(fn.as.env, v_car(args));
    }
    rt_die("attempt to call non-function");
    return v_nil();
}

/* Dynamic application when head may be a runtime T_VAU, T_ENV, T_CLOSURE, or T_THREAD */
static Val rt_apply_dyn(Env *caller_env, Val fn, Val raw_args) {
    if (fn.tag == T_VAU) {
        VauBox *vb = fn.as.vau;
        Env *call_env = rt_env_new(vb->static_env);
        rt_bind_ptree(call_env, vb->params, raw_args);
        if (vb->env_param.tag == T_SYM && strcmp(vb->env_param.as.sym, "_") != 0) {
            rt_env_define(call_env, vb->env_param.as.sym, v_env(caller_env));
        }
        return rt_eval(call_env, vb->body);
    }
    /* Applicative: evaluate args in caller_env then call */
    Val rev = v_nil();
    Val cur = raw_args;
    while (cur.tag == T_PAIR) {
        rev = v_cons(rt_eval(caller_env, cur.as.pair->head), rev);
        cur = cur.as.pair->tail;
    }
    Val evaled = v_nil();
    while (rev.tag == T_PAIR) {
        evaled = v_cons(rev.as.pair->head, evaled);
        rev = rev.as.pair->tail;
    }
    return rt_call(fn, evaled);
}

/* Mini dynamic Kernel evaluator fallback for residual dynamic $vau / first-class env */
static Val p_wrap(Env *e, Val a);
static Val rt_eval(Env *env, Val expr) {
    switch (expr.tag) {
        case T_NIL: case T_INT: case T_BIGINT: case T_FLOAT: case T_BOOL: case T_CHAR: case T_TEXT:
        case T_CLOSURE: case T_REF: case T_VEC: case T_DICT:
        case T_THREAD: case T_CHAN: case T_MVAR: case T_ENV: case T_VAU: case T_CONT:
            return expr;
        case T_SYM:
            return rt_env_get(env, expr.as.sym);
        case T_PAIR: {
            Val hd = expr.as.pair->head;
            Val args = expr.as.pair->tail;
            if (hd.tag == T_SYM) {
                const char *s = hd.as.sym;
                if (strcmp(s, "$quote") == 0) return v_car(args);
                if (strcmp(s, "$if") == 0) {
                    Val c = rt_eval(env, v_car(args));
                    if (v_truthy(c)) return rt_eval(env, v_car(v_cdr(args)));
                    return rt_eval(env, v_car(v_cdr(v_cdr(args))));
                }
                if (strcmp(s, "$begin") == 0) {
                    Val res = v_nil();
                    Val cur = args;
                    while (cur.tag == T_PAIR) {
                        res = rt_eval(env, cur.as.pair->head);
                        cur = cur.as.pair->tail;
                    }
                    return res;
                }
                if (strcmp(s, "$define!") == 0) {
                    Val lhs = v_car(args);
                    if (lhs.tag == T_PAIR) {
                        Val body = v_cdr(args);
                        Val bexpr = (v_cdr(body).tag == T_NIL) ? v_car(body) : v_cons(v_sym("$begin"), body);
                        Val cur_lhs = lhs;
                        Val cur_rhs = bexpr;
                        while (cur_lhs.tag == T_PAIR) {
                            cur_rhs = v_cons(v_sym("$lambda"), v_cons(v_cdr(cur_lhs), v_cons(cur_rhs, v_nil())));
                            cur_lhs = v_car(cur_lhs);
                        }
                        Val val = rt_eval(env, cur_rhs);
                        return rt_bind_ptree(env, cur_lhs, val);
                    }
                    Val rhs = rt_eval(env, v_car(v_cdr(args)));
                    return rt_bind_ptree(env, lhs, rhs);
                }
                if (strcmp(s, "raw-def!") == 0) {
                    Val lhs = v_car(args);
                    Val rhs = rt_eval(env, v_car(v_cdr(args)));
                    return rt_bind_ptree(env, lhs, rhs);
                }
                if (strcmp(s, "$vau") == 0) {
                    return v_vau(env, v_car(args), v_car(v_cdr(args)), v_car(v_cdr(v_cdr(args))));
                }
                if (strcmp(s, "$lambda") == 0) {
                    Val op = v_vau(env, v_car(args), v_sym("_"), v_car(v_cdr(args)));
                    return p_wrap(env, v_cons(op, v_nil()));
                }
                if (strcmp(s, "$comptime!") == 0) {
                    return rt_eval(env, v_car(args));
                }
                if (strcmp(s, "env") == 0 && args.tag == T_NIL) {
                    return v_env(env);
                }
            }
            Val fn = rt_eval(env, hd);
            return rt_apply_dyn(env, fn, args);
        }
    }
    return v_nil();
}

/* Equality */
static int v_eq(Val a, Val b) {
    if (v_is_num(a) && v_is_num(b)) {
        if (a.tag == T_INT && b.tag == T_INT) return a.as.i == b.as.i;
        if (a.tag == T_FLOAT || b.tag == T_FLOAT) return v_to_double(a) == v_to_double(b);
        mpz_t za, zb;
        v_to_mpz(a, za);
        v_to_mpz(b, zb);
        int eq = (mpz_cmp(za, zb) == 0);
        mpz_clear(za);
        mpz_clear(zb);
        return eq;
    }
    if (a.tag != b.tag) return 0;
    switch (a.tag) {
        case T_NIL: return 1;
        case T_BOOL: return a.as.b == b.as.b;
        case T_CHAR: return a.as.c == b.as.c;
        case T_SYM: return a.as.sym == b.as.sym;
        case T_TEXT:
            return a.as.txt->len == b.as.txt->len &&
                   memcmp(a.as.txt->data, b.as.txt->data, a.as.txt->len) == 0;
        case T_REF: return a.as.ref == b.as.ref;
        case T_VEC: return a.as.vec == b.as.vec;
        case T_DICT: return a.as.dict == b.as.dict;
        case T_CONT: return a.as.cont == b.as.cont;
        case T_PAIR: return v_eq(a.as.pair->head, b.as.pair->head) && v_eq(a.as.pair->tail, b.as.pair->tail);
        default: return 0;
    }
}

/* SipHash-2-4 (keyed per-process for hash-DoS resistance) */
static uint64_t rt_sip_k0 = 0x0706050403020100ULL;
static uint64_t rt_sip_k1 = 0x0f0e0d0c0b0a0908ULL;

static inline uint64_t rt_rotl64(uint64_t x, int b) {
    return (x << b) | (x >> (64 - b));
}

#define SIPROUND do { \
    v0 += v1; v1 = rt_rotl64(v1, 13); v1 ^= v0; v0 = rt_rotl64(v0, 32); \
    v2 += v3; v3 = rt_rotl64(v3, 16); v3 ^= v2; \
    v0 += v3; v3 = rt_rotl64(v3, 21); v3 ^= v0; \
    v2 += v1; v1 = rt_rotl64(v1, 17); v1 ^= v2; v2 = rt_rotl64(v2, 32); \
} while (0)

static uint64_t rt_siphash24(const uint8_t *in, size_t inlen) {
    uint64_t v0 = 0x736f6d6570736575ULL ^ rt_sip_k0;
    uint64_t v1 = 0x646f72616e646f6dULL ^ rt_sip_k1;
    uint64_t v2 = 0x6c7967656e657261ULL ^ rt_sip_k0;
    uint64_t v3 = 0x7465646279746573ULL ^ rt_sip_k1;
    uint64_t b = ((uint64_t)inlen) << 56;
    const uint8_t *end = in + (inlen & ~(size_t)7);
    for (; in != end; in += 8) {
        uint64_t m;
        memcpy(&m, in, 8);
        v3 ^= m;
        SIPROUND; SIPROUND;
        v0 ^= m;
    }
    switch (inlen & 7) {
        case 7: b |= ((uint64_t)in[6]) << 48; /* fallthrough */
        case 6: b |= ((uint64_t)in[5]) << 40; /* fallthrough */
        case 5: b |= ((uint64_t)in[4]) << 32; /* fallthrough */
        case 4: b |= ((uint64_t)in[3]) << 24; /* fallthrough */
        case 3: b |= ((uint64_t)in[2]) << 16; /* fallthrough */
        case 2: b |= ((uint64_t)in[1]) << 8;  /* fallthrough */
        case 1: b |= ((uint64_t)in[0]); break;
        case 0: break;
    }
    v3 ^= b;
    SIPROUND; SIPROUND;
    v0 ^= b;
    v2 ^= 0xff;
    SIPROUND; SIPROUND; SIPROUND; SIPROUND;
    return v0 ^ v1 ^ v2 ^ v3;
}

static inline uint64_t rt_siphash_u64(uint64_t x) {
    uint64_t v0 = 0x736f6d6570736575ULL ^ rt_sip_k0;
    uint64_t v1 = 0x646f72616e646f6dULL ^ rt_sip_k1;
    uint64_t v2 = 0x6c7967656e657261ULL ^ rt_sip_k0;
    uint64_t v3 = 0x7465646279746573ULL ^ rt_sip_k1;
    v3 ^= x;
    SIPROUND; SIPROUND;
    v0 ^= x;
    uint64_t b = 8ULL << 56;
    v3 ^= b;
    SIPROUND; SIPROUND;
    v0 ^= b;
    v2 ^= 0xff;
    SIPROUND; SIPROUND; SIPROUND; SIPROUND;
    return v0 ^ v1 ^ v2 ^ v3;
}

static uint64_t v_hash(Val v) {
    switch (v.tag) {
        case T_NIL: return rt_siphash_u64(0x1111ULL);
        case T_INT: return rt_siphash_u64((uint64_t)v.as.i);
        case T_FLOAT: {
            double d = (v.as.f == 0.0) ? 0.0 : v.as.f;
            if (isfinite(d) && floor(d) == d && d >= (double)INT64_MIN && d < (double)INT64_MAX) {
                return rt_siphash_u64((uint64_t)(int64_t)d);
            }
            uint64_t bits;
            memcpy(&bits, &d, 8);
            return rt_siphash_u64(bits);
        }
        case T_BIGINT: {
            if (mpz_fits_slong_p(v.as.big->z)) return rt_siphash_u64((uint64_t)(int64_t)mpz_get_si(v.as.big->z));
            char *s = mpz_get_str(NULL, 16, v.as.big->z);
            uint64_t h = rt_siphash24((const uint8_t *)s, strlen(s));
#ifndef OPUS_USE_GC
            free(s);
#endif
            return h;
        }
        case T_BOOL: return rt_siphash_u64(v.as.b ? 0x2222ULL : 0x3333ULL);
        case T_CHAR: return rt_siphash_u64((uint64_t)(uint32_t)v.as.c ^ 0x4444ULL);
        case T_SYM: return rt_siphash24((const uint8_t *)v.as.sym, strlen(v.as.sym));
        case T_TEXT: return rt_siphash24((const uint8_t *)v.as.txt->data, v.as.txt->len);
        case T_PAIR: {
            uint64_t pair_h[2] = { v_hash(v.as.pair->head), v_hash(v.as.pair->tail) };
            return rt_siphash24((const uint8_t *)pair_h, sizeof(pair_h));
        }
        default: return rt_siphash_u64((uint64_t)(uintptr_t)v.as.ref);
    }
}

/* Compact flat UTF-8 Text constructors */
static inline Val v_text_n(const char *s, size_t n) {
    TextBox *tb = (TextBox *)RT_ALLOC_ATOMIC(sizeof(TextBox) + n + 1);
    tb->len = n;
    if (n > 0) memcpy(tb->data, s, n);
    tb->data[n] = '\0';
    Val v; v.tag = T_TEXT; v.as.txt = tb; return v;
}

static inline Val v_text_cstr(const char *s) {
    return v_text_n(s, strlen(s));
}

/* Strings (contiguous UTF-8 T_TEXT) <-> char lists */
static inline Val v_str(const char *s) {
    return v_text_cstr(s);
}

static Val v_chars_n(const char *s, size_t n) {
    Val acc = v_nil();
    for (size_t i = n; i > 0; i--) {
        acc = v_cons(v_char((unsigned char)s[i - 1]), acc);
    }
    return acc;
}

static int v_is_str(Val v) {
    if (v.tag == T_NIL) return 1;
    while (v.tag == T_PAIR) {
        if (v.as.pair->head.tag != T_CHAR) return 0;
        v = v.as.pair->tail;
    }
    return v.tag == T_NIL;
}

static char *v_to_cstr(Val v) {
    if (v.tag == T_TEXT) {
        char *buf = (char *)malloc(v.as.txt->len + 1);
        memcpy(buf, v.as.txt->data, v.as.txt->len + 1);
        return buf;
    }
    size_t len = 0;
    Val cur = v;
    while (cur.tag == T_PAIR) {
        if (cur.as.pair->head.tag != T_CHAR) rt_die("expected string");
        len++;
        cur = cur.as.pair->tail;
    }
    if (cur.tag != T_NIL) rt_die("expected string");
    char *buf = (char *)malloc(len + 1);
    size_t i = 0;
    cur = v;
    while (cur.tag == T_PAIR) {
        buf[i++] = (char)cur.as.pair->head.as.c;
        cur = cur.as.pair->tail;
    }
    buf[len] = '\0';
    return buf;
}

/* Render */
typedef struct {
    char *data;
    size_t len;
    size_t cap;
} StrBuf;

static void sb_init(StrBuf *sb) {
    sb->cap = 64;
    sb->len = 0;
    sb->data = (char *)malloc(sb->cap);
    sb->data[0] = '\0';
}

static void sb_puts(StrBuf *sb, const char *s) {
    size_t n = strlen(s);
    if (sb->len + n + 1 > sb->cap) {
        while (sb->len + n + 1 > sb->cap) sb->cap *= 2;
        sb->data = (char *)realloc(sb->data, sb->cap);
    }
    memcpy(sb->data + sb->len, s, n + 1);
    sb->len += n;
}

static void sb_putc(StrBuf *sb, char c) {
    char tmp[2] = {c, '\0'};
    sb_puts(sb, tmp);
}

static void v_render(StrBuf *sb, Val v) {
    char tmp[64];
    switch (v.tag) {
        case T_NIL: sb_puts(sb, "()"); break;
        case T_INT: snprintf(tmp, sizeof(tmp), "%lld", (long long)v.as.i); sb_puts(sb, tmp); break;
        case T_FLOAT: snprintf(tmp, sizeof(tmp), "%.15g", v.as.f); sb_puts(sb, tmp); break;
        case T_BIGINT: {
            char *s = mpz_get_str(NULL, 10, v.as.big->z);
            sb_puts(sb, s);
#ifndef OPUS_USE_GC
            free(s);
#endif
            break;
        }
        case T_BOOL: sb_puts(sb, v.as.b ? "true" : "false"); break;
        case T_CHAR: sb_putc(sb, (char)v.as.c); break;
        case T_SYM: sb_puts(sb, v.as.sym); break;
        case T_TEXT: sb_puts(sb, v.as.txt->data); break;
        case T_CLOSURE: case T_VAU: sb_puts(sb, "#<operative>"); break;
        case T_CONT: sb_puts(sb, "#<continuation>"); break;
        case T_ENV: sb_puts(sb, "#<env>"); break;
        case T_REF: sb_puts(sb, "#<ref>"); break;
        case T_VEC: sb_puts(sb, "#<vec>"); break;
        case T_DICT: sb_puts(sb, "#<dict>"); break;
        case T_THREAD: sb_puts(sb, "#<thread>"); break;
        case T_CHAN: sb_puts(sb, "#<chan>"); break;
        case T_MVAR: sb_puts(sb, "#<mvar>"); break;
        case T_PAIR:
            if (v_is_str(v)) {
                char *s = v_to_cstr(v);
                sb_puts(sb, s);
                free(s);
            } else {
                sb_putc(sb, '(');
                v_render(sb, v.as.pair->head);
                Val cur = v.as.pair->tail;
                while (cur.tag == T_PAIR) {
                    sb_putc(sb, ' ');
                    v_render(sb, cur.as.pair->head);
                    cur = cur.as.pair->tail;
                }
                if (cur.tag != T_NIL) {
                    sb_puts(sb, " . ");
                    v_render(sb, cur);
                }
                sb_putc(sb, ')');
            }
            break;
    }
}

/* CLI args storage */
static int rt_argc = 0;
static char **rt_argv = NULL;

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

static Val p_str_append(Env *e, Val a) {
    (void)e;
    StrBuf sb;
    sb_init(&sb);
    while (a.tag == T_PAIR) {
        char *s = v_to_cstr(a.as.pair->head);
        sb_puts(&sb, s);
        free(s);
        a = a.as.pair->tail;
    }
    Val r = v_str(sb.data);
    free(sb.data);
    return r;
}

static Val p_str_len(Env *e, Val a) { (void)e; return p_length(e, a); }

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

/* Native O(1) mutable vectors (with static inline fast paths) */
static inline Val rt_vec_get(Val v, Val idx) {
    VecBox *vb = v.as.vec;
    int64_t i = idx.as.i;
    if (__builtin_expect(i < 0 || (size_t)i >= vb->len, 0)) rt_die("vec-get!: index out of bounds");
    return vb->data[i];
}

static inline Val rt_vec_set(Val v, Val idx, Val val) {
    VecBox *vb = v.as.vec;
    int64_t i = idx.as.i;
    if (__builtin_expect(i < 0 || (size_t)i >= vb->len, 0)) rt_die("vec-set!: index out of bounds");
    vb->data[i] = val;
    return val;
}

static inline Val rt_vec_len(Val v) { return v_int((int64_t)v.as.vec->len); }

static Val p_vec_new(Env *e, Val a) {
    (void)e;
    int64_t n = v_car(a).as.i;
    Val init = v_car(v_cdr(a));
    if (n < 0) rt_die("vec!: negative length");
    VecBox *vb = (VecBox *)RT_ALLOC(sizeof(VecBox));
    vb->len = (size_t)n;
    vb->data = (Val *)RT_ALLOC(sizeof(Val) * (vb->len > 0 ? vb->len : 1));
    for (size_t i = 0; i < vb->len; i++) vb->data[i] = init;
    Val v; v.tag = T_VEC; v.as.vec = vb; return v;
}

static Val p_list2vec(Env *e, Val a) {
    Val lst = v_car(a);
    int64_t n = p_length(e, a).as.i;
    VecBox *vb = (VecBox *)RT_ALLOC(sizeof(VecBox));
    vb->len = (size_t)n;
    vb->data = (Val *)RT_ALLOC(sizeof(Val) * (vb->len > 0 ? vb->len : 1));
    for (size_t i = 0; i < vb->len; i++) {
        vb->data[i] = lst.as.pair->head;
        lst = lst.as.pair->tail;
    }
    Val v; v.tag = T_VEC; v.as.vec = vb; return v;
}

static Val p_vec_get(Env *e, Val a) { (void)e; return rt_vec_get(v_car(a), v_car(v_cdr(a))); }
static Val p_vec_set(Env *e, Val a) { (void)e; return rt_vec_set(v_car(a), v_car(v_cdr(a)), v_car(v_cdr(v_cdr(a)))); }
static Val p_vec_len(Env *e, Val a) { (void)e; return rt_vec_len(v_car(a)); }

static Val p_vec2list(Env *e, Val a) {
    (void)e;
    VecBox *vb = v_car(a).as.vec;
    Val acc = v_nil();
    for (size_t i = vb->len; i > 0; i--) acc = v_cons(vb->data[i - 1], acc);
    return acc;
}

/* Native O(1) thread-safe SipHash-2-4 Hash Table Dictionaries */
static void rt_dict_rehash(DictBox *db, size_t new_cap) {
    DictEntry **nb = (DictEntry **)RT_ALLOC(sizeof(DictEntry *) * new_cap);
    size_t mask = new_cap - 1;
    for (size_t i = 0; i < db->cap; i++) {
        DictEntry *cur = db->buckets[i];
        while (cur) {
            DictEntry *nxt = cur->next;
            size_t idx = (size_t)(cur->hash & mask);
            cur->next = nb[idx];
            nb[idx] = cur;
            cur = nxt;
        }
    }
    db->buckets = nb;
    db->cap = new_cap;
}

static inline Val rt_dict_get(Val dv, Val key) {
    DictBox *db = dv.as.dict;
    uint64_t h = v_hash(key);
    pthread_mutex_lock(&db->mu);
    size_t idx = (size_t)(h & (db->cap - 1));
    for (DictEntry *cur = db->buckets[idx]; cur; cur = cur->next) {
        if (cur->hash == h && v_eq(cur->key, key)) {
            Val r = cur->val;
            pthread_mutex_unlock(&db->mu);
            return r;
        }
    }
    pthread_mutex_unlock(&db->mu);
    return v_nil();
}

static inline Val rt_dict_has(Val dv, Val key) {
    DictBox *db = dv.as.dict;
    uint64_t h = v_hash(key);
    pthread_mutex_lock(&db->mu);
    size_t idx = (size_t)(h & (db->cap - 1));
    for (DictEntry *cur = db->buckets[idx]; cur; cur = cur->next) {
        if (cur->hash == h && v_eq(cur->key, key)) {
            pthread_mutex_unlock(&db->mu);
            return v_bool(1);
        }
    }
    pthread_mutex_unlock(&db->mu);
    return v_bool(0);
}

static inline Val rt_dict_set(Val dv, Val key, Val val) {
    DictBox *db = dv.as.dict;
    uint64_t h = v_hash(key);
    pthread_mutex_lock(&db->mu);
    if (__builtin_expect((db->len + 1) * 10 >= db->cap * 7, 0)) {
        rt_dict_rehash(db, db->cap * 2);
    }
    size_t idx = (size_t)(h & (db->cap - 1));
    for (DictEntry *cur = db->buckets[idx]; cur; cur = cur->next) {
        if (cur->hash == h && v_eq(cur->key, key)) {
            cur->val = val;
            pthread_mutex_unlock(&db->mu);
            return val;
        }
    }
    DictEntry *de = (DictEntry *)RT_ALLOC(sizeof(DictEntry));
    de->hash = h; de->key = key; de->val = val; de->next = db->buckets[idx];
    db->buckets[idx] = de;
    db->len++;
    pthread_mutex_unlock(&db->mu);
    return val;
}

static Val p_dict_new(Env *e, Val a) {
    (void)e; (void)a;
    DictBox *db = (DictBox *)RT_ALLOC(sizeof(DictBox));
    pthread_mutex_init(&db->mu, NULL);
    db->cap = 16;
    db->buckets = (DictEntry **)RT_ALLOC(sizeof(DictEntry *) * db->cap);
    db->len = 0;
    Val v; v.tag = T_DICT; v.as.dict = db; return v;
}

static Val p_dict_get(Env *e, Val a) { (void)e; return rt_dict_get(v_car(a), v_car(v_cdr(a))); }
static Val p_dict_has(Env *e, Val a) { (void)e; return rt_dict_has(v_car(a), v_car(v_cdr(a))); }
static Val p_dict_set(Env *e, Val a) { (void)e; return rt_dict_set(v_car(a), v_car(v_cdr(a)), v_car(v_cdr(v_cdr(a)))); }

static Val p_dict_del(Env *e, Val a) {
    (void)e;
    DictBox *db = v_car(a).as.dict;
    Val key = v_car(v_cdr(a));
    uint64_t h = v_hash(key);
    pthread_mutex_lock(&db->mu);
    size_t idx = (size_t)(h & (db->cap - 1));
    DictEntry **pp = &db->buckets[idx];
    while (*pp) {
        if ((*pp)->hash == h && v_eq((*pp)->key, key)) { *pp = (*pp)->next; db->len--; break; }
        pp = &(*pp)->next;
    }
    pthread_mutex_unlock(&db->mu);
    return v_nil();
}

static Val p_dict_len(Env *e, Val a) {
    (void)e;
    DictBox *db = v_car(a).as.dict;
    pthread_mutex_lock(&db->mu);
    int64_t n = (int64_t)db->len;
    pthread_mutex_unlock(&db->mu);
    return v_int(n);
}

static Val p_dict_keys(Env *e, Val a) {
    (void)e;
    DictBox *db = v_car(a).as.dict;
    pthread_mutex_lock(&db->mu);
    Val acc = v_nil();
    for (size_t i = 0; i < db->cap; i++) {
        for (DictEntry *cur = db->buckets[i]; cur; cur = cur->next) acc = v_cons(cur->key, acc);
    }
    pthread_mutex_unlock(&db->mu);
    return acc;
}

/* Compact flat UTF-8 Text primitives (zero char-list allocation!) */
static inline Val rt_text_from(Val v) {
    if (v.tag == T_TEXT) return v;
    char *s = v_to_cstr(v);
    Val r = v_text_cstr(s);
    free(s);
    return r;
}

static inline Val rt_text_len(Val v) {
    if (v.tag == T_TEXT) return v_int((int64_t)v.as.txt->len);
    Val t = rt_text_from(v);
    return v_int((int64_t)t.as.txt->len);
}

static inline Val rt_text_starts_with(Val pref, Val txt) {
    TextBox *p = (pref.tag == T_TEXT) ? pref.as.txt : rt_text_from(pref).as.txt;
    TextBox *t = (txt.tag == T_TEXT) ? txt.as.txt : rt_text_from(txt).as.txt;
    if (p->len > t->len) return v_bool(0);
    return v_bool(memcmp(t->data, p->data, p->len) == 0);
}

static inline Val rt_text_append2(Val a, Val b) {
    TextBox *ta = (a.tag == T_TEXT) ? a.as.txt : rt_text_from(a).as.txt;
    TextBox *tb = (b.tag == T_TEXT) ? b.as.txt : rt_text_from(b).as.txt;
    size_t tot = ta->len + tb->len;
    TextBox *out = (TextBox *)RT_ALLOC_ATOMIC(sizeof(TextBox) + tot + 1);
    out->len = tot;
    if (ta->len) memcpy(out->data, ta->data, ta->len);
    if (tb->len) memcpy(out->data + ta->len, tb->data, tb->len);
    out->data[tot] = '\0';
    Val v; v.tag = T_TEXT; v.as.txt = out; return v;
}

static inline Val rt_text_append3(Val a, Val b, Val c) {
    TextBox *ta = (a.tag == T_TEXT) ? a.as.txt : rt_text_from(a).as.txt;
    TextBox *tb = (b.tag == T_TEXT) ? b.as.txt : rt_text_from(b).as.txt;
    TextBox *tc = (c.tag == T_TEXT) ? c.as.txt : rt_text_from(c).as.txt;
    size_t tot = ta->len + tb->len + tc->len;
    TextBox *out = (TextBox *)RT_ALLOC_ATOMIC(sizeof(TextBox) + tot + 1);
    out->len = tot;
    if (ta->len) memcpy(out->data, ta->data, ta->len);
    if (tb->len) memcpy(out->data + ta->len, tb->data, tb->len);
    if (tc->len) memcpy(out->data + ta->len + tb->len, tc->data, tc->len);
    out->data[tot] = '\0';
    Val v; v.tag = T_TEXT; v.as.txt = out; return v;
}

static inline Val rt_text_split(Val sep, Val txt) {
    TextBox *d = (sep.tag == T_TEXT) ? sep.as.txt : rt_text_from(sep).as.txt;
    TextBox *t = (txt.tag == T_TEXT) ? txt.as.txt : rt_text_from(txt).as.txt;
    Val parts = v_nil();
    if (d->len == 0) {
        return v_cons(v_text_n(t->data, t->len), v_nil());
    }
    const char *cur = t->data;
    const char *end = t->data + t->len;
    if (d->len == 1) {
        char ch = d->data[0];
        for (;;) {
            const char *pos = (const char *)memchr(cur, ch, (size_t)(end - cur));
            if (!pos) { parts = v_cons(v_text_n(cur, (size_t)(end - cur)), parts); break; }
            parts = v_cons(v_text_n(cur, (size_t)(pos - cur)), parts);
            cur = pos + 1;
        }
    } else {
        for (;;) {
            const char *pos = strstr(cur, d->data);
            if (!pos) { parts = v_cons(v_text_n(cur, (size_t)(end - cur)), parts); break; }
            parts = v_cons(v_text_n(cur, (size_t)(pos - cur)), parts);
            cur = pos + d->len;
        }
    }
    Val rev = v_nil();
    while (parts.tag == T_PAIR) { rev = v_cons(parts.as.pair->head, rev); parts = parts.as.pair->tail; }
    return rev;
}

static inline Val rt_int_to_text(Val x) {
    if (__builtin_expect(x.tag == T_INT, 1)) {
        char buf[32];
        int n = snprintf(buf, sizeof(buf), "%lld", (long long)x.as.i);
        return v_text_n(buf, (size_t)n);
    }
    if (x.tag == T_BIGINT) {
        char *s = mpz_get_str(NULL, 10, x.as.big->z);
        Val r = v_text_cstr(s);
#ifndef OPUS_USE_GC
        free(s);
#endif
        return r;
    }
    rt_die("int->text expects an integer");
    return v_nil();
}

static inline Val rt_str_to_chars(Val v) {
    TextBox *t = (v.tag == T_TEXT) ? v.as.txt : rt_text_from(v).as.txt;
    return v_chars_n(t->data, t->len);
}
static inline Val rt_chars_to_str(Val v) { return rt_text_from(v); }
static inline Val rt_str_drop(Val s, Val nval) {
    TextBox *t = (s.tag == T_TEXT) ? s.as.txt : rt_text_from(s).as.txt;
    int64_t n = nval.as.i;
    if (n <= 0) return (s.tag == T_TEXT) ? s : v_text_n(t->data, t->len);
    if ((size_t)n >= t->len) return v_text_n("", 0);
    return v_text_n(t->data + n, t->len - (size_t)n);
}
static inline Val rt_stringq(Val x) { return v_bool(x.tag == T_TEXT); }

static Val p_stringq(Env *e, Val a) { (void)e; return v_bool(v_car(a).tag == T_TEXT); }
static Val p_str_to_chars(Env *e, Val a) { (void)e; return rt_str_to_chars(v_car(a)); }
static Val p_chars_to_str(Env *e, Val a) { (void)e; return rt_chars_to_str(v_car(a)); }
static Val p_str_drop(Env *e, Val a) { (void)e; return rt_str_drop(v_car(a), v_car(v_cdr(a))); }
static Val p_text_append(Env *e, Val a) {
    (void)e;
    size_t tot = 0;
    Val cur = a;
    while (cur.tag == T_PAIR) {
        Val t = rt_text_from(cur.as.pair->head);
        tot += t.as.txt->len;
        cur = cur.as.pair->tail;
    }
    TextBox *out = (TextBox *)RT_ALLOC_ATOMIC(sizeof(TextBox) + tot + 1);
    out->len = tot;
    size_t off = 0;
    cur = a;
    while (cur.tag == T_PAIR) {
        Val t = rt_text_from(cur.as.pair->head);
        if (t.as.txt->len) { memcpy(out->data + off, t.as.txt->data, t.as.txt->len); off += t.as.txt->len; }
        cur = cur.as.pair->tail;
    }
    out->data[tot] = '\0';
    Val v; v.tag = T_TEXT; v.as.txt = out; return v;
}
static Val p_text_split(Env *e, Val a) { (void)e; return rt_text_split(v_car(a), v_car(v_cdr(a))); }
static Val p_text_starts_with(Env *e, Val a) { (void)e; return rt_text_starts_with(v_car(a), v_car(v_cdr(a))); }
static Val p_text_len(Env *e, Val a) { (void)e; return rt_text_len(v_car(a)); }

/* Channels & MVars */
static Val p_chan_new(Env *e, Val a) {
    (void)e; (void)a;
    ChanBox *cb = (ChanBox *)RT_ALLOC(sizeof(ChanBox));
    pthread_mutex_init(&cb->mu, NULL);
    pthread_cond_init(&cb->cv, NULL);
    Val v; v.tag = T_CHAN; v.as.chan = cb; return v;
}

static Val p_send(Env *e, Val a) {
    (void)e;
    ChanBox *cb = v_car(a).as.chan;
    Val val = v_car(v_cdr(a));
    ChanNode *node = (ChanNode *)RT_ALLOC(sizeof(ChanNode));
    node->val = val; node->next = NULL;
    pthread_mutex_lock(&cb->mu);
    if (cb->tail) cb->tail->next = node; else cb->head = node;
    cb->tail = node;
    pthread_cond_signal(&cb->cv);
    pthread_mutex_unlock(&cb->mu);
    return v_nil();
}

static Val p_recv(Env *e, Val a) {
    (void)e;
    ChanBox *cb = v_car(a).as.chan;
    pthread_mutex_lock(&cb->mu);
    while (!cb->head) pthread_cond_wait(&cb->cv, &cb->mu);
    ChanNode *node = cb->head;
    cb->head = node->next;
    if (!cb->head) cb->tail = NULL;
    Val r = node->val;
    pthread_mutex_unlock(&cb->mu);
    return r;
}

static Val p_mvar_new(Env *e, Val a) {
    (void)e;
    MVarBox *mv = (MVarBox *)RT_ALLOC(sizeof(MVarBox));
    pthread_mutex_init(&mv->mu, NULL);
    pthread_cond_init(&mv->cv_full, NULL);
    pthread_cond_init(&mv->cv_empty, NULL);
    mv->full = 1; mv->val = v_car(a);
    Val v; v.tag = T_MVAR; v.as.mvar = mv; return v;
}

static Val p_mvar_empty(Env *e, Val a) {
    (void)e; (void)a;
    MVarBox *mv = (MVarBox *)RT_ALLOC(sizeof(MVarBox));
    pthread_mutex_init(&mv->mu, NULL);
    pthread_cond_init(&mv->cv_full, NULL);
    pthread_cond_init(&mv->cv_empty, NULL);
    mv->full = 0;
    Val v; v.tag = T_MVAR; v.as.mvar = mv; return v;
}

static Val p_mvar_take(Env *e, Val a) {
    (void)e;
    MVarBox *mv = v_car(a).as.mvar;
    pthread_mutex_lock(&mv->mu);
    while (!mv->full) pthread_cond_wait(&mv->cv_full, &mv->mu);
    Val r = mv->val; mv->full = 0;
    pthread_cond_signal(&mv->cv_empty);
    pthread_mutex_unlock(&mv->mu);
    return r;
}

static Val p_try_take(Env *e, Val a) {
    (void)e;
    MVarBox *mv = v_car(a).as.mvar;
    pthread_mutex_lock(&mv->mu);
    if (!mv->full) { pthread_mutex_unlock(&mv->mu); return v_bool(0); }
    Val r = mv->val; mv->full = 0;
    pthread_cond_signal(&mv->cv_empty);
    pthread_mutex_unlock(&mv->mu);
    return r;
}

static Val p_put(Env *e, Val a) {
    (void)e;
    MVarBox *mv = v_car(a).as.mvar;
    Val val = v_car(v_cdr(a));
    pthread_mutex_lock(&mv->mu);
    while (mv->full) pthread_cond_wait(&mv->cv_empty, &mv->mu);
    mv->val = val; mv->full = 1;
    pthread_cond_signal(&mv->cv_full);
    pthread_mutex_unlock(&mv->mu);
    return v_nil();
}

static Val p_sleep(Env *e, Val a) {
    (void)e;
    int64_t ms = v_car(a).as.i;
    if (ms > 0) {
        struct timespec ts;
        ts.tv_sec = ms / 1000;
        ts.tv_nsec = (ms % 1000) * 1000000L;
        nanosleep(&ts, NULL);
    }
    return v_nil();
}

static Val p_str_starts_with(Env *e, Val a) {
    (void)e;
    char *pref = v_to_cstr(v_car(a));
    char *s = v_to_cstr(v_car(v_cdr(a)));
    int ok = strncmp(s, pref, strlen(pref)) == 0;
    free(pref); free(s);
    return v_bool(ok);
}

static Val p_str_split(Env *e, Val a) {
    (void)e;
    char *delim = v_to_cstr(v_car(a));
    char *s = v_to_cstr(v_car(v_cdr(a)));
    size_t dlen = strlen(delim);
    Val parts = v_nil();
    if (dlen == 0) {
        parts = v_cons(v_str(s), v_nil());
    } else {
        char *cur = s;
        for (;;) {
            char *pos = strstr(cur, delim);
            if (!pos) { parts = v_cons(v_str(cur), parts); break; }
            size_t len = (size_t)(pos - cur);
            char *seg = (char *)malloc(len + 1);
            memcpy(seg, cur, len); seg[len] = '\0';
            parts = v_cons(v_str(seg), parts);
            free(seg);
            cur = pos + dlen;
        }
    }
    free(delim); free(s);
    Val rev = v_nil();
    while (parts.tag == T_PAIR) { rev = v_cons(parts.as.pair->head, rev); parts = parts.as.pair->tail; }
    return rev;
}

static Val p_num_cpus(Env *e, Val a) {
    (void)e; (void)a;
    long n = sysconf(_SC_NPROCESSORS_ONLN);
    return v_int(n > 0 ? (int64_t)n : 1);
}

typedef struct {
    Val fn;
    ThreadBox *tb;
} SpawnArg;

static void *rt_spawn_trampoline(void *p) {
    rt_set_stack_base(__builtin_frame_address(0));
    SpawnArg *sa = (SpawnArg *)p;
    Val fn = sa->fn;
    ThreadBox *tb = sa->tb;
    Val r = rt_call(fn, v_nil());
    pthread_mutex_lock(&tb->mu);
    tb->result = r;
    tb->done = 1;
    pthread_cond_broadcast(&tb->cv);
    pthread_mutex_unlock(&tb->mu);
    return NULL;
}

static Val p_spawn(Env *e, Val a) {
    (void)e;
    ThreadBox *tb = (ThreadBox *)RT_ALLOC(sizeof(ThreadBox));
    pthread_mutex_init(&tb->mu, NULL);
    pthread_cond_init(&tb->cv, NULL);
    tb->done = 0;
    SpawnArg *sa = (SpawnArg *)RT_ALLOC(sizeof(SpawnArg));
    sa->fn = v_car(a);
    sa->tb = tb;
    pthread_t tid;
    pthread_attr_t attr;
    pthread_attr_init(&attr);
    pthread_attr_setdetachstate(&attr, PTHREAD_CREATE_DETACHED);
    pthread_create(&tid, &attr, rt_spawn_trampoline, sa);
    pthread_attr_destroy(&attr);
    Val v; v.tag = T_THREAD; v.as.thr = tb; return v;
}

typedef struct { Val fn; Val arg; } PMapArg;
static Val p_pmap_worker(Env *e, Val a) {
    (void)a;
    return rt_call(rt_env_get(e, "__f"), v_cons(rt_env_get(e, "__x"), v_nil()));
}
static Val p_pmap(Env *e, Val a) {
    Val fn = v_car(a), lst = v_car(v_cdr(a)), thr_rev = v_nil();
    while (lst.tag == T_PAIR) {
        Env *ce = rt_env_new(e);
        rt_env_define(ce, "__f", fn);
        rt_env_define(ce, "__x", lst.as.pair->head);
        Val t = p_spawn(e, v_cons(v_clos(p_pmap_worker, ce), v_nil()));
        thr_rev = v_cons(t, thr_rev);
        lst = lst.as.pair->tail;
    }
    Val acc = v_nil();
    while (thr_rev.tag == T_PAIR) {
        acc = v_cons(rt_thread_join(thr_rev.as.pair->head.as.thr), acc);
        thr_rev = thr_rev.as.pair->tail;
    }
    return acc;
}

static Val p_tcp_listen(Env *e, Val a) {
    (void)e;
    char *host = v_to_cstr(v_car(a));
    int port = (int)v_car(v_cdr(a)).as.i;
    int fd = socket(AF_INET, SOCK_STREAM, 0);
    if (fd < 0) { free(host); rt_die("tcp-listen!: socket failed"); }
    int opt = 1;
    setsockopt(fd, SOL_SOCKET, SO_REUSEADDR, &opt, sizeof(opt));
    struct sockaddr_in addr;
    memset(&addr, 0, sizeof(addr));
    addr.sin_family = AF_INET;
    addr.sin_port = htons((uint16_t)port);
    if (inet_pton(AF_INET, host, &addr.sin_addr) <= 0) addr.sin_addr.s_addr = INADDR_ANY;
    free(host);
    if (bind(fd, (struct sockaddr *)&addr, sizeof(addr)) < 0) { close(fd); rt_die("tcp-listen!: bind failed"); }
    if (listen(fd, 1024) < 0) { close(fd); rt_die("tcp-listen!: listen failed"); }
    return v_int(fd);
}

static Val p_tcp_accept(Env *e, Val a) {
    (void)e;
    int lfd = (int)v_car(a).as.i;
    int cfd = accept(lfd, NULL, NULL);
    if (cfd < 0) rt_die("tcp-accept!: accept failed");
    return v_int(cfd);
}

static Val p_tcp_recv(Env *e, Val a) {
    (void)e;
    int fd = (int)v_car(a).as.i;
    size_t maxn = (size_t)v_car(v_cdr(a)).as.i;
    char *buf = (char *)malloc(maxn + 1);
    ssize_t n = recv(fd, buf, maxn, 0);
    if (n <= 0) { free(buf); return v_nil(); }
    buf[n] = '\0';
    Val res = v_str(buf);
    free(buf);
    return res;
}

static Val p_tcp_send(Env *e, Val a) {
    (void)e;
    int fd = (int)v_car(a).as.i;
    char *data = v_to_cstr(v_car(v_cdr(a)));
    size_t len = strlen(data), sent = 0;
    while (sent < len) {
        ssize_t n = send(fd, data + sent, len - sent, MSG_NOSIGNAL);
        if (n <= 0) break;
        sent += (size_t)n;
    }
    free(data);
    return v_int((int64_t)sent);
}

static Val p_tcp_close(Env *e, Val a) { (void)e; close((int)v_car(a).as.i); return v_nil(); }

static Val p_fd_nonblock(Env *e, Val a) {
    (void)e;
    int fd = (int)v_car(a).as.i;
    int fl = fcntl(fd, F_GETFL, 0);
    if (fl < 0 || fcntl(fd, F_SETFL, fl | O_NONBLOCK) < 0) rt_die("fd-nonblock!: fcntl failed");
    return v_nil();
}

static Val p_tcp_port(Env *e, Val a) {
    (void)e;
    int fd = (int)v_car(a).as.i;
    struct sockaddr_in addr;
    socklen_t len = sizeof(addr);
    if (getsockname(fd, (struct sockaddr *)&addr, &len) < 0) rt_die("tcp-port!: getsockname failed");
    return v_int((int64_t)ntohs(addr.sin_port));
}

static Val p_epoll_create(Env *e, Val a) {
    (void)e; (void)a;
    int ep = epoll_create1(EPOLL_CLOEXEC);
    if (ep < 0) rt_die("epoll-create!: failed");
    return v_int(ep);
}

static Val p_epoll_add(Env *e, Val a) {
    (void)e;
    int ep = (int)v_car(a).as.i;
    Val r1 = v_cdr(a);
    int fd = (int)v_car(r1).as.i;
    int mask = (int)v_car(v_cdr(r1)).as.i;
    struct epoll_event ev;
    memset(&ev, 0, sizeof(ev));
    ev.data.fd = fd;
    if (mask & 1) ev.events |= EPOLLIN;
    if (mask & 2) ev.events |= EPOLLOUT;
    if (epoll_ctl(ep, EPOLL_CTL_ADD, fd, &ev) < 0) {
        if (errno == EEXIST) {
            if (epoll_ctl(ep, EPOLL_CTL_MOD, fd, &ev) < 0) rt_die("epoll-add!: MOD failed");
        } else {
            rt_die("epoll-add!: ADD failed");
        }
    }
    return v_nil();
}

static Val p_epoll_del(Env *e, Val a) {
    (void)e;
    int ep = (int)v_car(a).as.i;
    int fd = (int)v_car(v_cdr(a)).as.i;
    epoll_ctl(ep, EPOLL_CTL_DEL, fd, NULL);
    return v_nil();
}

static Val p_epoll_wait(Env *e, Val a) {
    (void)e;
    int ep = (int)v_car(a).as.i;
    int timeout = (int)v_car(v_cdr(a)).as.i;
    struct epoll_event evs[64];
    int n;
    do {
        n = epoll_wait(ep, evs, 64, timeout);
    } while (n < 0 && errno == EINTR);
    if (n <= 0) return v_nil();
    Val res = v_nil();
    for (int i = n - 1; i >= 0; i--) {
        int m = 0;
        if (evs[i].events & (EPOLLIN | EPOLLHUP | EPOLLERR)) m |= 1;
        if (evs[i].events & (EPOLLOUT | EPOLLHUP | EPOLLERR)) m |= 2;
        res = v_cons(v_cons(v_int(evs[i].data.fd), v_int(m)), res);
    }
    return res;
}

static Val p_tcp_accept_nb(Env *e, Val a) {
    (void)e;
    int lfd = (int)v_car(a).as.i;
    int cfd = accept(lfd, NULL, NULL);
    if (cfd < 0) {
        if (errno == EAGAIN || errno == EWOULDBLOCK) return v_sym("would-block");
        rt_die("tcp-accept-nb!: accept failed");
    }
    int fl = fcntl(cfd, F_GETFL, 0);
    if (fl >= 0) fcntl(cfd, F_SETFL, fl | O_NONBLOCK);
    return v_int(cfd);
}

static Val p_tcp_connect_nb(Env *e, Val a) {
    (void)e;
    char *host = v_to_cstr(v_car(a));
    int port = (int)v_car(v_cdr(a)).as.i;
    int fd = socket(AF_INET, SOCK_STREAM, 0);
    if (fd < 0) { free(host); rt_die("tcp-connect-nb!: socket failed"); }
    int fl = fcntl(fd, F_GETFL, 0);
    if (fl >= 0) fcntl(fd, F_SETFL, fl | O_NONBLOCK);
    struct sockaddr_in addr;
    memset(&addr, 0, sizeof(addr));
    addr.sin_family = AF_INET;
    addr.sin_port = htons((uint16_t)port);
    if (inet_pton(AF_INET, host, &addr.sin_addr) <= 0) { free(host); close(fd); rt_die("tcp-connect-nb!: bad host"); }
    free(host);
    int rc = connect(fd, (struct sockaddr *)&addr, sizeof(addr));
    if (rc == 0) return v_cons(v_int(fd), v_bool(1));
    if (errno == EINPROGRESS) return v_cons(v_int(fd), v_bool(0));
    close(fd);
    rt_die("tcp-connect-nb!: connect failed");
    return v_nil();
}

static Val p_tcp_recv_nb(Env *e, Val a) {
    (void)e;
    int fd = (int)v_car(a).as.i;
    size_t maxn = (size_t)v_car(v_cdr(a)).as.i;
    static _Thread_local char sbuf[4096];
    char *buf = (maxn <= sizeof(sbuf)) ? sbuf : (char *)malloc(maxn);
    ssize_t n = recv(fd, buf, maxn, 0);
    if (n < 0) {
        if (buf != sbuf) free(buf);
        if (errno == EAGAIN || errno == EWOULDBLOCK) return v_sym("would-block");
        return v_nil();
    }
    if (n == 0) { if (buf != sbuf) free(buf); return v_nil(); }
    Val res = v_text_n(buf, (size_t)n);
    if (buf != sbuf) free(buf);
    return res;
}

static Val p_tcp_send_nb(Env *e, Val a) {
    (void)e;
    int fd = (int)v_car(a).as.i;
    Val sv = v_car(v_cdr(a));
    ssize_t n;
    if (__builtin_expect(sv.tag == T_TEXT, 1)) {
        n = send(fd, sv.as.txt->data, sv.as.txt->len, MSG_NOSIGNAL);
    } else {
        char *data = v_to_cstr(sv);
        n = send(fd, data, strlen(data), MSG_NOSIGNAL);
        free(data);
    }
    if (n < 0) {
        if (errno == EAGAIN || errno == EWOULDBLOCK) return v_sym("would-block");
        return v_int(0);
    }
    return v_int((int64_t)n);
}

static Val p_getenv(Env *e, Val a) {
    (void)e;
    char *k = v_to_cstr(v_car(a));
    const char *v = getenv(k);
    free(k);
    return v ? v_str(v) : v_bool(0);
}

static Val p_read_file(Env *e, Val a) {
    (void)e;
    char *path = v_to_cstr(v_car(a));
    FILE *f = fopen(path, "rb");
    if (!f) { fprintf(stderr, "RuntimeError: cannot open %s\n", path); exit(1); }
    fseek(f, 0, SEEK_END);
    long sz = ftell(f);
    fseek(f, 0, SEEK_SET);
    char *buf = (char *)malloc((size_t)sz + 1);
    size_t got = fread(buf, 1, (size_t)sz, f);
    buf[got] = '\0';
    fclose(f); free(path);
    Val r = v_str(buf); free(buf);
    return r;
}

static Val p_write_file(Env *e, Val a) {
    (void)e;
    char *path = v_to_cstr(v_car(a));
    char *content = v_to_cstr(v_car(v_cdr(a)));
    FILE *f = fopen(path, "wb");
    if (!f) { fprintf(stderr, "RuntimeError: cannot write %s\n", path); exit(1); }
    fwrite(content, 1, strlen(content), f);
    fclose(f); free(path); free(content);
    return v_nil();
}

static Val p_exec(Env *e, Val a) {
    (void)e;
    char *cmd = v_to_cstr(v_car(a));
    int rc = system(cmd);
    free(cmd);
    int code = WIFEXITED(rc) ? WEXITSTATUS(rc) : 1;
    return v_cons(v_int(code), v_cons(v_str(""), v_cons(v_str(""), v_nil())));
}

static Val p_cli_args(Env *e, Val a) {
    (void)e; (void)a;
    Val acc = v_nil();
    for (int i = rt_argc - 1; i >= 1; i--) acc = v_cons(v_str(rt_argv[i]), acc);
    return acc;
}

static Val p_exit(Env *e, Val a) { (void)e; exit((int)v_car(a).as.i); return v_nil(); }

static Val p_read_line(Env *e, Val a) {
    (void)e; (void)a;
    char *line = NULL;
    size_t cap = 0;
    ssize_t n = getline(&line, &cap, stdin);
    if (n < 0) { free(line); return v_bool(0); }
    while (n > 0 && (line[n - 1] == '\n' || line[n - 1] == '\r')) line[--n] = '\0';
    Val r = v_str(line);
    free(line);
    return r;
}

static Val p_remove_file(Env *e, Val a) {
    (void)e;
    char *path = v_to_cstr(v_car(a));
    (void)remove(path);
    free(path);
    return v_nil();
}

static Val p_append_file(Env *e, Val a) {
    (void)e;
    char *path = v_to_cstr(v_car(a));
    char *content = v_to_cstr(v_car(v_cdr(a)));
    FILE *f = fopen(path, "ab");
    if (!f) { fprintf(stderr, "RuntimeError: cannot append %s\n", path); exit(1); }
    fwrite(content, 1, strlen(content), f);
    fclose(f); free(path); free(content);
    return v_nil();
}

static Val p_file_exists(Env *e, Val a) {
    (void)e;
    char *path = v_to_cstr(v_car(a));
    int ok = (access(path, F_OK) == 0);
    free(path);
    return v_bool(ok);
}

static Val p_list_dir(Env *e, Val a) {
    (void)e;
    char *path = v_to_cstr(v_car(a));
    DIR *d = opendir(path);
    if (!d) { fprintf(stderr, "RuntimeError: cannot open dir %s\n", path); exit(1); }
    free(path);
    Val rev = v_nil();
    struct dirent *ent;
    while ((ent = readdir(d)) != NULL) {
        if (strcmp(ent->d_name, ".") == 0 || strcmp(ent->d_name, "..") == 0) continue;
        rev = v_cons(v_str(ent->d_name), rev);
    }
    closedir(d);
    Val res = v_nil();
    while (rev.tag == T_PAIR) { res = v_cons(rev.as.pair->head, res); rev = rev.as.pair->tail; }
    return res;
}

static Val p_tcp_connect(Env *e, Val a) {
    (void)e;
    char *host = v_to_cstr(v_car(a));
    int port = (int)v_car(v_cdr(a)).as.i;
    int fd = socket(AF_INET, SOCK_STREAM, 0);
    if (fd < 0) { free(host); rt_die("tcp-connect!: socket failed"); }
    struct sockaddr_in addr;
    memset(&addr, 0, sizeof(addr));
    addr.sin_family = AF_INET;
    addr.sin_port = htons((uint16_t)port);
    if (inet_pton(AF_INET, host, &addr.sin_addr) <= 0) { free(host); close(fd); rt_die("tcp-connect!: bad host"); }
    free(host);
    if (connect(fd, (struct sockaddr *)&addr, sizeof(addr)) < 0) { close(fd); rt_die("tcp-connect!: connect failed"); }
    return v_int(fd);
}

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
    void *dl = dlopen(path, RTLD_NOW);
    if (!dl) { fprintf(stderr, "RuntimeError: ffi-open! failed for %s: %s\n", path, dlerror()); exit(1); }
    free(path);
    return v_cons(v_sym("__ffi_lib"), v_int((int64_t)(uintptr_t)dl));
}

static Val p_ffi_close(Env *e, Val a) {
    (void)e;
    Val h = v_car(a);
    if (h.tag != T_PAIR || h.as.pair->head.tag != T_SYM || strcmp(h.as.pair->head.as.sym, "__ffi_lib") != 0)
        rt_die("ffi-close! expects an ffi-lib handle");
    dlclose((void *)(uintptr_t)h.as.pair->tail.as.i);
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
    void *dl = (void *)(uintptr_t)h.as.pair->tail.as.i;
    char *sym_name = v_to_cstr(name_v);
    void *fn_ptr = dlsym(dl, sym_name);
    if (!fn_ptr) { fprintf(stderr, "RuntimeError: dlsym failed for %s\n", sym_name); exit(1); }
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
    struct timespec ts;
    clock_gettime(CLOCK_MONOTONIC, &ts);
    return v_int((int64_t)ts.tv_sec * 1000 + ts.tv_nsec / 1000000);
}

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

static Env *rt_pure_env = NULL;

static void rt_def_pure(Env *g, const char *name, OpusFn fn) {
    Val c = v_clos(fn, g);
    rt_env_define(g, name, c);
    rt_env_define(rt_pure_env, name, c);
}

static int rt_pure_lookup(const char *k, Val *out) {
    if (!rt_pure_env) return 0;
    for (Binding *b = rt_pure_env->head; b; b = b->next) {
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
    return v_bool(rt_pure_lookup(s.as.sym, NULL));
}

static Val p_try_apply_pure(Env *e, Val a) {
    (void)e;
    Val s = v_car(a);
    Val args = v_car(v_cdr(a));
    Val fn;
    if (s.tag != T_SYM || !rt_pure_lookup(s.as.sym, &fn) || fn.tag != T_CLOSURE) return v_bool(0);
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

static Env *rt_init(int argc, char **argv) {
#ifdef OPUS_USE_GC
    GC_INIT();
    mp_set_memory_functions(rt_gmp_alloc, rt_gmp_realloc, rt_gmp_free);
#endif
    signal(SIGPIPE, SIG_IGN);
    {
        struct timespec ts;
        clock_gettime(CLOCK_MONOTONIC, &ts);
        rt_sip_k0 ^= ((uint64_t)ts.tv_nsec << 32) ^ (uint64_t)getpid();
        rt_sip_k1 ^= (uint64_t)ts.tv_sec ^ (uint64_t)(uintptr_t)&ts;
    }
    rt_argc = argc;
    rt_argv = argv;
    Env *g = rt_env_new(NULL);
    rt_pure_env = rt_env_new(NULL);
    rt_env_define(g, "true", v_bool(1));
    rt_env_define(g, "false", v_bool(0));
    rt_env_define(g, "else", v_bool(1));
    rt_env_define(g, "wrap", v_clos(p_wrap, g));
    rt_env_define(g, "child", v_clos(p_child, g));
    rt_env_define(g, "call/cc", v_clos(p_callcc, g));
    rt_env_define(g, "pure-prim?", v_clos(p_pure_primq, g));
    rt_env_define(g, "try-apply-pure", v_clos(p_try_apply_pure, g));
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
    rt_env_define(g, "display!", v_clos(p_display, g));
    rt_env_define(g, "displayln!", v_clos(p_displayln, g));
    rt_env_define(g, "newline!", v_clos(p_newline, g));
    rt_env_define(g, "ref!", v_clos(p_ref, g));
    rt_env_define(g, "deref!", v_clos(p_deref, g));
    rt_env_define(g, "ref-set!", v_clos(p_refset, g));
    rt_env_define(g, "atomic-add!", v_clos(p_atomic_add, g));
    rt_env_define(g, "vec!", v_clos(p_vec_new, g));
    rt_env_define(g, "list->vec!", v_clos(p_list2vec, g));
    rt_env_define(g, "vec-get!", v_clos(p_vec_get, g));
    rt_env_define(g, "vec-set!", v_clos(p_vec_set, g));
    rt_env_define(g, "vec-len", v_clos(p_vec_len, g));
    rt_env_define(g, "vec->list!", v_clos(p_vec2list, g));
    rt_env_define(g, "dict!", v_clos(p_dict_new, g));
    rt_env_define(g, "dict-get!", v_clos(p_dict_get, g));
    rt_env_define(g, "dict-has?!", v_clos(p_dict_has, g));
    rt_env_define(g, "dict-set!", v_clos(p_dict_set, g));
    rt_env_define(g, "dict-del!", v_clos(p_dict_del, g));
    rt_env_define(g, "dict-len!", v_clos(p_dict_len, g));
    rt_env_define(g, "dict-keys!", v_clos(p_dict_keys, g));
    rt_env_define(g, "chan!", v_clos(p_chan_new, g));
    rt_env_define(g, "send!", v_clos(p_send, g));
    rt_env_define(g, "recv!", v_clos(p_recv, g));
    rt_env_define(g, "mvar!", v_clos(p_mvar_new, g));
    rt_env_define(g, "mvar-empty!", v_clos(p_mvar_empty, g));
    rt_env_define(g, "take!", v_clos(p_mvar_take, g));
    rt_env_define(g, "try-take!", v_clos(p_try_take, g));
    rt_env_define(g, "put!", v_clos(p_put, g));
    rt_env_define(g, "sleep!", v_clos(p_sleep, g));
    rt_env_define(g, "num-cpus!", v_clos(p_num_cpus, g));
    rt_env_define(g, "spawn!", v_clos(p_spawn, g));
    rt_env_define(g, "tcp-listen!", v_clos(p_tcp_listen, g));
    rt_env_define(g, "tcp-accept!", v_clos(p_tcp_accept, g));
    rt_env_define(g, "tcp-connect!", v_clos(p_tcp_connect, g));
    rt_env_define(g, "tcp-recv!", v_clos(p_tcp_recv, g));
    rt_env_define(g, "tcp-send!", v_clos(p_tcp_send, g));
    rt_env_define(g, "tcp-close!", v_clos(p_tcp_close, g));
    rt_env_define(g, "fd-nonblock!", v_clos(p_fd_nonblock, g));
    rt_env_define(g, "tcp-port!", v_clos(p_tcp_port, g));
    rt_env_define(g, "epoll-create!", v_clos(p_epoll_create, g));
    rt_env_define(g, "epoll-add!", v_clos(p_epoll_add, g));
    rt_env_define(g, "epoll-del!", v_clos(p_epoll_del, g));
    rt_env_define(g, "epoll-wait!", v_clos(p_epoll_wait, g));
    rt_env_define(g, "tcp-accept-nb!", v_clos(p_tcp_accept_nb, g));
    rt_env_define(g, "tcp-connect-nb!", v_clos(p_tcp_connect_nb, g));
    rt_env_define(g, "tcp-recv-nb!", v_clos(p_tcp_recv_nb, g));
    rt_env_define(g, "tcp-send-nb!", v_clos(p_tcp_send_nb, g));
    rt_env_define(g, "getenv!", v_clos(p_getenv, g));
    rt_env_define(g, "read-file!", v_clos(p_read_file, g));
    rt_env_define(g, "write-file!", v_clos(p_write_file, g));
    rt_env_define(g, "append-file!", v_clos(p_append_file, g));
    rt_env_define(g, "file-exists?!", v_clos(p_file_exists, g));
    rt_env_define(g, "list-dir!", v_clos(p_list_dir, g));
    rt_env_define(g, "remove-file!", v_clos(p_remove_file, g));
    rt_env_define(g, "read-line!", v_clos(p_read_line, g));
    rt_env_define(g, "ffi-open!", v_clos(p_ffi_open, g));
    rt_env_define(g, "ffi-sym!", v_clos(p_ffi_sym, g));
    rt_env_define(g, "ffi-close!", v_clos(p_ffi_close, g));
    rt_env_define(g, "exec!", v_clos(p_exec, g));
    rt_env_define(g, "cli-args!", v_clos(p_cli_args, g));
    rt_env_define(g, "exit!", v_clos(p_exit, g));
    rt_env_define(g, "now-ms!", v_clos(p_now_ms, g));
    rt_env_define(g, "raw-def!", v_sym("raw-def!"));
    rt_env_define(g, "$define!", v_sym("$define!"));
    rt_env_define(g, "$begin", v_sym("$begin"));
    rt_env_define(g, "$if", v_sym("$if"));
    rt_env_define(g, "$quote", v_sym("$quote"));
    return g;
}

#endif
