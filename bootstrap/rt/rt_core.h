/* rt_core.h - Core Value model, GC, Env, PTree, call/cc, rt_eval, Eq, SipHash, Render */

#ifndef _WIN32
#define _POSIX_C_SOURCE 200809L
#endif
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <limits.h>
#include <math.h>
#include <signal.h>
#include <setjmp.h>
#include <errno.h>
#ifndef _WIN32
#include <unistd.h>
#include <fcntl.h>
#include <sys/wait.h>
#endif
#include <uv.h>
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
struct Env { Env *parent; Binding *head; uv_mutex_t mu; };
typedef Val (*OpusFn)(Env *env, Val args);
struct Closure { OpusFn fn; Env *env; };
struct RefBox { Val val; };
struct ContBox {
    jmp_buf jb;
    void *stack_lo;
    size_t stack_len;
    void *stack_copy;
    uv_thread_t owner;
};
struct VecBox { size_t len; Val *data; };

typedef struct DictEntry {
    uint64_t hash;
    Val key;
    Val val;
    struct DictEntry *next;
} DictEntry;

struct DictBox {
    uv_mutex_t mu;
    DictEntry **buckets;
    size_t cap;
    size_t len;
};

struct ThreadBox {
    uv_mutex_t mu;
    uv_cond_t cv;
    int done;
    Val result;
};

typedef struct ChanNode {
    Val val;
    struct ChanNode *next;
} ChanNode;

struct ChanBox {
    uv_mutex_t mu;
    uv_cond_t cv;
    ChanNode *head;
    ChanNode *tail;
};

struct MVarBox {
    uv_mutex_t mu;
    uv_cond_t cv_full;
    uv_cond_t cv_empty;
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
#ifdef OPUS_RT_MOD
extern _Thread_local const char *rt_bt_ring[RT_BT_CAP];
extern _Thread_local uint32_t rt_bt_pos;
#else
_Thread_local const char *rt_bt_ring[RT_BT_CAP];
_Thread_local uint32_t rt_bt_pos = 0;
#endif

static inline void rt_bt_record(const char *fn) {
    rt_bt_ring[rt_bt_pos++ & (RT_BT_CAP - 1)] = fn;
}

static int rt_stderr_color(void) {
    const char *no_color = getenv("NO_COLOR");
    if (no_color && no_color[0] != '\0') return 0;
    return uv_guess_handle(2) == UV_TTY;
}

static void rt_print_backtrace(void) {
    uint32_t count = rt_bt_pos < RT_BT_CAP ? rt_bt_pos : RT_BT_CAP;
    if (count == 0) return;
    int col = rt_stderr_color();
    const char *c_dim   = col ? "\033[2m"   : "";
    const char *c_cyan  = col ? "\033[1;36m" : "";
    const char *c_yel   = col ? "\033[33m"  : "";
    const char *c_rst   = col ? "\033[0m"   : "";
    fprintf(stderr, "%s  --> backtrace (most recent call first):%s\n", c_dim, c_rst);
    uint32_t frame = 0;
    uint32_t i = 0;
    while (i < count) {
        uint32_t idx = (rt_bt_pos - 1 - i) & (RT_BT_CAP - 1);
        const char *fn = rt_bt_ring[idx];
        i++;
        if (!fn) continue;
        uint32_t reps = 1;
        while (i < count) {
            uint32_t nidx = (rt_bt_pos - 1 - i) & (RT_BT_CAP - 1);
            if (rt_bt_ring[nidx] && strcmp(rt_bt_ring[nidx], fn) == 0) {
                reps++;
                i++;
            } else {
                break;
            }
        }
        const char *loc = strstr(fn, " (");
        if (loc) {
            fprintf(stderr, "  %s#%u%s  %s%.*s%s%s%s%s",
                    c_dim, frame, c_rst,
                    c_cyan, (int)(loc - fn), fn, c_rst,
                    c_dim, loc, c_rst);
        } else {
            fprintf(stderr, "  %s#%u%s  %s%s%s", c_dim, frame, c_rst, c_cyan, fn, c_rst);
        }
        if (reps > 1) fprintf(stderr, "  %s(x%u)%s", c_yel, reps, c_rst);
        fputc('\n', stderr);
        frame++;
    }
}

#ifdef OPUS_RT_MOD
extern __thread int rt_try_active;
extern __thread jmp_buf rt_try_jb;
extern __thread Val rt_error_hook;
#else
__thread int rt_try_active = 0;
__thread jmp_buf rt_try_jb;
__thread Val rt_error_hook = { .tag = T_NIL };
#endif

static inline Val v_cons(Val h, Val t);
static inline Val v_text_cstr(const char *s);
static Val rt_call(Val fn, Val args);

static void rt_die(const char *msg) {
    if (rt_try_active) longjmp(rt_try_jb, 1);
    if (rt_error_hook.tag != T_NIL && rt_error_hook.tag != T_BOOL) {
        Val hook = rt_error_hook;
        rt_error_hook = v_nil();
        (void)rt_call(hook, v_cons(v_text_cstr(msg ? msg : "runtime error"), v_nil()));
        rt_error_hook = hook;
    }
    int col = rt_stderr_color();
    if (col) {
        fprintf(stderr, "\033[1;31merror[RuntimeError]\033[0m: \033[1m%s\033[0m\n", msg);
    } else {
        fprintf(stderr, "error[RuntimeError]: %s\n", msg);
    }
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

#ifdef OPUS_RT_MOD
extern SymNode *rt_sym_buckets[4096];
extern uv_mutex_t rt_sym_mu;
extern uv_once_t rt_sym_once;
#else
SymNode *rt_sym_buckets[4096];
uv_mutex_t rt_sym_mu;
uv_once_t rt_sym_once = UV_ONCE_INIT;
#endif

static void rt_sym_mu_init(void) {
    uv_mutex_init(&rt_sym_mu);
}

static const char *rt_intern(const char *s) {
    uv_once(&rt_sym_once, rt_sym_mu_init);
    uint32_t h = 2166136261u;
    for (const unsigned char *p = (const unsigned char *)s; *p; p++) {
        h ^= *p;
        h *= 16777619u;
    }
    uint32_t idx = h & 4095u;
    uv_mutex_lock(&rt_sym_mu);
    for (SymNode *n = rt_sym_buckets[idx]; n; n = n->next) {
        if (strcmp(n->text, s) == 0) {
            const char *res = n->text;
            uv_mutex_unlock(&rt_sym_mu);
            return res;
        }
    }
    SymNode *n = (SymNode *)malloc(sizeof(SymNode));
    n->text = strdup(s);
    n->next = rt_sym_buckets[idx];
    rt_sym_buckets[idx] = n;
    const char *res = n->text;
    uv_mutex_unlock(&rt_sym_mu);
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
    uv_mutex_init(&e->mu);
    return e;
}

static Val rt_env_define(Env *e, const char *name, Val val) {
    const char *k = rt_intern(name);
    uv_mutex_lock(&e->mu);
    for (Binding *b = e->head; b; b = b->next) {
        if (b->name == k) {
            b->val = val;
            uv_mutex_unlock(&e->mu);
            return v_nil();
        }
    }
    Binding *b = (Binding *)RT_ALLOC(sizeof(Binding));
    b->name = k;
    b->val = val;
    b->next = e->head;
    e->head = b;
    uv_mutex_unlock(&e->mu);
    return v_nil();
}

static Val rt_env_get(Env *e, const char *name) {
    const char *k = rt_intern(name);
    for (Env *cur = e; cur; cur = cur->parent) {
        uv_mutex_lock(&cur->mu);
        for (Binding *b = cur->head; b; b = b->next) {
            if (b->name == k) {
                Val r = b->val;
                uv_mutex_unlock(&cur->mu);
                return r;
            }
        }
        uv_mutex_unlock(&cur->mu);
    }
    char msg[256];
    snprintf(msg, sizeof(msg), "unbound symbol '%s'", name);
    rt_die(msg);
    return v_nil();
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
    uv_mutex_lock(&tb->mu);
    while (!tb->done) {
        uv_cond_wait(&tb->cv, &tb->mu);
    }
    Val r = tb->result;
    uv_mutex_unlock(&tb->mu);
    return r;
}

/* ============================================================
 * First-class multi-shot continuations (call/cc) via C stack copying
 * Zero overhead for code that does not invoke call/cc!
 * ============================================================ */
#ifdef OPUS_RT_MOD
extern _Thread_local void *rt_stack_base;
extern _Thread_local Val rt_cc_val;
extern _Thread_local ContBox *rt_cc_target;
#else
_Thread_local void *rt_stack_base = NULL;
_Thread_local Val rt_cc_val;
_Thread_local ContBox *rt_cc_target = NULL;
#endif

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
    uv_thread_t cur = uv_thread_self();
    if (!uv_thread_equal(&cb->owner, &cur)) {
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
    cb->owner = uv_thread_self();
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
static Val p_wrap_trampoline(Env *clos_env, Val args);
static Val rt_eval(Env *env, Val expr) {
    for (;;) {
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
                        expr = v_truthy(c) ? v_car(v_cdr(args)) : v_car(v_cdr(v_cdr(args)));
                        continue;
                    }
                    if (strcmp(s, "$begin") == 0) {
                        Val cur = args;
                        if (cur.tag != T_PAIR) return v_nil();
                        while (cur.as.pair->tail.tag == T_PAIR) {
                            (void)rt_eval(env, cur.as.pair->head);
                            cur = cur.as.pair->tail;
                        }
                        expr = cur.as.pair->head;
                        continue;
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
                        expr = v_car(args);
                        continue;
                    }
                    if (strcmp(s, "env") == 0 && args.tag == T_NIL) {
                        return v_env(env);
                    }
                }
                Val fn = rt_eval(env, hd);
                if (fn.tag == T_VAU) {
                    VauBox *vb = fn.as.vau;
                    Env *call_env = rt_env_new(vb->static_env);
                    rt_bind_ptree(call_env, vb->params, args);
                    if (vb->env_param.tag == T_SYM && strcmp(vb->env_param.as.sym, "_") != 0) {
                        rt_env_define(call_env, vb->env_param.as.sym, v_env(env));
                    }
                    env = call_env;
                    expr = vb->body;
                    continue;
                }
                /* Applicative: evaluate args in caller env */
                Val rev = v_nil();
                Val cur = args;
                while (cur.tag == T_PAIR) {
                    rev = v_cons(rt_eval(env, cur.as.pair->head), rev);
                    cur = cur.as.pair->tail;
                }
                Val evaled = v_nil();
                while (rev.tag == T_PAIR) {
                    evaled = v_cons(rev.as.pair->head, evaled);
                    rev = rev.as.pair->tail;
                }
                if (fn.tag == T_ENV) {
                    env = fn.as.env;
                    expr = v_car(evaled);
                    continue;
                }
                if (fn.tag == T_CLOSURE && fn.as.clos->fn == p_wrap_trampoline) {
                    Val op = rt_env_get(fn.as.clos->env, "__wrapped_op");
                    if (op.tag == T_VAU) {
                        VauBox *vb = op.as.vau;
                        Env *call_env = rt_env_new(vb->static_env);
                        rt_bind_ptree(call_env, vb->params, evaled);
                        env = call_env;
                        expr = vb->body;
                        continue;
                    }
                    return rt_call(op, evaled);
                }
                return rt_call(fn, evaled);
            }
        }
        return v_nil();
    }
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
#ifdef OPUS_RT_MOD
extern uint64_t rt_sip_k0;
extern uint64_t rt_sip_k1;
#else
uint64_t rt_sip_k0 = 0x0706050403020100ULL;
uint64_t rt_sip_k1 = 0x0f0e0d0c0b0a0908ULL;
#endif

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
#ifdef OPUS_RT_MOD
extern int rt_argc;
extern char **rt_argv;
#else
int rt_argc = 0;
char **rt_argv = NULL;
#endif

