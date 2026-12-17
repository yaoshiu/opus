#ifndef OPUS_RT_H
#define OPUS_RT_H

#define _POSIX_C_SOURCE 200809L
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include <unistd.h>
#include <signal.h>
#include <pthread.h>
#include <sys/wait.h>
#include <sys/socket.h>
#include <netinet/in.h>
#include <arpa/inet.h>

typedef enum {
    T_NIL = 0,
    T_INT,
    T_BOOL,
    T_CHAR,
    T_SYM,
    T_PAIR,
    T_CLOSURE,
    T_REF
} ValTag;

typedef struct Val Val;
typedef struct Pair Pair;
typedef struct Env Env;
typedef struct Binding Binding;
typedef struct Closure Closure;
typedef struct RefBox RefBox;

struct Val {
    ValTag tag;
    union {
        int64_t i;
        int b;
        int32_t c;
        const char *sym;
        Pair *pair;
        Closure *clos;
        RefBox *ref;
    } as;
};

struct Pair {
    Val head;
    Val tail;
};

struct Binding {
    const char *name;
    Val val;
    Binding *next;
};

struct Env {
    Env *parent;
    Binding *head;
};

typedef Val (*OpusFn)(Env *env, Val args);

struct Closure {
    OpusFn fn;
    Env *env;
};

struct RefBox {
    Val val;
};

static inline Val v_nil(void) { Val v; v.tag = T_NIL; v.as.i = 0; return v; }
static inline Val v_int(int64_t x) { Val v; v.tag = T_INT; v.as.i = x; return v; }
static inline Val v_bool(int b) { Val v; v.tag = T_BOOL; v.as.b = b ? 1 : 0; return v; }
static inline Val v_char(int32_t c) { Val v; v.tag = T_CHAR; v.as.c = c; return v; }

static void rt_die(const char *msg) {
    fprintf(stderr, "RuntimeError: %s\n", msg);
    exit(1);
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
    Pair *p = (Pair *)malloc(sizeof(Pair));
    p->head = h;
    p->tail = t;
    Val v;
    v.tag = T_PAIR;
    v.as.pair = p;
    return v;
}

static inline Val v_clos(OpusFn fn, Env *env) {
    Closure *c = (Closure *)malloc(sizeof(Closure));
    c->fn = fn;
    c->env = env;
    Val v;
    v.tag = T_CLOSURE;
    v.as.clos = c;
    return v;
}

static inline Val v_ref(Val init) {
    RefBox *r = (RefBox *)malloc(sizeof(RefBox));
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
    Env *e = (Env *)malloc(sizeof(Env));
    e->parent = parent;
    e->head = NULL;
    return e;
}

static Val rt_env_define(Env *e, const char *name, Val val) {
    const char *k = rt_intern(name);
    for (Binding *b = e->head; b; b = b->next) {
        if (b->name == k) { b->val = val; return v_nil(); }
    }
    Binding *b = (Binding *)malloc(sizeof(Binding));
    b->name = k;
    b->val = val;
    b->next = e->head;
    e->head = b;
    return v_nil();
}

static Val rt_env_set(Env *e, const char *name, Val val) {
    const char *k = rt_intern(name);
    for (Env *cur = e; cur; cur = cur->parent) {
        for (Binding *b = cur->head; b; b = b->next) {
            if (b->name == k) { b->val = val; return val; }
        }
    }
    fprintf(stderr, "RuntimeError: '%s' not found in $set!\n", name);
    exit(1);
}

static Val rt_env_get(Env *e, const char *name) {
    const char *k = rt_intern(name);
    for (Env *cur = e; cur; cur = cur->parent) {
        for (Binding *b = cur->head; b; b = b->next) {
            if (b->name == k) return b->val;
        }
    }
    fprintf(stderr, "RuntimeError: '%s' not found\n", name);
    exit(1);
}

static inline Val rt_call(Val fn, Val args) {
    if (fn.tag != T_CLOSURE) rt_die("attempt to call non-function");
    return fn.as.clos->fn(fn.as.clos->env, args);
}

/* Equality */
static int v_eq(Val a, Val b) {
    if (a.tag != b.tag) return 0;
    switch (a.tag) {
        case T_NIL: return 1;
        case T_INT: return a.as.i == b.as.i;
        case T_BOOL: return a.as.b == b.as.b;
        case T_CHAR: return a.as.c == b.as.c;
        case T_SYM: return a.as.sym == b.as.sym;
        case T_REF: return a.as.ref == b.as.ref;
        case T_PAIR: return v_eq(a.as.pair->head, b.as.pair->head) && v_eq(a.as.pair->tail, b.as.pair->tail);
        default: return 0;
    }
}

/* Strings <-> char lists */
static Val v_str(const char *s) {
    size_t n = strlen(s);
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
        case T_BOOL: sb_puts(sb, v.as.b ? "true" : "false"); break;
        case T_CHAR: sb_putc(sb, (char)v.as.c); break;
        case T_SYM: sb_puts(sb, v.as.sym); break;
        case T_CLOSURE: sb_puts(sb, "#<operative>"); break;
        case T_REF: sb_puts(sb, "#<ref>"); break;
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

/* Built-in primitives */
static Val p_add(Env *e, Val a) { (void)e; return v_int(v_car(a).as.i + v_car(v_cdr(a)).as.i); }
static Val p_sub(Env *e, Val a) { (void)e; return v_int(v_car(a).as.i - v_car(v_cdr(a)).as.i); }
static Val p_mul(Env *e, Val a) { (void)e; return v_int(v_car(a).as.i * v_car(v_cdr(a)).as.i); }
static Val p_div(Env *e, Val a) {
    (void)e;
    int64_t x = v_car(a).as.i, y = v_car(v_cdr(a)).as.i;
    if (y == 0) rt_die("divide by zero");
    return v_int(x / y);
}
static Val p_mod(Env *e, Val a) {
    (void)e;
    int64_t x = v_car(a).as.i, y = v_car(v_cdr(a)).as.i;
    return v_int(x % y);
}
static Val p_neg(Env *e, Val a) { (void)e; return v_int(-v_car(a).as.i); }
static Val p_eq(Env *e, Val a) { (void)e; return v_bool(v_eq(v_car(a), v_car(v_cdr(a)))); }
static Val p_neq(Env *e, Val a) { (void)e; return v_bool(!v_eq(v_car(a), v_car(v_cdr(a)))); }
static Val p_lt(Env *e, Val a) { (void)e; return v_bool(v_car(a).as.i < v_car(v_cdr(a)).as.i); }
static Val p_le(Env *e, Val a) { (void)e; return v_bool(v_car(a).as.i <= v_car(v_cdr(a)).as.i); }
static Val p_gt(Env *e, Val a) { (void)e; return v_bool(v_car(a).as.i > v_car(v_cdr(a)).as.i); }
static Val p_ge(Env *e, Val a) { (void)e; return v_bool(v_car(a).as.i >= v_car(v_cdr(a)).as.i); }
static Val p_not(Env *e, Val a) { (void)e; return v_bool(!v_truthy(v_car(a))); }

static Val p_cons(Env *e, Val a) { (void)e; return v_cons(v_car(a), v_car(v_cdr(a))); }
static Val p_car(Env *e, Val a) { (void)e; return v_car(v_car(a)); }
static Val p_cdr(Env *e, Val a) { (void)e; return v_cdr(v_car(a)); }
static Val p_cadr(Env *e, Val a) { (void)e; return v_car(v_cdr(v_car(a))); }
static Val p_caddr(Env *e, Val a) { (void)e; return v_car(v_cdr(v_cdr(v_car(a)))); }
static Val p_null(Env *e, Val a) { (void)e; return v_bool(v_car(a).tag == T_NIL); }
static Val p_list(Env *e, Val a) { (void)e; return a; }

static Val p_pairq(Env *e, Val a) { (void)e; return v_bool(v_car(a).tag == T_PAIR); }
static Val p_symq(Env *e, Val a) { (void)e; return v_bool(v_car(a).tag == T_SYM); }
static Val p_intq(Env *e, Val a) { (void)e; return v_bool(v_car(a).tag == T_INT); }
static Val p_charq(Env *e, Val a) { (void)e; return v_bool(v_car(a).tag == T_CHAR); }
static Val p_boolq(Env *e, Val a) { (void)e; return v_bool(v_car(a).tag == T_BOOL); }
static Val p_sym2str(Env *e, Val a) { (void)e; return v_str(v_car(a).as.sym); }
static Val p_str2sym(Env *e, Val a) { (void)e; char *s = v_to_cstr(v_car(a)); Val r = v_sym(s); free(s); return r; }
static Val p_char2int(Env *e, Val a) { (void)e; return v_int(v_car(a).as.c); }
static Val p_int2char(Env *e, Val a) { (void)e; return v_char((int32_t)v_car(a).as.i); }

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
    char *end = NULL;
    long long val = strtoll(s, &end, 10);
    int ok = (s[0] != '\0' && end && *end == '\0');
    free(s);
    return ok ? v_int((int64_t)val) : v_bool(0);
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

static Val p_str_starts_with(Env *e, Val a) {
    (void)e;
    char *pref = v_to_cstr(v_car(a));
    char *s = v_to_cstr(v_car(v_cdr(a)));
    int ok = strncmp(s, pref, strlen(pref)) == 0;
    free(pref);
    free(s);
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
            if (!pos) {
                parts = v_cons(v_str(cur), parts);
                break;
            }
            size_t len = (size_t)(pos - cur);
            char *seg = (char *)malloc(len + 1);
            memcpy(seg, cur, len);
            seg[len] = '\0';
            parts = v_cons(v_str(seg), parts);
            free(seg);
            cur = pos + dlen;
        }
    }
    free(delim);
    free(s);
    /* reverse parts */
    Val rev = v_nil();
    while (parts.tag == T_PAIR) {
        rev = v_cons(parts.as.pair->head, rev);
        parts = parts.as.pair->tail;
    }
    return rev;
}

static Val p_num_cpus(Env *e, Val a) {
    (void)e; (void)a;
    long n = sysconf(_SC_NPROCESSORS_ONLN);
    return v_int(n > 0 ? (int64_t)n : 1);
}

typedef struct {
    Val fn;
} SpawnArg;

static void *rt_spawn_trampoline(void *p) {
    SpawnArg *sa = (SpawnArg *)p;
    Val fn = sa->fn;
    free(sa);
    rt_call(fn, v_nil());
    return NULL;
}

static Val p_spawn(Env *e, Val a) {
    (void)e;
    SpawnArg *sa = (SpawnArg *)malloc(sizeof(SpawnArg));
    sa->fn = v_car(a);
    pthread_t tid;
    pthread_attr_t attr;
    pthread_attr_init(&attr);
    pthread_attr_setdetachstate(&attr, PTHREAD_CREATE_DETACHED);
    pthread_create(&tid, &attr, rt_spawn_trampoline, sa);
    pthread_attr_destroy(&attr);
    return v_nil();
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
    if (inet_pton(AF_INET, host, &addr.sin_addr) <= 0) {
        addr.sin_addr.s_addr = INADDR_ANY;
    }
    free(host);
    if (bind(fd, (struct sockaddr *)&addr, sizeof(addr)) < 0) {
        close(fd);
        rt_die("tcp-listen!: bind failed");
    }
    if (listen(fd, 1024) < 0) {
        close(fd);
        rt_die("tcp-listen!: listen failed");
    }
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
    if (n <= 0) {
        free(buf);
        return v_nil();
    }
    buf[n] = '\0';
    Val res = v_str(buf);
    free(buf);
    return res;
}

static Val p_tcp_send(Env *e, Val a) {
    (void)e;
    int fd = (int)v_car(a).as.i;
    char *data = v_to_cstr(v_car(v_cdr(a)));
    size_t len = strlen(data);
    size_t sent = 0;
    while (sent < len) {
        ssize_t n = send(fd, data + sent, len - sent, MSG_NOSIGNAL);
        if (n <= 0) break;
        sent += (size_t)n;
    }
    free(data);
    return v_int((int64_t)sent);
}

static Val p_tcp_close(Env *e, Val a) {
    (void)e;
    close((int)v_car(a).as.i);
    return v_nil();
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
    fclose(f);
    free(path);
    Val r = v_str(buf);
    free(buf);
    return r;
}

static Val p_write_file(Env *e, Val a) {
    (void)e;
    char *path = v_to_cstr(v_car(a));
    char *content = v_to_cstr(v_car(v_cdr(a)));
    FILE *f = fopen(path, "wb");
    if (!f) { fprintf(stderr, "RuntimeError: cannot write %s\n", path); exit(1); }
    fwrite(content, 1, strlen(content), f);
    fclose(f);
    free(path);
    free(content);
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
    for (int i = rt_argc - 1; i >= 1; i--) {
        acc = v_cons(v_str(rt_argv[i]), acc);
    }
    return acc;
}

static Val p_exit(Env *e, Val a) { (void)e; exit((int)v_car(a).as.i); return v_nil(); }

static Val p_now_ms(Env *e, Val a) {
    (void)e; (void)a;
    struct timespec ts;
    clock_gettime(CLOCK_MONOTONIC, &ts);
    return v_int((int64_t)ts.tv_sec * 1000 + ts.tv_nsec / 1000000);
}

static Env *rt_init(int argc, char **argv) {
    signal(SIGPIPE, SIG_IGN);
    rt_argc = argc;
    rt_argv = argv;
    Env *g = rt_env_new(NULL);
    rt_env_define(g, "true", v_bool(1));
    rt_env_define(g, "false", v_bool(0));
    rt_env_define(g, "+", v_clos(p_add, g));
    rt_env_define(g, "-", v_clos(p_sub, g));
    rt_env_define(g, "*", v_clos(p_mul, g));
    rt_env_define(g, "/", v_clos(p_div, g));
    rt_env_define(g, "mod", v_clos(p_mod, g));
    rt_env_define(g, "neg", v_clos(p_neg, g));
    rt_env_define(g, "=", v_clos(p_eq, g));
    rt_env_define(g, "!=", v_clos(p_neq, g));
    rt_env_define(g, "<", v_clos(p_lt, g));
    rt_env_define(g, "<=", v_clos(p_le, g));
    rt_env_define(g, ">", v_clos(p_gt, g));
    rt_env_define(g, ">=", v_clos(p_ge, g));
    rt_env_define(g, "not", v_clos(p_not, g));
    rt_env_define(g, "cons", v_clos(p_cons, g));
    rt_env_define(g, "car", v_clos(p_car, g));
    rt_env_define(g, "cdr", v_clos(p_cdr, g));
    rt_env_define(g, "cadr", v_clos(p_cadr, g));
    rt_env_define(g, "caddr", v_clos(p_caddr, g));
    rt_env_define(g, "null?", v_clos(p_null, g));
    rt_env_define(g, "list", v_clos(p_list, g));
    rt_env_define(g, "@", v_clos(p_list, g));
    rt_env_define(g, "pair?", v_clos(p_pairq, g));
    rt_env_define(g, "sym?", v_clos(p_symq, g));
    rt_env_define(g, "int?", v_clos(p_intq, g));
    rt_env_define(g, "char?", v_clos(p_charq, g));
    rt_env_define(g, "bool?", v_clos(p_boolq, g));
    rt_env_define(g, "sym->string", v_clos(p_sym2str, g));
    rt_env_define(g, "string->sym", v_clos(p_str2sym, g));
    rt_env_define(g, "char->int", v_clos(p_char2int, g));
    rt_env_define(g, "int->char", v_clos(p_int2char, g));
    rt_env_define(g, "reverse", v_clos(p_reverse, g));
    rt_env_define(g, "length", v_clos(p_length, g));
    rt_env_define(g, "append", v_clos(p_append, g));
    rt_env_define(g, "map", v_clos(p_map, g));
    rt_env_define(g, "for-each!", v_clos(p_foreach, g));
    rt_env_define(g, "show", v_clos(p_show, g));
    rt_env_define(g, "string-append", v_clos(p_str_append, g));
    rt_env_define(g, "string-split", v_clos(p_str_split, g));
    rt_env_define(g, "string-starts-with?", v_clos(p_str_starts_with, g));
    rt_env_define(g, "string-length", v_clos(p_str_len, g));
    rt_env_define(g, "string->int", v_clos(p_str2int, g));
    rt_env_define(g, "display!", v_clos(p_display, g));
    rt_env_define(g, "displayln!", v_clos(p_displayln, g));
    rt_env_define(g, "newline!", v_clos(p_newline, g));
    rt_env_define(g, "ref!", v_clos(p_ref, g));
    rt_env_define(g, "deref!", v_clos(p_deref, g));
    rt_env_define(g, "ref-set!", v_clos(p_refset, g));
    rt_env_define(g, "atomic-add!", v_clos(p_atomic_add, g));
    rt_env_define(g, "num-cpus!", v_clos(p_num_cpus, g));
    rt_env_define(g, "spawn!", v_clos(p_spawn, g));
    rt_env_define(g, "tcp-listen!", v_clos(p_tcp_listen, g));
    rt_env_define(g, "tcp-accept!", v_clos(p_tcp_accept, g));
    rt_env_define(g, "tcp-recv!", v_clos(p_tcp_recv, g));
    rt_env_define(g, "tcp-send!", v_clos(p_tcp_send, g));
    rt_env_define(g, "tcp-close!", v_clos(p_tcp_close, g));
    rt_env_define(g, "read-file!", v_clos(p_read_file, g));
    rt_env_define(g, "write-file!", v_clos(p_write_file, g));
    rt_env_define(g, "exec!", v_clos(p_exec, g));
    rt_env_define(g, "cli-args!", v_clos(p_cli_args, g));
    rt_env_define(g, "exit!", v_clos(p_exit, g));
    rt_env_define(g, "now-ms!", v_clos(p_now_ms, g));
    return g;
}

#endif
