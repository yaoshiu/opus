/* rt_net.h - Cross-platform TCP sockets & completion-based libuv async I/O */

#ifndef MSG_NOSIGNAL
#define MSG_NOSIGNAL 0
#endif

static inline void rt_close_sock(uv_os_sock_t fd) {
#ifdef _WIN32
    closesocket(fd);
#else
    close((int)fd);
#endif
}

/* ============================================================
 * Blocking TCP primitives (for simple synchronous scripts)
 * ============================================================ */
static Val p_tcp_listen(Env *e, Val a) {
    (void)e;
    char *host = v_to_cstr(v_car(a));
    int port = (int)v_car(v_cdr(a)).as.i;
    uv_os_sock_t fd = socket(AF_INET, SOCK_STREAM, 0);
    if (fd == (uv_os_sock_t)-1) { free(host); rt_die("tcp-listen!: socket failed"); }
    int opt = 1;
    setsockopt(fd, SOL_SOCKET, SO_REUSEADDR, (const char *)&opt, sizeof(opt));
    struct sockaddr_in addr;
    if (uv_ip4_addr(host, port, &addr) != 0) {
        memset(&addr, 0, sizeof(addr));
        addr.sin_family = AF_INET;
        addr.sin_port = htons((uint16_t)port);
        addr.sin_addr.s_addr = INADDR_ANY;
    }
    free(host);
    if (bind(fd, (struct sockaddr *)&addr, sizeof(addr)) < 0) { rt_close_sock(fd); rt_die("tcp-listen!: bind failed"); }
    if (listen(fd, 1024) < 0) { rt_close_sock(fd); rt_die("tcp-listen!: listen failed"); }
    return v_int((int64_t)fd);
}

static Val p_tcp_accept(Env *e, Val a) {
    (void)e;
    uv_os_sock_t lfd = (uv_os_sock_t)v_car(a).as.i;
    uv_os_sock_t cfd = accept(lfd, NULL, NULL);
    if (cfd == (uv_os_sock_t)-1) rt_die("tcp-accept!: accept failed");
    return v_int((int64_t)cfd);
}

static Val p_tcp_recv(Env *e, Val a) {
    (void)e;
    uv_os_sock_t fd = (uv_os_sock_t)v_car(a).as.i;
    size_t maxn = (size_t)v_car(v_cdr(a)).as.i;
    char *buf = (char *)malloc(maxn + 1);
    ssize_t n = recv(fd, buf, (int)maxn, 0);
    if (n <= 0) { free(buf); return v_nil(); }
    buf[n] = '\0';
    Val res = v_str(buf);
    free(buf);
    return res;
}

static Val p_tcp_send(Env *e, Val a) {
    (void)e;
    uv_os_sock_t fd = (uv_os_sock_t)v_car(a).as.i;
    char *data = v_to_cstr(v_car(v_cdr(a)));
    size_t len = strlen(data), sent = 0;
    while (sent < len) {
        ssize_t n = send(fd, data + sent, (int)(len - sent), MSG_NOSIGNAL);
        if (n <= 0) break;
        sent += (size_t)n;
    }
    free(data);
    return v_int((int64_t)sent);
}

static Val p_tcp_close(Env *e, Val a) { (void)e; rt_close_sock((uv_os_sock_t)v_car(a).as.i); return v_nil(); }

static Val p_tcp_connect(Env *e, Val a) {
    (void)e;
    char *host = v_to_cstr(v_car(a));
    int port = (int)v_car(v_cdr(a)).as.i;
    uv_os_sock_t fd = socket(AF_INET, SOCK_STREAM, 0);
    if (fd == (uv_os_sock_t)-1) { free(host); rt_die("tcp-connect!: socket failed"); }
    struct sockaddr_in addr;
    if (uv_ip4_addr(host, port, &addr) != 0) { free(host); rt_close_sock(fd); rt_die("tcp-connect!: bad host"); }
    free(host);
    if (connect(fd, (struct sockaddr *)&addr, sizeof(addr)) < 0) { rt_close_sock(fd); rt_die("tcp-connect!: connect failed"); }
    return v_int((int64_t)fd);
}

/* ============================================================
 * Platform-neutral completion-based async I/O (libuv native)
 * Linux epoll / macOS kqueue / Windows IOCP — zero polling hacks!
 * ============================================================ */
enum { RT_IO_EV_TCP = 0, RT_IO_EV_DATA = 1, RT_IO_EV_EOF = 2, RT_IO_EV_INT = 3, RT_IO_EV_ERR = 4 };

typedef struct RtIoEvent {
    int64_t req_id;
    int kind;
    void *ptr;
    size_t len;
    int64_t ival;
    struct RtIoEvent *next;
} RtIoEvent;

typedef struct RtIoLoop {
    uv_loop_t loop;
    uv_timer_t timer;
    int64_t next_id;
    RtIoEvent *ev_head;
    RtIoEvent *ev_tail;
} RtIoLoop;

typedef struct RtAcceptNode {
    struct RtIoTcp *client;
    struct RtAcceptNode *next;
} RtAcceptNode;

typedef struct RtAcceptWaiter {
    int64_t req_id;
    struct RtAcceptWaiter *next;
} RtAcceptWaiter;

typedef struct RtIoTcp {
    uv_tcp_t handle;
    RtIoLoop *loop;
    int64_t read_req_id;
    size_t read_max;
    RtAcceptNode *acc_head;
    RtAcceptNode *acc_tail;
    RtAcceptWaiter *wait_head;
    RtAcceptWaiter *wait_tail;
} RtIoTcp;

typedef struct {
    uv_connect_t req;
    RtIoLoop *loop;
    RtIoTcp *tcp;
    int64_t req_id;
} RtIoConnectReq;

typedef struct {
    uv_write_t req;
    RtIoLoop *loop;
    int64_t req_id;
    char *buf;
    size_t len;
} RtIoWriteReq;

static inline Val v_io_tcp(RtIoTcp *t) {
    return v_cons(v_sym("__io_tcp"), v_int((int64_t)(uintptr_t)t));
}

static inline RtIoTcp *as_io_tcp(Val v) {
    if (v.tag != T_PAIR || v.as.pair->head.tag != T_SYM || strcmp(v.as.pair->head.as.sym, "__io_tcp") != 0)
        rt_die("expected io-tcp handle");
    return (RtIoTcp *)(uintptr_t)v.as.pair->tail.as.i;
}

static void rt_io_push_ev(RtIoLoop *lp, int64_t req_id, int kind, void *ptr, size_t len, int64_t ival) {
    RtIoEvent *ev = (RtIoEvent *)malloc(sizeof(RtIoEvent));
    ev->req_id = req_id;
    ev->kind = kind;
    ev->ptr = ptr;
    ev->len = len;
    ev->ival = ival;
    ev->next = NULL;
    if (lp->ev_tail) lp->ev_tail->next = ev; else lp->ev_head = ev;
    lp->ev_tail = ev;
    uv_stop(&lp->loop);
}

static void rt_io_timer_cb(uv_timer_t *t) {
    uv_stop(t->loop);
}

static void rt_io_tcp_close_cb(uv_handle_t *h) {
    RtIoTcp *tcp = (RtIoTcp *)h->data;
    while (tcp->acc_head) {
        RtAcceptNode *n = tcp->acc_head;
        tcp->acc_head = n->next;
        free(n);
    }
    while (tcp->wait_head) {
        RtAcceptWaiter *w = tcp->wait_head;
        tcp->wait_head = w->next;
        free(w);
    }
    free(tcp);
}

static void rt_io_on_conn(uv_stream_t *server, int status) {
    if (status < 0) return;
    RtIoTcp *srv = (RtIoTcp *)server->data;
    RtIoTcp *cli = (RtIoTcp *)calloc(1, sizeof(RtIoTcp));
    cli->loop = srv->loop;
    uv_tcp_init(&srv->loop->loop, &cli->handle);
    cli->handle.data = cli;
    if (uv_accept(server, (uv_stream_t *)&cli->handle) != 0) {
        uv_close((uv_handle_t *)&cli->handle, rt_io_tcp_close_cb);
        return;
    }
    if (srv->wait_head) {
        RtAcceptWaiter *w = srv->wait_head;
        srv->wait_head = w->next;
        if (!srv->wait_head) srv->wait_tail = NULL;
        int64_t rid = w->req_id;
        free(w);
        rt_io_push_ev(srv->loop, rid, RT_IO_EV_TCP, cli, 0, 0);
    } else {
        RtAcceptNode *n = (RtAcceptNode *)malloc(sizeof(RtAcceptNode));
        n->client = cli;
        n->next = NULL;
        if (srv->acc_tail) srv->acc_tail->next = n; else srv->acc_head = n;
        srv->acc_tail = n;
    }
}

static void rt_io_on_connect(uv_connect_t *req, int status) {
    RtIoConnectReq *cr = (RtIoConnectReq *)req->data;
    if (status == 0) {
        rt_io_push_ev(cr->loop, cr->req_id, RT_IO_EV_TCP, cr->tcp, 0, 0);
    } else {
        uv_close((uv_handle_t *)&cr->tcp->handle, rt_io_tcp_close_cb);
        rt_io_push_ev(cr->loop, cr->req_id, RT_IO_EV_ERR, NULL, 0, status);
    }
    free(cr);
}

static void rt_io_alloc_cb(uv_handle_t *h, size_t suggested, uv_buf_t *buf) {
    RtIoTcp *tcp = (RtIoTcp *)h->data;
    size_t sz = (tcp->read_max > 0 && tcp->read_max < suggested) ? tcp->read_max : suggested;
    if (sz == 0) sz = 4096;
    buf->base = (char *)malloc(sz);
    buf->len = (unsigned int)sz;
}

static void rt_io_on_read(uv_stream_t *s, ssize_t nread, const uv_buf_t *buf) {
    RtIoTcp *tcp = (RtIoTcp *)s->data;
    uv_read_stop(s);
    int64_t rid = tcp->read_req_id;
    tcp->read_req_id = 0;
    if (nread > 0) {
        rt_io_push_ev(tcp->loop, rid, RT_IO_EV_DATA, buf->base, (size_t)nread, 0);
    } else {
        if (buf->base) free(buf->base);
        rt_io_push_ev(tcp->loop, rid, RT_IO_EV_EOF, NULL, 0, 0);
    }
}

static void rt_io_on_write(uv_write_t *req, int status) {
    RtIoWriteReq *wr = (RtIoWriteReq *)req->data;
    int64_t n = (status == 0) ? (int64_t)wr->len : 0;
    rt_io_push_ev(wr->loop, wr->req_id, RT_IO_EV_INT, NULL, 0, n);
    free(wr->buf);
    free(wr);
}

static Val p_tcp_port(Env *e, Val a) {
    (void)e;
    Val v = v_car(a);
    struct sockaddr_in addr;
    if (v.tag == T_PAIR && v.as.pair->head.tag == T_SYM && strcmp(v.as.pair->head.as.sym, "__io_tcp") == 0) {
        RtIoTcp *tcp = (RtIoTcp *)(uintptr_t)v.as.pair->tail.as.i;
        int len = (int)sizeof(addr);
        if (uv_tcp_getsockname(&tcp->handle, (struct sockaddr *)&addr, &len) != 0)
            rt_die("tcp-port!: uv_tcp_getsockname failed");
        return v_int((int64_t)ntohs(addr.sin_port));
    }
    uv_os_sock_t fd = (uv_os_sock_t)v.as.i;
    socklen_t len = sizeof(addr);
    if (getsockname(fd, (struct sockaddr *)&addr, &len) < 0) rt_die("tcp-port!: getsockname failed");
    return v_int((int64_t)ntohs(addr.sin_port));
}

static Val p_io_loop_new(Env *e, Val a) {
    (void)e; (void)a;
    RtIoLoop *lp = (RtIoLoop *)calloc(1, sizeof(RtIoLoop));
    if (uv_loop_init(&lp->loop) != 0) { free(lp); rt_die("io-loop-new!: uv_loop_init failed"); }
    uv_timer_init(&lp->loop, &lp->timer);
    lp->next_id = 1;
    return v_int((int64_t)(uintptr_t)lp);
}

static Val p_io_loop_close(Env *e, Val a) {
    (void)e;
    RtIoLoop *lp = (RtIoLoop *)(uintptr_t)v_car(a).as.i;
    uv_close((uv_handle_t *)&lp->timer, NULL);
    uv_run(&lp->loop, UV_RUN_DEFAULT);
    uv_loop_close(&lp->loop);
    while (lp->ev_head) {
        RtIoEvent *ev = lp->ev_head;
        lp->ev_head = ev->next;
        if (ev->kind == RT_IO_EV_DATA && ev->ptr) free(ev->ptr);
        free(ev);
    }
    free(lp);
    return v_nil();
}

static Val p_io_loop_step(Env *e, Val a) {
    (void)e;
    RtIoLoop *lp = (RtIoLoop *)(uintptr_t)v_car(a).as.i;
    int timeout = (int)v_car(v_cdr(a)).as.i;
    if (!lp->ev_head) {
        if (timeout > 0) {
            uv_timer_start(&lp->timer, rt_io_timer_cb, (uint64_t)timeout, 0);
            uv_run(&lp->loop, UV_RUN_ONCE);
            uv_timer_stop(&lp->timer);
        } else if (timeout == 0) {
            uv_run(&lp->loop, UV_RUN_NOWAIT);
        } else {
            uv_run(&lp->loop, UV_RUN_ONCE);
        }
    }
    Val rev = v_nil();
    while (lp->ev_head) {
        RtIoEvent *ev = lp->ev_head;
        lp->ev_head = ev->next;
        if (!lp->ev_head) lp->ev_tail = NULL;
        Val payload = v_nil();
        switch (ev->kind) {
            case RT_IO_EV_TCP:  payload = v_io_tcp((RtIoTcp *)ev->ptr); break;
            case RT_IO_EV_DATA: payload = v_text_n((const char *)ev->ptr, ev->len); free(ev->ptr); break;
            case RT_IO_EV_EOF:  payload = v_nil(); break;
            case RT_IO_EV_INT:  payload = v_int(ev->ival); break;
            default:            payload = v_bool(0); break;
        }
        rev = v_cons(v_cons(v_int(ev->req_id), payload), rev);
        free(ev);
    }
    Val res = v_nil();
    while (rev.tag == T_PAIR) {
        res = v_cons(rev.as.pair->head, res);
        rev = rev.as.pair->tail;
    }
    return res;
}

static Val p_io_tcp_listen(Env *e, Val a) {
    (void)e;
    RtIoLoop *lp = (RtIoLoop *)(uintptr_t)v_car(a).as.i;
    Val r1 = v_cdr(a);
    char *host = v_to_cstr(v_car(r1));
    int port = (int)v_car(v_cdr(r1)).as.i;
    RtIoTcp *srv = (RtIoTcp *)calloc(1, sizeof(RtIoTcp));
    srv->loop = lp;
    uv_tcp_init(&lp->loop, &srv->handle);
    srv->handle.data = srv;
    struct sockaddr_in addr;
    if (uv_ip4_addr(host, port, &addr) != 0) {
        free(host);
        uv_close((uv_handle_t *)&srv->handle, rt_io_tcp_close_cb);
        rt_die("io-tcp-listen!: bad host");
    }
    free(host);
    if (uv_tcp_bind(&srv->handle, (const struct sockaddr *)&addr, 0) != 0) {
        uv_close((uv_handle_t *)&srv->handle, rt_io_tcp_close_cb);
        rt_die("io-tcp-listen!: bind failed");
    }
    if (uv_listen((uv_stream_t *)&srv->handle, 1024, rt_io_on_conn) != 0) {
        uv_close((uv_handle_t *)&srv->handle, rt_io_tcp_close_cb);
        rt_die("io-tcp-listen!: listen failed");
    }
    return v_io_tcp(srv);
}

static Val p_io_tcp_accept(Env *e, Val a) {
    (void)e;
    RtIoLoop *lp = (RtIoLoop *)(uintptr_t)v_car(a).as.i;
    RtIoTcp *srv = as_io_tcp(v_car(v_cdr(a)));
    if (srv->acc_head) {
        RtAcceptNode *n = srv->acc_head;
        srv->acc_head = n->next;
        if (!srv->acc_head) srv->acc_tail = NULL;
        RtIoTcp *cli = n->client;
        free(n);
        return v_cons(v_sym("ok"), v_io_tcp(cli));
    }
    int64_t rid = lp->next_id++;
    RtAcceptWaiter *w = (RtAcceptWaiter *)malloc(sizeof(RtAcceptWaiter));
    w->req_id = rid;
    w->next = NULL;
    if (srv->wait_tail) srv->wait_tail->next = w; else srv->wait_head = w;
    srv->wait_tail = w;
    return v_int(rid);
}

static Val p_io_tcp_connect(Env *e, Val a) {
    (void)e;
    RtIoLoop *lp = (RtIoLoop *)(uintptr_t)v_car(a).as.i;
    Val r1 = v_cdr(a);
    char *host = v_to_cstr(v_car(r1));
    int port = (int)v_car(v_cdr(r1)).as.i;
    struct sockaddr_in addr;
    if (uv_ip4_addr(host, port, &addr) != 0) { free(host); rt_die("io-tcp-connect!: bad host"); }
    free(host);
    RtIoTcp *cli = (RtIoTcp *)calloc(1, sizeof(RtIoTcp));
    cli->loop = lp;
    uv_tcp_init(&lp->loop, &cli->handle);
    cli->handle.data = cli;
    RtIoConnectReq *cr = (RtIoConnectReq *)malloc(sizeof(RtIoConnectReq));
    cr->loop = lp;
    cr->tcp = cli;
    cr->req_id = lp->next_id++;
    cr->req.data = cr;
    if (uv_tcp_connect(&cr->req, &cli->handle, (const struct sockaddr *)&addr, rt_io_on_connect) != 0) {
        free(cr);
        uv_close((uv_handle_t *)&cli->handle, rt_io_tcp_close_cb);
        rt_die("io-tcp-connect!: connect failed");
    }
    return v_int(cr->req_id);
}

static Val p_io_tcp_read(Env *e, Val a) {
    (void)e;
    RtIoLoop *lp = (RtIoLoop *)(uintptr_t)v_car(a).as.i;
    Val r1 = v_cdr(a);
    RtIoTcp *tcp = as_io_tcp(v_car(r1));
    size_t maxn = (size_t)v_car(v_cdr(r1)).as.i;
    int64_t rid = lp->next_id++;
    tcp->read_req_id = rid;
    tcp->read_max = maxn;
    if (uv_read_start((uv_stream_t *)&tcp->handle, rt_io_alloc_cb, rt_io_on_read) != 0) {
        tcp->read_req_id = 0;
        rt_io_push_ev(lp, rid, RT_IO_EV_EOF, NULL, 0, 0);
    }
    return v_int(rid);
}

static Val p_io_tcp_write(Env *e, Val a) {
    (void)e;
    RtIoLoop *lp = (RtIoLoop *)(uintptr_t)v_car(a).as.i;
    Val r1 = v_cdr(a);
    RtIoTcp *tcp = as_io_tcp(v_car(r1));
    Val sv = v_car(v_cdr(r1));
    char *copy = NULL;
    size_t len = 0;
    if (sv.tag == T_TEXT) {
        len = sv.as.txt->len;
        copy = (char *)malloc(len > 0 ? len : 1);
        if (len > 0) memcpy(copy, sv.as.txt->data, len);
    } else {
        copy = v_to_cstr(sv);
        len = strlen(copy);
    }
    RtIoWriteReq *wr = (RtIoWriteReq *)malloc(sizeof(RtIoWriteReq));
    wr->loop = lp;
    wr->req_id = lp->next_id++;
    wr->buf = copy;
    wr->len = len;
    wr->req.data = wr;
    uv_buf_t uvbuf = uv_buf_init(copy, (unsigned int)len);
    if (uv_write(&wr->req, (uv_stream_t *)&tcp->handle, &uvbuf, 1, rt_io_on_write) != 0) {
        int64_t rid = wr->req_id;
        free(copy);
        free(wr);
        rt_io_push_ev(lp, rid, RT_IO_EV_INT, NULL, 0, 0);
        return v_int(rid);
    }
    return v_int(wr->req_id);
}

static Val p_io_tcp_close(Env *e, Val a) {
    (void)e;
    RtIoTcp *tcp = as_io_tcp(v_car(a));
    if (!uv_is_closing((uv_handle_t *)&tcp->handle)) {
        uv_close((uv_handle_t *)&tcp->handle, rt_io_tcp_close_cb);
    }
    return v_nil();
}
