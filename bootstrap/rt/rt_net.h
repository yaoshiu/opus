/* rt_net.h - Cross-platform TCP sockets and libuv event poller (epoll/kqueue/IOCP) */

#ifndef MSG_NOSIGNAL
#define MSG_NOSIGNAL 0
#endif

static inline int rt_set_nonblock(uv_os_sock_t fd) {
#ifdef _WIN32
    u_long mode = 1;
    return ioctlsocket(fd, FIONBIO, &mode);
#else
    int fl = fcntl((int)fd, F_GETFL, 0);
    if (fl < 0) return -1;
    return fcntl((int)fd, F_SETFL, fl | O_NONBLOCK);
#endif
}

static inline void rt_close_sock(uv_os_sock_t fd) {
#ifdef _WIN32
    closesocket(fd);
#else
    close((int)fd);
#endif
}

static inline int rt_sock_would_block(void) {
#ifdef _WIN32
    return WSAGetLastError() == WSAEWOULDBLOCK;
#else
    return errno == EAGAIN || errno == EWOULDBLOCK;
#endif
}

static inline int rt_sock_in_progress(void) {
#ifdef _WIN32
    int e = WSAGetLastError();
    return e == WSAEWOULDBLOCK || e == WSAEINPROGRESS;
#else
    return errno == EINPROGRESS;
#endif
}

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

static Val p_fd_nonblock(Env *e, Val a) {
    (void)e;
    if (rt_set_nonblock((uv_os_sock_t)v_car(a).as.i) < 0) rt_die("fd-nonblock!: failed");
    return v_nil();
}

static Val p_tcp_port(Env *e, Val a) {
    (void)e;
    uv_os_sock_t fd = (uv_os_sock_t)v_car(a).as.i;
    struct sockaddr_in addr;
    socklen_t len = sizeof(addr);
    if (getsockname(fd, (struct sockaddr *)&addr, &len) < 0) rt_die("tcp-port!: getsockname failed");
    return v_int((int64_t)ntohs(addr.sin_port));
}

/* Cross-platform event poller backed by libuv (epoll on Linux, kqueue on macOS/BSD, IOCP on Windows) */
typedef struct RtPollEntry {
    uv_poll_t handle;
    uv_os_sock_t fd;
    struct RtPoller *poller;
    struct RtPollEntry *next;
} RtPollEntry;

typedef struct RtPoller {
    uv_loop_t loop;
    uv_timer_t timer;
    RtPollEntry *entries;
    int64_t out_fds[64];
    int out_masks[64];
    int out_n;
} RtPoller;

static void rt_poll_free_cb(uv_handle_t *h) {
    free(h->data);
}

static void rt_poll_timer_cb(uv_timer_t *t) {
    uv_stop(t->loop);
}

static void rt_poll_ev_cb(uv_poll_t *handle, int status, int events) {
    RtPollEntry *ent = (RtPollEntry *)handle->data;
    RtPoller *p = ent->poller;
    int m = 0;
    if (status < 0) {
        m = 3;
    } else {
        if (events & (UV_READABLE | UV_DISCONNECT)) m |= 1;
        if (events & (UV_WRITABLE | UV_DISCONNECT)) m |= 2;
    }
    if (p->out_n < 64) {
        p->out_fds[p->out_n] = (int64_t)ent->fd;
        p->out_masks[p->out_n] = m;
        p->out_n++;
    }
    uv_stop(&p->loop);
}

static Val p_epoll_create(Env *e, Val a) {
    (void)e; (void)a;
    RtPoller *p = (RtPoller *)calloc(1, sizeof(RtPoller));
    if (uv_loop_init(&p->loop) != 0) { free(p); rt_die("epoll-create!: uv_loop_init failed"); }
    uv_timer_init(&p->loop, &p->timer);
    return v_int((int64_t)(uintptr_t)p);
}

static Val p_epoll_add(Env *e, Val a) {
    (void)e;
    RtPoller *p = (RtPoller *)(uintptr_t)v_car(a).as.i;
    Val r1 = v_cdr(a);
    uv_os_sock_t fd = (uv_os_sock_t)v_car(r1).as.i;
    int mask = (int)v_car(v_cdr(r1)).as.i;
    int uv_ev = 0;
    if (mask & 1) uv_ev |= UV_READABLE;
    if (mask & 2) uv_ev |= UV_WRITABLE;
    RtPollEntry *ent = p->entries;
    while (ent && ent->fd != fd) ent = ent->next;
    if (!ent) {
        ent = (RtPollEntry *)calloc(1, sizeof(RtPollEntry));
        ent->fd = fd;
        ent->poller = p;
        if (uv_poll_init_socket(&p->loop, &ent->handle, fd) != 0) {
            free(ent);
            rt_die("epoll-add!: uv_poll_init_socket failed");
        }
        ent->handle.data = ent;
        ent->next = p->entries;
        p->entries = ent;
    }
    if (uv_poll_start(&ent->handle, uv_ev, rt_poll_ev_cb) != 0) {
        rt_die("epoll-add!: uv_poll_start failed");
    }
    return v_nil();
}

static Val p_epoll_del(Env *e, Val a) {
    (void)e;
    RtPoller *p = (RtPoller *)(uintptr_t)v_car(a).as.i;
    uv_os_sock_t fd = (uv_os_sock_t)v_car(v_cdr(a)).as.i;
    RtPollEntry **pp = &p->entries;
    while (*pp) {
        if ((*pp)->fd == fd) {
            RtPollEntry *ent = *pp;
            *pp = ent->next;
            uv_poll_stop(&ent->handle);
            uv_close((uv_handle_t *)&ent->handle, rt_poll_free_cb);
            return v_nil();
        }
        pp = &(*pp)->next;
    }
    return v_nil();
}

static Val p_epoll_wait(Env *e, Val a) {
    (void)e;
    RtPoller *p = (RtPoller *)(uintptr_t)v_car(a).as.i;
    int timeout = (int)v_car(v_cdr(a)).as.i;
    p->out_n = 0;
    if (timeout > 0) {
        uv_timer_start(&p->timer, rt_poll_timer_cb, (uint64_t)timeout, 0);
        uv_run(&p->loop, UV_RUN_ONCE);
        uv_timer_stop(&p->timer);
    } else if (timeout == 0) {
        uv_run(&p->loop, UV_RUN_NOWAIT);
    } else {
        uv_run(&p->loop, UV_RUN_ONCE);
    }
    if (p->out_n <= 0) return v_nil();
    Val res = v_nil();
    for (int i = p->out_n - 1; i >= 0; i--) {
        res = v_cons(v_cons(v_int(p->out_fds[i]), v_int(p->out_masks[i])), res);
    }
    return res;
}

static Val p_tcp_accept_nb(Env *e, Val a) {
    (void)e;
    uv_os_sock_t lfd = (uv_os_sock_t)v_car(a).as.i;
    uv_os_sock_t cfd = accept(lfd, NULL, NULL);
    if (cfd == (uv_os_sock_t)-1) {
        if (rt_sock_would_block()) return v_sym("would-block");
        rt_die("tcp-accept-nb!: accept failed");
    }
    rt_set_nonblock(cfd);
    return v_int((int64_t)cfd);
}

static Val p_tcp_connect_nb(Env *e, Val a) {
    (void)e;
    char *host = v_to_cstr(v_car(a));
    int port = (int)v_car(v_cdr(a)).as.i;
    uv_os_sock_t fd = socket(AF_INET, SOCK_STREAM, 0);
    if (fd == (uv_os_sock_t)-1) { free(host); rt_die("tcp-connect-nb!: socket failed"); }
    rt_set_nonblock(fd);
    struct sockaddr_in addr;
    if (uv_ip4_addr(host, port, &addr) != 0) { free(host); rt_close_sock(fd); rt_die("tcp-connect-nb!: bad host"); }
    free(host);
    int rc = connect(fd, (struct sockaddr *)&addr, sizeof(addr));
    if (rc == 0) return v_cons(v_int((int64_t)fd), v_bool(1));
    if (rt_sock_in_progress()) return v_cons(v_int((int64_t)fd), v_bool(0));
    rt_close_sock(fd);
    rt_die("tcp-connect-nb!: connect failed");
    return v_nil();
}

static Val p_tcp_recv_nb(Env *e, Val a) {
    (void)e;
    uv_os_sock_t fd = (uv_os_sock_t)v_car(a).as.i;
    size_t maxn = (size_t)v_car(v_cdr(a)).as.i;
    static _Thread_local char sbuf[4096];
    char *buf = (maxn <= sizeof(sbuf)) ? sbuf : (char *)malloc(maxn);
    ssize_t n = recv(fd, buf, (int)maxn, 0);
    if (n < 0) {
        if (buf != sbuf) free(buf);
        if (rt_sock_would_block()) return v_sym("would-block");
        return v_nil();
    }
    if (n == 0) { if (buf != sbuf) free(buf); return v_nil(); }
    Val res = v_text_n(buf, (size_t)n);
    if (buf != sbuf) free(buf);
    return res;
}

static Val p_tcp_send_nb(Env *e, Val a) {
    (void)e;
    uv_os_sock_t fd = (uv_os_sock_t)v_car(a).as.i;
    Val sv = v_car(v_cdr(a));
    ssize_t n;
    if (__builtin_expect(sv.tag == T_TEXT, 1)) {
        n = send(fd, sv.as.txt->data, (int)sv.as.txt->len, MSG_NOSIGNAL);
    } else {
        char *data = v_to_cstr(sv);
        n = send(fd, data, (int)strlen(data), MSG_NOSIGNAL);
        free(data);
    }
    if (n < 0) {
        if (rt_sock_would_block()) return v_sym("would-block");
        return v_int(0);
    }
    return v_int((int64_t)n);
}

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
