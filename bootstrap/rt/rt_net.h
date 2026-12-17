/* rt_net.h - Blocking & non-blocking TCP sockets and Linux epoll primitives */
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

