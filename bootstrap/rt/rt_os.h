/* rt_os.h - File system, env, process exec, CLI args & monotonic clock primitives */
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
    if (fseek(f, 0, SEEK_END) != 0) { fclose(f); fprintf(stderr, "RuntimeError: cannot seek %s\n", path); exit(1); }
    long sz = ftell(f);
    if (sz < 0) { fclose(f); fprintf(stderr, "RuntimeError: cannot stat %s\n", path); exit(1); }
    fseek(f, 0, SEEK_SET);
    char *buf = (char *)malloc((size_t)sz + 1);
    if (!buf) { fclose(f); fprintf(stderr, "RuntimeError: out of memory reading %s\n", path); exit(1); }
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
#ifdef _WIN32
    int code = rc;
#else
    int code = WIFEXITED(rc) ? WEXITSTATUS(rc) : 1;
#endif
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
    size_t cap = 256, len = 0;
    char *line = (char *)malloc(cap);
    int ch;
    while ((ch = fgetc(stdin)) != EOF) {
        if (ch == '\n') break;
        if (len + 1 >= cap) { cap *= 2; line = (char *)realloc(line, cap); }
        line[len++] = (char)ch;
    }
    if (ch == EOF && len == 0) { free(line); return v_bool(0); }
    if (len > 0 && line[len - 1] == '\r') len--;
    line[len] = '\0';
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
    uv_fs_t req;
    int ok = (uv_fs_stat(NULL, &req, path, NULL) == 0) && ((req.statbuf.st_mode & S_IFMT) == S_IFREG);
    uv_fs_req_cleanup(&req);
    free(path);
    return v_bool(ok);
}

static Val p_list_dir(Env *e, Val a) {
    (void)e;
    char *path = v_to_cstr(v_car(a));
    uv_fs_t req;
    if (uv_fs_scandir(NULL, &req, path, 0, NULL) < 0) {
        fprintf(stderr, "RuntimeError: cannot open dir %s\n", path);
        exit(1);
    }
    free(path);
    Val rev = v_nil();
    uv_dirent_t ent;
    while (uv_fs_scandir_next(&req, &ent) != UV_EOF) {
        rev = v_cons(v_str(ent.name), rev);
    }
    uv_fs_req_cleanup(&req);
    Val res = v_nil();
    while (rev.tag == T_PAIR) { res = v_cons(rev.as.pair->head, res); rev = rev.as.pair->tail; }
    return res;
}

static Val p_mkdir_p(Env *e, Val a) {
    (void)e;
    char *path = v_to_cstr(v_car(a));
    uv_fs_t req;
    for (char *p = path + 1; *p; p++) {
        if (*p == '/' || *p == '\\') {
            char saved = *p;
            *p = '\0';
            uv_fs_mkdir(NULL, &req, path, 0755, NULL);
            uv_fs_req_cleanup(&req);
            *p = saved;
        }
    }
    uv_fs_mkdir(NULL, &req, path, 0755, NULL);
    uv_fs_req_cleanup(&req);
    free(path);
    return v_nil();
}

static Val p_str_hash(Env *e, Val a) {
    (void)e;
    Val v = v_car(a);
    const unsigned char *data;
    size_t len;
    char *tmp = NULL;
    if (v.tag == T_TEXT) {
        data = (const unsigned char *)v.as.txt->data;
        len = v.as.txt->len;
    } else {
        tmp = v_to_cstr(v);
        data = (const unsigned char *)tmp;
        len = strlen(tmp);
    }
    uint64_t h = 14695981039346656037ULL;
    for (size_t i = 0; i < len; i++) {
        h ^= (uint64_t)data[i];
        h *= 1099511628211ULL;
    }
    if (tmp) free(tmp);
    char buf[17];
    snprintf(buf, sizeof(buf), "%016llx", (unsigned long long)h);
    return v_text_n(buf, 16);
}


