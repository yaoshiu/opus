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

#include <sys/stat.h>

static Val p_mkdir_p(Env *e, Val a) {
    (void)e;
    char *path = v_to_cstr(v_car(a));
    for (char *p = path + 1; *p; p++) {
        if (*p == '/') {
            *p = '\0';
            mkdir(path, 0755);
            *p = '/';
        }
    }
    mkdir(path, 0755);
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


