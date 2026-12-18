/* rt_os.h - File system, env, process exec, CLI args, TTY readline & monotonic clock primitives */
#if !defined(_WIN32)
#include <termios.h>
#include <unistd.h>
#endif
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

/* Built-in VT100 interactive line editor (zero external deps, BSD-clean, Linux/macOS TTY + pipe fallback) */
#define RL_HIST_MAX 1000
static char **rl_hist = NULL;
static size_t rl_hist_len = 0;
static size_t rl_hist_cap = 0;

static void rl_hist_push(const char *s) {
    if (!s || s[0] == '\0') return;
    if (rl_hist_len > 0 && strcmp(rl_hist[rl_hist_len - 1], s) == 0) return;
    if (rl_hist_len >= RL_HIST_MAX) {
        free(rl_hist[0]);
        memmove(rl_hist, rl_hist + 1, (rl_hist_len - 1) * sizeof(char *));
        rl_hist_len--;
    }
    if (rl_hist_len >= rl_hist_cap) {
        rl_hist_cap = rl_hist_cap ? rl_hist_cap * 2 : 64;
        rl_hist = (char **)realloc(rl_hist, rl_hist_cap * sizeof(char *));
    }
    size_t n = strlen(s);
    char *cp = (char *)malloc(n + 1);
    memcpy(cp, s, n + 1);
    rl_hist[rl_hist_len++] = cp;
}

static Val p_readline_hist_add(Env *e, Val a) {
    (void)e;
    char *s = v_to_cstr(v_car(a));
    rl_hist_push(s);
    free(s);
    return v_nil();
}

static Val p_readline_hist_load(Env *e, Val a) {
    (void)e;
    char *path = v_to_cstr(v_car(a));
    FILE *f = fopen(path, "rb");
    free(path);
    if (!f) return v_bool(0);
    size_t cap = 256;
    char *buf = (char *)malloc(cap);
    for (;;) {
        size_t len = 0;
        int ch;
        while ((ch = fgetc(f)) != EOF && ch != '\n') {
            if (len + 1 >= cap) { cap *= 2; buf = (char *)realloc(buf, cap); }
            buf[len++] = (char)ch;
        }
        if (ch == EOF && len == 0) break;
        if (len > 0 && buf[len - 1] == '\r') len--;
        buf[len] = '\0';
        rl_hist_push(buf);
        if (ch == EOF) break;
    }
    free(buf);
    fclose(f);
    return v_bool(1);
}

static Val p_readline_hist_save(Env *e, Val a) {
    (void)e;
    char *path = v_to_cstr(v_car(a));
    FILE *f = fopen(path, "wb");
    free(path);
    if (!f) return v_bool(0);
    for (size_t i = 0; i < rl_hist_len; i++) {
        fputs(rl_hist[i], f);
        fputc('\n', f);
    }
    fclose(f);
    return v_bool(1);
}

#if !defined(_WIN32)
static void rl_refresh(const char *prompt, const char *buf, size_t len, size_t pos) {
    fprintf(stdout, "\r%s", prompt);
    if (len > 0) fwrite(buf, 1, len, stdout);
    fputs("\x1b[0K", stdout);
    if (len > pos) fprintf(stdout, "\x1b[%zuD", len - pos);
    fflush(stdout);
}

static void rl_set_buf(char **buf, size_t *cap, size_t *len, size_t *pos, const char *src) {
    size_t n = strlen(src);
    if (n + 1 > *cap) {
        *cap = n + 64;
        *buf = (char *)realloc(*buf, *cap);
    }
    memcpy(*buf, src, n + 1);
    *len = n;
    *pos = n;
}
#endif

static Val p_readline(Env *e, Val a) {
    (void)e;
    char *prompt = v_to_cstr(v_car(a));
#if !defined(_WIN32)
    if (uv_guess_handle(0) == UV_TTY && uv_guess_handle(1) == UV_TTY) {
        struct termios orig;
        if (tcgetattr(STDIN_FILENO, &orig) == 0) {
            struct termios raw = orig;
            raw.c_iflag &= (tcflag_t)~(BRKINT | ICRNL | INPCK | ISTRIP | IXON);
            raw.c_cflag |= (tcflag_t)(CS8);
            raw.c_lflag &= (tcflag_t)~(ECHO | ICANON | IEXTEN | ISIG);
            raw.c_cc[VMIN] = 1;
            raw.c_cc[VTIME] = 0;
            if (tcsetattr(STDIN_FILENO, TCSAFLUSH, &raw) == 0) {
                size_t cap = 256, len = 0, pos = 0;
                char *buf = (char *)malloc(cap);
                buf[0] = '\0';
                char *draft = NULL;
                size_t hist_idx = rl_hist_len;
                int eof = 0;
                rl_refresh(prompt, buf, len, pos);
                for (;;) {
                    unsigned char c = 0;
                    ssize_t nread = read(STDIN_FILENO, &c, 1);
                    if (nread <= 0) { eof = 1; break; }
                    if (c == '\r' || c == '\n') {
                        fputs("\r\n", stdout);
                        fflush(stdout);
                        break;
                    } else if (c == 3) { /* Ctrl-C: cancel line */
                        fputs("^C\r\n", stdout);
                        fflush(stdout);
                        len = 0; pos = 0; buf[0] = '\0';
                        break;
                    } else if (c == 4) { /* Ctrl-D */
                        if (len == 0) {
                            fputs("\r\n", stdout);
                            fflush(stdout);
                            eof = 1;
                            break;
                        }
                        if (pos < len) {
                            memmove(buf + pos, buf + pos + 1, len - pos);
                            len--;
                            rl_refresh(prompt, buf, len, pos);
                        }
                    } else if (c == 127 || c == 8) { /* Backspace */
                        if (pos > 0) {
                            memmove(buf + pos - 1, buf + pos, len - pos + 1);
                            pos--; len--;
                            rl_refresh(prompt, buf, len, pos);
                        }
                    } else if (c == 1) { /* Ctrl-A: Home */
                        pos = 0; rl_refresh(prompt, buf, len, pos);
                    } else if (c == 5) { /* Ctrl-E: End */
                        pos = len; rl_refresh(prompt, buf, len, pos);
                    } else if (c == 2) { /* Ctrl-B: Left */
                        if (pos > 0) { pos--; rl_refresh(prompt, buf, len, pos); }
                    } else if (c == 6) { /* Ctrl-F: Right */
                        if (pos < len) { pos++; rl_refresh(prompt, buf, len, pos); }
                    } else if (c == 11) { /* Ctrl-K: kill to end */
                        len = pos; buf[len] = '\0';
                        rl_refresh(prompt, buf, len, pos);
                    } else if (c == 21) { /* Ctrl-U: clear line */
                        len = 0; pos = 0; buf[0] = '\0';
                        rl_refresh(prompt, buf, len, pos);
                    } else if (c == 23) { /* Ctrl-W: delete prev word */
                        size_t old_pos = pos;
                        while (pos > 0 && buf[pos - 1] == ' ') pos--;
                        while (pos > 0 && buf[pos - 1] != ' ') pos--;
                        size_t diff = old_pos - pos;
                        if (diff > 0) {
                            memmove(buf + pos, buf + old_pos, len - old_pos + 1);
                            len -= diff;
                            rl_refresh(prompt, buf, len, pos);
                        }
                    } else if (c == 12) { /* Ctrl-L: clear screen */
                        fputs("\x1b[H\x1b[2J", stdout);
                        rl_refresh(prompt, buf, len, pos);
                    } else if (c == 16 || c == 14) { /* Ctrl-P / Ctrl-N: history */
                        int dir = (c == 16) ? -1 : 1;
                        if (dir < 0 && hist_idx > 0) {
                            if (hist_idx == rl_hist_len) {
                                free(draft);
                                draft = (char *)malloc(len + 1);
                                memcpy(draft, buf, len + 1);
                            }
                            hist_idx--;
                            rl_set_buf(&buf, &cap, &len, &pos, rl_hist[hist_idx]);
                            rl_refresh(prompt, buf, len, pos);
                        } else if (dir > 0 && hist_idx < rl_hist_len) {
                            hist_idx++;
                            rl_set_buf(&buf, &cap, &len, &pos,
                                       hist_idx == rl_hist_len ? (draft ? draft : "") : rl_hist[hist_idx]);
                            rl_refresh(prompt, buf, len, pos);
                        }
                    } else if (c == 27) { /* ESC sequence */
                        unsigned char seq[3] = {0, 0, 0};
                        if (read(STDIN_FILENO, &seq[0], 1) == 1 && read(STDIN_FILENO, &seq[1], 1) == 1) {
                            if (seq[0] == '[') {
                                if (seq[1] == 'A') { /* Up */
                                    if (hist_idx > 0) {
                                        if (hist_idx == rl_hist_len) {
                                            free(draft);
                                            draft = (char *)malloc(len + 1);
                                            memcpy(draft, buf, len + 1);
                                        }
                                        hist_idx--;
                                        rl_set_buf(&buf, &cap, &len, &pos, rl_hist[hist_idx]);
                                        rl_refresh(prompt, buf, len, pos);
                                    }
                                } else if (seq[1] == 'B') { /* Down */
                                    if (hist_idx < rl_hist_len) {
                                        hist_idx++;
                                        rl_set_buf(&buf, &cap, &len, &pos,
                                                   hist_idx == rl_hist_len ? (draft ? draft : "") : rl_hist[hist_idx]);
                                        rl_refresh(prompt, buf, len, pos);
                                    }
                                } else if (seq[1] == 'C') { /* Right */
                                    if (pos < len) { pos++; rl_refresh(prompt, buf, len, pos); }
                                } else if (seq[1] == 'D') { /* Left */
                                    if (pos > 0) { pos--; rl_refresh(prompt, buf, len, pos); }
                                } else if (seq[1] == 'H') { /* Home */
                                    pos = 0; rl_refresh(prompt, buf, len, pos);
                                } else if (seq[1] == 'F') { /* End */
                                    pos = len; rl_refresh(prompt, buf, len, pos);
                                } else if (seq[1] >= '0' && seq[1] <= '9') {
                                    if (read(STDIN_FILENO, &seq[2], 1) == 1 && seq[2] == '~') {
                                        if (seq[1] == '3' && pos < len) { /* Delete */
                                            memmove(buf + pos, buf + pos + 1, len - pos);
                                            len--;
                                            rl_refresh(prompt, buf, len, pos);
                                        } else if (seq[1] == '1' || seq[1] == '7') {
                                            pos = 0; rl_refresh(prompt, buf, len, pos);
                                        } else if (seq[1] == '4' || seq[1] == '8') {
                                            pos = len; rl_refresh(prompt, buf, len, pos);
                                        }
                                    }
                                }
                            } else if (seq[0] == 'O') {
                                if (seq[1] == 'H') { pos = 0; rl_refresh(prompt, buf, len, pos); }
                                else if (seq[1] == 'F') { pos = len; rl_refresh(prompt, buf, len, pos); }
                            }
                        }
                    } else if (c >= 32) {
                        if (len + 2 >= cap) { cap *= 2; buf = (char *)realloc(buf, cap); }
                        memmove(buf + pos + 1, buf + pos, len - pos + 1);
                        buf[pos++] = (char)c;
                        len++;
                        rl_refresh(prompt, buf, len, pos);
                    }
                }
                tcsetattr(STDIN_FILENO, TCSAFLUSH, &orig);
                free(draft);
                free(prompt);
                if (eof) { free(buf); return v_bool(0); }
                Val r = v_str(buf);
                free(buf);
                return r;
            }
        }
    }
#endif
    /* Non-TTY / piped fallback */
    fputs(prompt, stdout);
    fflush(stdout);
    free(prompt);
    return p_read_line(NULL, v_nil());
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


