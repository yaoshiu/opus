/* rt_coll.h - O(1) Vectors, thread-safe SipHash Dicts & flat UTF-8 String primitives */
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

