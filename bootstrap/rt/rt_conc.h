/* rt_conc.h - Channels, MVars, threads & concurrency primitives (via libuv) */
/* Channels & MVars */
static Val p_chan_new(Env *e, Val a) {
    (void)e; (void)a;
    ChanBox *cb = (ChanBox *)RT_ALLOC(sizeof(ChanBox));
    uv_mutex_init(&cb->mu);
    uv_cond_init(&cb->cv);
    Val v; v.tag = T_CHAN; v.as.chan = cb; return v;
}

static Val p_send(Env *e, Val a) {
    (void)e;
    ChanBox *cb = v_car(a).as.chan;
    Val val = v_car(v_cdr(a));
    ChanNode *node = (ChanNode *)RT_ALLOC(sizeof(ChanNode));
    node->val = val; node->next = NULL;
    uv_mutex_lock(&cb->mu);
    if (cb->tail) cb->tail->next = node; else cb->head = node;
    cb->tail = node;
    uv_cond_signal(&cb->cv);
    uv_mutex_unlock(&cb->mu);
    return v_nil();
}

static Val p_recv(Env *e, Val a) {
    (void)e;
    ChanBox *cb = v_car(a).as.chan;
    uv_mutex_lock(&cb->mu);
    while (!cb->head) uv_cond_wait(&cb->cv, &cb->mu);
    ChanNode *node = cb->head;
    cb->head = node->next;
    if (!cb->head) cb->tail = NULL;
    Val r = node->val;
    uv_mutex_unlock(&cb->mu);
    return r;
}

static Val p_mvar_new(Env *e, Val a) {
    (void)e;
    MVarBox *mv = (MVarBox *)RT_ALLOC(sizeof(MVarBox));
    uv_mutex_init(&mv->mu);
    uv_cond_init(&mv->cv_full);
    uv_cond_init(&mv->cv_empty);
    mv->full = 1; mv->val = v_car(a);
    Val v; v.tag = T_MVAR; v.as.mvar = mv; return v;
}

static Val p_mvar_empty(Env *e, Val a) {
    (void)e; (void)a;
    MVarBox *mv = (MVarBox *)RT_ALLOC(sizeof(MVarBox));
    uv_mutex_init(&mv->mu);
    uv_cond_init(&mv->cv_full);
    uv_cond_init(&mv->cv_empty);
    mv->full = 0;
    Val v; v.tag = T_MVAR; v.as.mvar = mv; return v;
}

static Val p_mvar_take(Env *e, Val a) {
    (void)e;
    MVarBox *mv = v_car(a).as.mvar;
    uv_mutex_lock(&mv->mu);
    while (!mv->full) uv_cond_wait(&mv->cv_full, &mv->mu);
    Val r = mv->val; mv->full = 0;
    uv_cond_signal(&mv->cv_empty);
    uv_mutex_unlock(&mv->mu);
    return r;
}

static Val p_try_take(Env *e, Val a) {
    (void)e;
    MVarBox *mv = v_car(a).as.mvar;
    uv_mutex_lock(&mv->mu);
    if (!mv->full) { uv_mutex_unlock(&mv->mu); return v_bool(0); }
    Val r = mv->val; mv->full = 0;
    uv_cond_signal(&mv->cv_empty);
    uv_mutex_unlock(&mv->mu);
    return r;
}

static Val p_put(Env *e, Val a) {
    (void)e;
    MVarBox *mv = v_car(a).as.mvar;
    Val val = v_car(v_cdr(a));
    uv_mutex_lock(&mv->mu);
    while (mv->full) uv_cond_wait(&mv->cv_empty, &mv->mu);
    mv->val = val; mv->full = 1;
    uv_cond_signal(&mv->cv_full);
    uv_mutex_unlock(&mv->mu);
    return v_nil();
}

static Val p_sleep(Env *e, Val a) {
    (void)e;
    int64_t ms = v_car(a).as.i;
    if (ms > 0) uv_sleep((unsigned int)ms);
    return v_nil();
}

static Val p_num_cpus(Env *e, Val a) {
    (void)e; (void)a;
    unsigned int n = uv_available_parallelism();
    return v_int(n > 0 ? (int64_t)n : 1);
}

typedef struct {
    Val fn;
    ThreadBox *tb;
} SpawnArg;

static void rt_spawn_trampoline(void *p) {
    rt_set_stack_base(__builtin_frame_address(0));
    SpawnArg *sa = (SpawnArg *)p;
    Val fn = sa->fn;
    ThreadBox *tb = sa->tb;
    Val r = rt_call(fn, v_nil());
    uv_mutex_lock(&tb->mu);
    tb->result = r;
    tb->done = 1;
    uv_cond_broadcast(&tb->cv);
    uv_mutex_unlock(&tb->mu);
}

static Val p_spawn(Env *e, Val a) {
    (void)e;
    ThreadBox *tb = (ThreadBox *)RT_ALLOC(sizeof(ThreadBox));
    uv_mutex_init(&tb->mu);
    uv_cond_init(&tb->cv);
    tb->done = 0;
    SpawnArg *sa = (SpawnArg *)RT_ALLOC(sizeof(SpawnArg));
    sa->fn = v_car(a);
    sa->tb = tb;
    uv_thread_t tid;
    uv_thread_create(&tid, rt_spawn_trampoline, sa);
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

