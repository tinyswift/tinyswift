//! Coroutines for tasks: the C runtime that gives each task its own stack,
//! so a task can suspend (waiting for a continuation, a task's value or
//! time to pass) and let the others run. The C backend includes it in the
//! program; the native backends compile it with the program's C shims.
//!
//! `ts_co_spawn(fn, arg, 0, _)` makes a task of `fn(arg)`, on a new stack,
//! which starts when the caller suspends or finishes. A suspended task is
//! either ready (in the ready queue), or parked: waiting for an object to be
//! woken, for a file descriptor or for a time. Whoever is outside any task
//! (the program's top level) runs the ready tasks while it waits itself.
//!
//! - `ts_co_park(key)` parks the caller until `ts_co_wake(key)`, `key` being
//!   the address of the object that will change. It returns 0 when nothing
//!   is left that could wake it (a deadlock), else 1. `ts_co_lock(key)` and
//!   `ts_co_unlock(key)` bracket the check of the condition and the change
//!   to it; `ts_co_park` is called, and returns, with the lock held. With
//!   all tasks on one thread they have nothing to do.
//! - `ts_co_yield()` lets the other ready tasks run.
//! - `ts_co_sleep(ns)` parks the caller for a time (0 if it can't).
//! - `ts_co_park_for(key, ns)` is `ts_co_park` that also ends after a time.
//! - `ts_co_current()` is the `arg` of the running task, 0 outside any.
//! - `ts_co_wait_fd(fd, events)` parks it until a file descriptor is ready
//!   (`poll` events: 1 to read, 4 to write). It returns 1, or 0 if the
//!   descriptor was closed in the meantime: its number may be another
//!   file's by then.
//! - `ts_co_unwait_fd(fd)` ends all waits for a descriptor about to be
//!   closed.
//! - `ts_co_run()` runs one ready task, waiting for one if need be; 0 when
//!   no task is left that could run.
//!
//! With `TS_PARALLEL` (`Checked::parallel`), `ts_co_spawn(fn, arg, 1, _)` leaves
//! `fn(arg)` to whichever worker thread takes it first; there is one per
//! core (or `TINYSWIFT_THREADS`). A task stays on the thread that started
//! it, and so does everything about it: other threads only put it in that
//! thread's inbox to wake it. The locks of `ts_co_lock` are real then, and
//! `ts_co_actor_enter`/`ts_co_actor_leave` bracket the methods of actors.
//!
//! The context switch is a few lines of assembly per architecture
//! (x86-64, AArch64, RISC-V 64). Elsewhere (bare metal, 32-bit targets)
//! a task runs to completion when it is started, as before. WebAssembly and
//! the interpreter don't use any of this: see `crate::ir::suspend`.

/// The C source of the coroutine runtime.
pub const CORO_C: &str = r#"
#include <stdint.h>
#include <stddef.h>
#include <stdlib.h>
#if (defined(__x86_64__) || defined(__aarch64__) || (defined(__riscv) && __riscv_xlen == 64)) && \
    (defined(__linux__) || defined(__APPLE__))
#define TS_CO_SWITCH 1
#include <sys/mman.h>
#include <poll.h>
#include <time.h>
#include <unistd.h>
#ifdef TS_PARALLEL
#include <pthread.h>
#endif
#if defined(__SANITIZE_THREAD__) /* TSan must know of the stack switches */
#define TS_CO_TSAN 1
void *__tsan_get_current_fiber(void);
void *__tsan_create_fiber(unsigned flags);
void __tsan_destroy_fiber(void *fiber);
void __tsan_switch_to_fiber(void *fiber, unsigned flags);
#endif
#if !defined(MAP_ANON)
#if defined(MAP_ANONYMOUS)
#define MAP_ANON MAP_ANONYMOUS
#else
#define MAP_ANON 0x20 /* Linux, hidden by strict standard modes */
#endif
#endif
#endif

typedef void (*ts_co_fn)(int64_t);

#ifdef TS_CO_SWITCH
typedef struct ts_co {
    void *sp;
    struct ts_co *resumer;
    struct ts_co *next;      /* in the ready queue or a list of parked tasks */
    struct ts_worker *owner; /* the thread it runs on */
    int64_t *actor;          /* the lock of the actor it is on, if any */
    int64_t key;             /* the object it is parked on */
    int parked;
    int timed;               /* parked on `key`, but only for a time */
    char *stack;
    size_t size;
    ts_co_fn fn;
    int64_t arg;
    int done;
#ifdef TS_CO_ARP
    void **arp; /* the C backend's autorelease pool, one per task */
    size_t arp_len, arp_cap;
#endif
#ifdef TS_CO_ACCESS
    ts_access *accesses; /* the C backend's accesses in progress */
#endif
#ifdef TS_CO_TSAN
    void *fiber;
#endif
} ts_co;

/* A task that no thread has started yet. */
typedef struct ts_job {
    ts_co_fn fn;
    int64_t arg;
    struct ts_job *newer, *older;
} ts_job;

typedef struct {
    int64_t at, seq;
    ts_co *co;
} ts_co_timer;

void ts_co_switch(void **save, void *to);

/* The name may be a macro (see `crate::library`). */
#define TS_CO_TEXT(x) #x
#define TS_CO_NAME(x) TS_CO_TEXT(x)
#if defined(__APPLE__)
#define TS_CO_SYM "_" TS_CO_NAME(ts_co_switch)
#else
#define TS_CO_SYM TS_CO_NAME(ts_co_switch)
#endif

#if defined(__x86_64__)
__asm__(".text\n.globl " TS_CO_SYM "\n" TS_CO_SYM ":\n"
        "pushq %rbp\npushq %rbx\npushq %r12\npushq %r13\npushq %r14\npushq %r15\n"
        "movq %rsp, (%rdi)\nmovq %rsi, %rsp\n"
        "popq %r15\npopq %r14\npopq %r13\npopq %r12\npopq %rbx\npopq %rbp\nret\n");
#define TS_CO_FRAME 64
#elif defined(__aarch64__)
__asm__(".text\n.globl " TS_CO_SYM "\n.p2align 2\n" TS_CO_SYM ":\n"
        "sub sp, sp, #176\n"
        "stp x19, x20, [sp, #0]\nstp x21, x22, [sp, #16]\nstp x23, x24, [sp, #32]\n"
        "stp x25, x26, [sp, #48]\nstp x27, x28, [sp, #64]\nstp x29, x30, [sp, #80]\n"
        "stp d8, d9, [sp, #96]\nstp d10, d11, [sp, #112]\nstp d12, d13, [sp, #128]\nstp d14, d15, [sp, #144]\n"
        "mov x9, sp\nstr x9, [x0]\nmov sp, x1\n"
        "ldp x19, x20, [sp, #0]\nldp x21, x22, [sp, #16]\nldp x23, x24, [sp, #32]\n"
        "ldp x25, x26, [sp, #48]\nldp x27, x28, [sp, #64]\nldp x29, x30, [sp, #80]\n"
        "ldp d8, d9, [sp, #96]\nldp d10, d11, [sp, #112]\nldp d12, d13, [sp, #128]\nldp d14, d15, [sp, #144]\n"
        "add sp, sp, #176\nret\n");
#define TS_CO_FRAME 176
#else
__asm__(".text\n.globl " TS_CO_SYM "\n.p2align 2\n" TS_CO_SYM ":\n"
        "addi sp, sp, -208\n"
        "sd ra, 0(sp)\nsd s0, 8(sp)\nsd s1, 16(sp)\nsd s2, 24(sp)\nsd s3, 32(sp)\nsd s4, 40(sp)\n"
        "sd s5, 48(sp)\nsd s6, 56(sp)\nsd s7, 64(sp)\nsd s8, 72(sp)\nsd s9, 80(sp)\nsd s10, 88(sp)\nsd s11, 96(sp)\n"
        "fsd fs0, 104(sp)\nfsd fs1, 112(sp)\nfsd fs2, 120(sp)\nfsd fs3, 128(sp)\nfsd fs4, 136(sp)\nfsd fs5, 144(sp)\n"
        "fsd fs6, 152(sp)\nfsd fs7, 160(sp)\nfsd fs8, 168(sp)\nfsd fs9, 176(sp)\nfsd fs10, 184(sp)\nfsd fs11, 192(sp)\n"
        "sd sp, 0(a0)\nmv sp, a1\n"
        "ld ra, 0(sp)\nld s0, 8(sp)\nld s1, 16(sp)\nld s2, 24(sp)\nld s3, 32(sp)\nld s4, 40(sp)\n"
        "ld s5, 48(sp)\nld s6, 56(sp)\nld s7, 64(sp)\nld s8, 72(sp)\nld s9, 80(sp)\nld s10, 88(sp)\nld s11, 96(sp)\n"
        "fld fs0, 104(sp)\nfld fs1, 112(sp)\nfld fs2, 120(sp)\nfld fs3, 128(sp)\nfld fs4, 136(sp)\nfld fs5, 144(sp)\n"
        "fld fs6, 152(sp)\nfld fs7, 160(sp)\nfld fs8, 168(sp)\nfld fs9, 176(sp)\nfld fs10, 184(sp)\nfld fs11, 192(sp)\n"
        "addi sp, sp, 208\nret\n");
#define TS_CO_FRAME 208
#endif

/* A task's wait for a file descriptor, on its stack. */
typedef struct ts_fd_wait {
    ts_co *co;
    int64_t fd;
    int state;                /* TS_FD_... (atomic); who changes TS_FD_WAITING wakes the task */
    struct ts_fd_wait *next;  /* in the bucket of `fd` */
} ts_fd_wait;
enum { TS_FD_WAITING, TS_FD_READY, TS_FD_CLOSED };

/* What a thread that runs tasks keeps. A task stays on the thread that
   started it, so only `inbox` is touched by other threads. */
typedef struct ts_worker {
    ts_co top;                /* the thread's own stack, outside any task */
    ts_co *current;
    ts_co *head, *tail;       /* the ready queue */
    ts_co *spare;             /* finished tasks, whose stacks are used again */
    int nspare;
    struct ts_fd_wait **waiting; /* tasks waiting for file descriptors ... */
    struct pollfd *fds;       /* ... (first, with threads: the wake pipe) */
    int64_t nwaiting, capwaiting;
    ts_co_timer *timers;      /* sleeping tasks: a binary heap, the first to wake on top */
    int64_t ntimers, captimers, seq;
    unsigned turn;
#ifdef TS_PARALLEL
    ts_co *inbox;             /* tasks other threads woke, last first (atomic) */
    pthread_mutex_t lock;     /* of the jobs */
    ts_job *newest, *oldest;  /* tasks started here that nobody runs yet */
    int njobs;                /* how many (changed under `lock`) */
    pthread_cond_t wake;
    int yielded;              /* a task here gave way: look for a job first */
    int idle;                 /* 1 waiting on `wake`, 2 in `poll` (under ts_par_sched) */
    int nudged;
    int external;             /* idle, but a time or a descriptor will wake it */
    int pipe[2];
    struct ts_worker *next_idle;
#endif
} ts_worker;

#ifdef TS_PARALLEL
/* The main thread's; the others allocate theirs. */
static ts_worker ts_main_worker = { .lock = PTHREAD_MUTEX_INITIALIZER, .wake = PTHREAD_COND_INITIALIZER, .pipe = { -1, -1 } };
static _Thread_local ts_worker *ts_this_worker;
static ts_worker *ts_worker_get(void) {
    ts_worker *w = ts_this_worker;
    if (!w) { /* the main thread, the first time */
        w = ts_this_worker = &ts_main_worker;
        w->current = &w->top;
        w->top.owner = w;
    }
    return w;
}
#else
static ts_worker ts_main_worker = { .current = &ts_main_worker.top };
#define ts_worker_get() (&ts_main_worker)
#endif

/* Tasks parked on objects, by a hash of the object's address, each list in
   the order they were parked. With threads, the bucket's mutex is the
   object's lock. */
#define TS_CO_BUCKETS 256
static struct ts_bucket {
#ifdef TS_PARALLEL
    _Alignas(64) pthread_mutex_t lock;
#endif
    ts_co *head, *tail;
    ts_fd_wait *fds;          /* waits for descriptors: the key is the descriptor */
} ts_co_parked[TS_CO_BUCKETS]
#ifdef TS_PARALLEL
    = { [0 ... TS_CO_BUCKETS - 1] = { PTHREAD_MUTEX_INITIALIZER, 0, 0, 0 } }
#endif
;

static struct ts_bucket *ts_co_bucket(int64_t key) {
    return &ts_co_parked[((uint64_t)key * 0x9E3779B97F4A7C15u) >> 56];
}

#ifdef TS_PARALLEL
void ts_co_lock(int64_t key) { pthread_mutex_lock(&ts_co_bucket(key)->lock); }
void ts_co_unlock(int64_t key) { pthread_mutex_unlock(&ts_co_bucket(key)->lock); }
#else
void ts_co_lock(int64_t key) { (void)key; }
void ts_co_unlock(int64_t key) { (void)key; }
#endif

/* Switches stacks (and per-task state) from `from` to `to`. */
static void ts_co_jump(ts_co *from, ts_co *to) {
#ifdef TS_CO_ARP
    from->arp = ts_arp;
    from->arp_len = ts_arp_len;
    from->arp_cap = ts_arp_cap;
    ts_arp = to->arp;
    ts_arp_len = to->arp_len;
    ts_arp_cap = to->arp_cap;
#endif
#ifdef TS_CO_ACCESS
    from->accesses = ts_accesses;
    ts_accesses = to->accesses;
#endif
#ifdef TS_CO_TSAN
    if (!from->fiber) from->fiber = __tsan_get_current_fiber();
    __tsan_switch_to_fiber(to->fiber, 0);
#endif
    ts_co_switch(&from->sp, to->sp);
}

static void ts_co_start(void) {
    ts_co *co = ts_worker_get()->current;
    co->fn(co->arg);
    co->done = 1;
    ts_co_jump(co, co->resumer);
}

/* Gives `co`, which is about to run for the first time, a stack: one that a
   finished task has left, or a new one. Returns 0 if there is none. */
static int ts_co_give_stack(ts_worker *w, ts_co *co) {
    ts_co *old = w->spare;
    if (old) {
        w->spare = old->next;
        w->nspare--;
        co->stack = old->stack;
        co->size = old->size;
        free(old);
    } else {
        size_t page = (size_t)sysconf(_SC_PAGESIZE);
        size_t size = 256 * 1024 + page;
        char *stack = mmap(NULL, size, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANON, -1, 0);
        if (stack == MAP_FAILED) return 0;
        mprotect(stack, page, PROT_NONE); /* a guard page below the stack */
        co->stack = stack;
        co->size = size;
    }
    uintptr_t top = ((uintptr_t)co->stack + co->size) & ~(uintptr_t)15;
    void **sp;
#if defined(__x86_64__)
    sp = (void **)top;
    *--sp = 0;                       /* keeps the entry's stack aligned */
    *--sp = (void *)ts_co_start;     /* where `ret` goes */
    for (int i = 0; i < 6; i++) *--sp = 0;
#else
    sp = (void **)(top - TS_CO_FRAME);
    for (int i = 0; i < TS_CO_FRAME / 8; i++) sp[i] = 0;
#if defined(__aarch64__)
    sp[11] = (void *)ts_co_start;    /* x30 */
#else
    sp[0] = (void *)ts_co_start;     /* ra */
#endif
#endif
    co->sp = sp;
#ifdef TS_CO_TSAN
    co->fiber = __tsan_create_fiber(0);
#endif
    return 1;
}

/* Switches from the running coroutine to `to`, which will return here. */
static void ts_co_enter(ts_co *to) {
    ts_worker *w = ts_worker_get();
    ts_co *from = w->current;
    if (!to->sp && !ts_co_give_stack(w, to)) { /* without one it can't wait */
        to->fn(to->arg);
        free(to);
        return;
    }
    to->resumer = from;
    w->current = to;
    ts_co_jump(from, to);
    w->current = from;
    if (to->done) {
#ifdef TS_CO_ARP
        free(to->arp);
        to->arp = 0;
        to->arp_len = to->arp_cap = 0;
#endif
#ifdef TS_CO_TSAN
        __tsan_destroy_fiber(to->fiber);
#endif
        if (w->nspare < 64) {
            to->next = w->spare;
            w->spare = to;
            w->nspare++;
        } else {
            munmap(to->stack, to->size);
            free(to);
        }
    }
}

/* Makes `co`, one of this thread's, ready to run. The thread's own stack is
   not queued: it runs the scheduler and looks at its flag. */
static void ts_co_push(ts_worker *w, ts_co *co) {
    co->parked = 0;
    if (co == &w->top) return;
    co->next = 0;
    if (w->tail) w->tail->next = co; else w->head = co;
    w->tail = co;
}

#ifdef TS_PARALLEL
extern __thread int ts_par_held; /* `crate::parallel` */
#else
static int ts_par_held; /* mutexes held; nobody else wants them */
void ts_par_mutex_lock(int64_t *lock) { (void)lock; ts_par_held++; }
void ts_par_mutex_unlock(int64_t *lock) { (void)lock; ts_par_held--; }
#endif

/* Starts `fn(arg)` as a task on this thread. As in Swift, its caller goes on
   first: it runs when that one waits or finishes, or, if it is to start
   `now`, at once until it finishes or first waits. */
static void ts_co_begin(ts_co_fn fn, int64_t arg, int now) {
    ts_worker *w = ts_worker_get();
    ts_co *co = calloc(1, sizeof(ts_co));
    if (!co) abort();
    co->owner = w;
    co->fn = fn;
    co->arg = arg;
    /* (Inside `Mutex.withLock`, it may want the same lock.) */
    if (now && !ts_par_held) ts_co_enter(co); else ts_co_push(w, co);
}

static void *ts_co_grow(void *p, int64_t n, int64_t *cap, size_t size) {
    if (n < *cap) return p;
    *cap = *cap ? *cap * 2 : 16;
    p = realloc(p, (size_t)*cap * size);
    if (!p) abort();
    return p;
}

static int64_t ts_co_now(void) {
    struct timespec t;
    clock_gettime(CLOCK_MONOTONIC, &t);
    return (int64_t)t.tv_sec * 1000000000 + t.tv_nsec;
}

static int ts_co_before(ts_co_timer a, ts_co_timer b) {
    return a.at != b.at ? a.at < b.at : a.seq < b.seq;
}

static void ts_co_add_timer(ts_worker *w, int64_t at, ts_co *co) {
    w->timers = ts_co_grow(w->timers, w->ntimers, &w->captimers, sizeof *w->timers);
    ts_co_timer t = { at, w->seq++, co };
    int64_t i = w->ntimers++;
    while (i > 0 && ts_co_before(t, w->timers[(i - 1) / 2])) {
        w->timers[i] = w->timers[(i - 1) / 2];
        i = (i - 1) / 2;
    }
    w->timers[i] = t;
}

/* Takes the first timer of `w` (or the one at `i`) away. */
static void ts_co_drop_timer(ts_worker *w, int64_t i) {
    ts_co_timer t = w->timers[--w->ntimers];
    if (i == w->ntimers) return;
    int64_t k;
    while ((k = 2 * i + 1) < w->ntimers) {
        if (k + 1 < w->ntimers && ts_co_before(w->timers[k + 1], w->timers[k])) k++;
        if (!ts_co_before(w->timers[k], t)) break;
        w->timers[i] = w->timers[k];
        i = k;
    }
    while (i > 0 && ts_co_before(t, w->timers[(i - 1) / 2])) {
        w->timers[i] = w->timers[(i - 1) / 2];
        i = (i - 1) / 2;
    }
    w->timers[i] = t;
}

/* Whether `co` was still parked on its key, on which it no longer is. */
static int ts_co_unpark(ts_co *co) {
    int64_t key = co->key;
    ts_co_lock(key);
    struct ts_bucket *b = ts_co_bucket(key);
    ts_co *before = 0, *c = b->head;
    while (c && c != co) before = c, c = c->next;
    if (c) {
        if (before) before->next = co->next; else b->head = co->next;
        if (b->tail == co) b->tail = before;
        co->next = 0;
    }
    ts_co_unlock(key);
    return c != 0;
}

/* Wakes the sleepers whose time has come; how long until the next one, in
   nanoseconds (-1 without any). */
static int64_t ts_co_fire_timers(ts_worker *w) {
    if (w->ntimers == 0) return -1;
    int64_t now = ts_co_now();
    while (w->ntimers > 0 && w->timers[0].at <= now) {
        ts_co *co = w->timers[0].co;
        ts_co_drop_timer(w, 0);
        /* (One that was woken is on its way already.) */
        if (!co->timed || ts_co_unpark(co)) ts_co_push(w, co);
    }
    return w->ntimers ? w->timers[0].at - now : -1;
}

/* Makes the tasks whose descriptors are ready ready to run, waiting up to
   `timeout` milliseconds for one (forever if negative). `fds` has one more
   entry than `waiting`: the wake pipe (or -1, which `poll` skips). */
static void ts_co_poll(ts_worker *w, int timeout) {
#ifdef TS_PARALLEL
    w->fds[0] = (struct pollfd){ w->pipe[0], POLLIN, 0 };
#else
    w->fds[0] = (struct pollfd){ -1, 0, 0 };
#endif
    if (poll(w->fds, (nfds_t)(w->nwaiting + 1), timeout) <= 0) return;
#ifdef TS_PARALLEL
    if (w->fds[0].revents) {
        char b[64];
        (void)!read(w->pipe[0], b, sizeof b);
    }
#endif
    int64_t k = 0;
    for (int64_t i = 0; i < w->nwaiting; i++) {
        if (w->fds[i + 1].revents) {
            /* Else it was closed just now, which woke the task. */
            ts_fd_wait *f = w->waiting[i];
            int state = TS_FD_WAITING;
            if (__atomic_compare_exchange_n(&f->state, &state, TS_FD_READY, 0, __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST))
                ts_co_push(w, f->co);
        } else {
            w->waiting[k] = w->waiting[i];
            w->fds[1 + k++] = w->fds[i + 1];
        }
    }
    w->nwaiting = k;
}

static int ts_co_ms(int64_t left) {
    int64_t ms = left < 0 ? -1 : left / 1000000 + 1;
    return ms > 1000000 ? 1000000 : (int)ms;
}

#ifdef TS_PARALLEL
/* ---- threads ----

   Tasks that may run anywhere are jobs until a worker thread starts them.
   A worker takes the newest job it made itself, else the oldest one of the
   shared queue, else steals another worker's oldest. The main thread runs
   only tasks started on it. A worker with as many jobs in its queue
   as there are workers starts the next tasks it makes itself, at once. */


static pthread_mutex_t ts_par_sched = PTHREAD_MUTEX_INITIALIZER;
static ts_worker **ts_par_workers; /* the worker threads */
static int ts_par_nworkers;
static int ts_par_running;         /* threads that are not idle, with the main one */
static ts_worker *ts_par_idle;     /* idle worker threads */
static int ts_par_nidle;           /* how many (atomic) */
static ts_worker ts_par_shared = { .lock = PTHREAD_MUTEX_INITIALIZER }; /* its jobs only */
static int64_t ts_par_njobs;       /* in all queues (atomic) */
static int ts_par_spinning;        /* threads about to go idle that still look for jobs (atomic) */
static int ts_par_external;        /* idle threads that a time or a descriptor will wake */
static int ts_par_dead;            /* nothing is left that could wake the main thread */

#ifndef TS_CO_ARP
void ts_par_attach(void); /* `crate::parallel` */
#endif

/* Ends the wait of idle thread `w`; ts_par_sched is held. */
static void ts_par_nudge(ts_worker *w) {
    if (w->nudged) return;
    w->nudged = 1;
    ts_par_running++;
    if (w->external) ts_par_external--;
    w->external = 0;
    if (w->idle == 2) (void)!write(w->pipe[1], "", 1);
    else pthread_cond_signal(&w->wake);
    if (w != &ts_main_worker) {
        ts_worker **p = &ts_par_idle;
        while (*p != w) p = &(*p)->next_idle;
        *p = w->next_idle;
        __atomic_sub_fetch(&ts_par_nidle, 1, __ATOMIC_SEQ_CST);
    }
}

/* Makes `co`, which may be another thread's, ready to run. */
static void ts_co_ready(ts_co *co) {
    ts_worker *me = ts_worker_get(), *w = co->owner;
    if (w == me) {
        ts_co_push(w, co);
        return;
    }
    ts_co *head = __atomic_load_n(&w->inbox, __ATOMIC_RELAXED);
    do co->next = head;
    while (!__atomic_compare_exchange_n(&w->inbox, &head, co, 0, __ATOMIC_SEQ_CST, __ATOMIC_RELAXED));
    if (__atomic_load_n(&w->idle, __ATOMIC_SEQ_CST)) {
        pthread_mutex_lock(&ts_par_sched);
        if (w->idle) ts_par_nudge(w);
        pthread_mutex_unlock(&ts_par_sched);
    }
}

static void ts_par_read_inbox(ts_worker *w) {
    if (!__atomic_load_n(&w->inbox, __ATOMIC_RELAXED)) return;
    ts_co *co = __atomic_exchange_n(&w->inbox, 0, __ATOMIC_ACQUIRE), *order = 0;
    while (co) { /* oldest first */
        ts_co *next = co->next;
        co->next = order;
        order = co;
        co = next;
    }
    while (order) {
        ts_co *next = order->next;
        ts_co_push(w, order);
        order = next;
    }
}

/* Takes a job from the queue of `w`: its newest, or its oldest. */
static ts_job *ts_par_take(ts_worker *w, int newest) {
    if (!__atomic_load_n(&w->newest, __ATOMIC_RELAXED)) return 0;
    pthread_mutex_lock(&w->lock);
    ts_job *j = newest ? w->newest : w->oldest;
    if (j) {
        ts_job *newer = j->newer, *older = j->older;
        if (older) older->newer = newer; else w->oldest = newer;
        __atomic_store_n(&w->njobs, w->njobs - 1, __ATOMIC_RELAXED);
        if (newer) newer->older = older; else __atomic_store_n(&w->newest, older, __ATOMIC_RELAXED);
    }
    pthread_mutex_unlock(&w->lock);
    if (j) __atomic_sub_fetch(&ts_par_njobs, 1, __ATOMIC_SEQ_CST);
    return j;
}

static ts_job *ts_par_find(ts_worker *w) {
    if (__atomic_load_n(&ts_par_njobs, __ATOMIC_SEQ_CST) == 0) return 0;
    /* Now and then the shared queue goes first, so that it isn't starved. */
    ts_job *j = ++w->turn % 64 == 0 ? ts_par_take(&ts_par_shared, 0) : 0;
    if (!j) j = ts_par_take(w, 1);
    if (!j) j = ts_par_take(&ts_par_shared, 0);
    for (int i = 0; !j && i < ts_par_nworkers; i++) {
        ts_worker *v = ts_par_workers[(w->turn + (unsigned)i) % (unsigned)ts_par_nworkers];
        if (v != w) j = ts_par_take(v, 0);
    }
    return j;
}

/* Wakes an idle worker for a job that has been queued, unless one that is
   still awake will see it. */
static void ts_par_call(void) {
    if (!__atomic_load_n(&ts_par_nidle, __ATOMIC_SEQ_CST) || __atomic_load_n(&ts_par_spinning, __ATOMIC_SEQ_CST)) return;
    pthread_mutex_lock(&ts_par_sched);
    if (ts_par_idle) ts_par_nudge(ts_par_idle);
    pthread_mutex_unlock(&ts_par_sched);
}

/* Looks for work for a few microseconds more, since going idle and being
   woken takes longer than many tasks do. Only half of the threads do so at
   a time. Whoever finds a job calls the next worker if there are more. */
static ts_job *ts_par_spin(ts_worker *w) {
    if (w->ntimers || w->nwaiting) return 0;
    ts_job *j = 0;
    if (__atomic_add_fetch(&ts_par_spinning, 1, __ATOMIC_SEQ_CST) * 2 <= ts_par_nworkers + 1) {
        for (int i = 0; i < 2000 && !j; i++) {
            if (__atomic_load_n(&w->inbox, __ATOMIC_RELAXED)) break;
            if (__atomic_load_n(&ts_par_njobs, __ATOMIC_RELAXED)) j = ts_par_find(w);
#if defined(__x86_64__)
            __builtin_ia32_pause();
#elif defined(__aarch64__)
            __asm__ volatile("yield");
#endif
        }
    }
    __atomic_sub_fetch(&ts_par_spinning, 1, __ATOMIC_SEQ_CST);
    if (j && __atomic_load_n(&ts_par_njobs, __ATOMIC_SEQ_CST)) ts_par_call();
    return j;
}

/* Waits until there may be something to do: a task woken by another
   thread, one of this thread's sleepers or descriptors, or a job. Returns 0
   if nothing can come (only to the main thread). */
static int ts_par_wait(ts_worker *w) {
    int worker = w != &ts_main_worker;
    int64_t left = ts_co_fire_timers(w);
    if (w->head || (!worker && !w->top.parked)) return 1;
    if (w->nwaiting && w->pipe[0] < 0 && pipe(w->pipe) != 0) abort();
    pthread_mutex_lock(&ts_par_sched);
    w->nudged = 0;
    __atomic_store_n(&w->idle, w->nwaiting ? 2 : 1, __ATOMIC_SEQ_CST);
    if (worker) {
        w->next_idle = ts_par_idle;
        ts_par_idle = w;
        __atomic_add_fetch(&ts_par_nidle, 1, __ATOMIC_SEQ_CST);
    }
    ts_par_running--;
    w->external = w->ntimers || w->nwaiting;
    ts_par_external += w->external;
    /* Whoever adds work after this sees that this thread is idle. */
    if (__atomic_load_n(&w->inbox, __ATOMIC_SEQ_CST) ||
        (worker && __atomic_load_n(&ts_par_njobs, __ATOMIC_SEQ_CST))) {
        ts_par_nudge(w);
    } else if (ts_par_running == 0 && ts_par_external == 0 &&
               __atomic_load_n(&ts_par_njobs, __ATOMIC_SEQ_CST) == 0 &&
               !__atomic_load_n(&ts_main_worker.inbox, __ATOMIC_SEQ_CST) && ts_main_worker.idle) {
        /* Every thread waits for another one. */
        int inboxes = 0;
        for (int i = 0; i < ts_par_nworkers; i++)
            inboxes |= __atomic_load_n(&ts_par_workers[i]->inbox, __ATOMIC_SEQ_CST) != 0;
        if (!inboxes) {
            ts_par_dead = 1;
            ts_par_nudge(&ts_main_worker);
        }
    }
    if (w->idle == 2) {
        int ms = w->nudged ? 0 : ts_co_ms(left);
        pthread_mutex_unlock(&ts_par_sched);
        ts_co_poll(w, ms);
        pthread_mutex_lock(&ts_par_sched);
    } else if (left >= 0) {
        struct timespec t;
        clock_gettime(CLOCK_REALTIME, &t);
        if (left > (int64_t)1000000000 * 3600) left = (int64_t)1000000000 * 3600;
        t.tv_sec += (time_t)(left / 1000000000);
        t.tv_nsec += (long)(left % 1000000000);
        if (t.tv_nsec >= 1000000000) t.tv_nsec -= 1000000000, t.tv_sec++;
        while (!w->nudged && pthread_cond_timedwait(&w->wake, &ts_par_sched, &t) == 0) {}
    } else {
        while (!w->nudged) pthread_cond_wait(&w->wake, &ts_par_sched);
    }
    if (!w->nudged) ts_par_nudge(w); /* its own time or descriptor */
    __atomic_store_n(&w->idle, 0, __ATOMIC_SEQ_CST);
    int dead = !worker && ts_par_dead;
    ts_par_dead = worker ? ts_par_dead : 0;
    pthread_mutex_unlock(&ts_par_sched);
    return !dead;
}

static void *ts_par_thread(void *arg) {
    ts_worker *w = arg;
    ts_this_worker = w;
#ifndef TS_CO_ARP
    ts_par_attach();
#endif
    for (;;) {
        ts_par_read_inbox(w);
        if (w->ntimers) ts_co_fire_timers(w);
        if (w->nwaiting && ++w->turn % 32 == 0) ts_co_poll(w, 0);
        ts_co *co = w->head;
        ts_job *j = !co || w->yielded ? ts_par_find(w) : 0;
        w->yielded = 0;
        if (!j && !co) j = ts_par_spin(w);
        if (j) {
            ts_job job = *j;
            free(j);
            ts_co_begin(job.fn, job.arg, 1);
        } else if (co) {
            w->head = co->next;
            if (!w->head) w->tail = 0;
            ts_co_enter(co);
        } else if (!__atomic_load_n(&w->inbox, __ATOMIC_RELAXED)) {
            ts_par_wait(w);
        }
    }
    return 0;
}

#ifdef TS_DEBUG_ARC
/* Before live objects are counted at exit: a worker may still be letting go
   of a task that has already given its result. */
static void ts_par_settle(void) {
    for (int i = 0; i < 5000; i++) {
        pthread_mutex_lock(&ts_par_sched);
        int busy = ts_par_running > 1;
        pthread_mutex_unlock(&ts_par_sched);
        if (!busy) return;
        struct timespec t = { 0, 1000000 };
        nanosleep(&t, 0);
    }
}
#endif

/* One worker thread per core (or $TINYSWIFT_THREADS). */
static void ts_par_init(void) {
#ifdef TS_DEBUG_ARC
    atexit(ts_par_settle);
#endif
    long n = sysconf(_SC_NPROCESSORS_ONLN);
    const char *env = getenv("TINYSWIFT_THREADS");
    if (env && atoi(env) > 0) n = atoi(env);
    if (n < 1) n = 1;
    if (n > 256) n = 256;
    ts_par_workers = calloc((size_t)n, sizeof *ts_par_workers);
    for (int i = 0; i < n; i++) {
        ts_worker *w = calloc(1, sizeof *w);
        pthread_mutex_init(&w->lock, 0);
        pthread_cond_init(&w->wake, 0);
        w->pipe[0] = w->pipe[1] = -1;
        w->current = &w->top;
        w->top.owner = w;
        w->turn = (unsigned)i;
        ts_par_workers[i] = w;
    }
    ts_par_nworkers = (int)n;
    ts_par_running = (int)n + 1;
    /* As much stack as the main thread has: some systems give new threads
       far less (128 KB with musl, 512 KB on macOS). */
    pthread_attr_t attr;
    pthread_attr_init(&attr);
    pthread_attr_setstacksize(&attr, (size_t)8 << 20);
    for (int i = 0; i < n; i++) {
        pthread_t t;
        if (pthread_create(&t, &attr, ts_par_thread, ts_par_workers[i]) != 0) {
            static const char msg[] = "Fatal error: cannot start a thread\n";
            (void)!write(2, msg, sizeof msg - 1);
            abort();
        }
        pthread_detach(t);
    }
}

void ts_co_spawn(int64_t fn, int64_t arg, int64_t parallel, int64_t busy) {
    if (!parallel) {
        (void)busy;
        ts_co_begin((ts_co_fn)(intptr_t)fn, arg, 0);
        return;
    }
    static pthread_once_t once = PTHREAD_ONCE_INIT;
    pthread_once(&once, ts_par_init);
    ts_worker *me = ts_worker_get(), *w = me == &ts_main_worker ? &ts_par_shared : me;
    /* With plenty for the others to steal, starting it here and now saves
       the queueing. */
    if (w == me && __atomic_load_n(&w->njobs, __ATOMIC_RELAXED) >= ts_par_nworkers) {
        ts_co_begin((ts_co_fn)(intptr_t)fn, arg, 1);
        return;
    }
    ts_job *j = malloc(sizeof *j);
    if (!j) abort();
    j->fn = (ts_co_fn)(intptr_t)fn;
    j->arg = arg;
    j->newer = 0;
    __atomic_add_fetch(&ts_par_njobs, 1, __ATOMIC_SEQ_CST);
    pthread_mutex_lock(&w->lock);
    j->older = w->newest;
    if (w->newest) w->newest->newer = j; else w->oldest = j;
    __atomic_store_n(&w->njobs, w->njobs + 1, __ATOMIC_RELAXED);
    __atomic_store_n(&w->newest, j, __ATOMIC_RELAXED);
    pthread_mutex_unlock(&w->lock);
    ts_par_call();
}
#else
#define ts_co_ready(co) ts_co_push(&ts_main_worker, co)
void ts_co_spawn(int64_t fn, int64_t arg, int64_t parallel, int64_t busy) {
    (void)parallel; (void)busy;
    ts_co_begin((ts_co_fn)(intptr_t)fn, arg, 0);
}
#endif

/* Outside any task: runs the next ready task. Without one, and if `block`,
   waits for a descriptor, a sleeper or another thread. Returns 0 when there
   is nothing to run or wait for. */
static int ts_co_run_next(ts_worker *w, int block) {
#ifdef TS_PARALLEL
    ts_par_read_inbox(w);
#endif
    int64_t left = ts_co_fire_timers(w);
    /* With tasks ready, look at the descriptors only now and then. */
    if (w->nwaiting && (!w->head || ++w->turn % 32 == 0)) ts_co_poll(w, 0);
    if (!w->top.parked && block) return 1; /* woken just now */
    if (!w->head) {
#ifdef TS_PARALLEL
        if (block && ts_par_nworkers) return ts_par_wait(w);
#endif
        if (!w->nwaiting && !w->ntimers) return 0;
        if (!block) return 1;
        if (w->nwaiting) {
            ts_co_poll(w, ts_co_ms(left));
        } else if (left > 0) {
            struct timespec t = { (time_t)(left / 1000000000), (long)(left % 1000000000) };
            nanosleep(&t, 0);
        }
        return 1;
    }
    ts_co *co = w->head;
    w->head = co->next;
    if (!w->head) w->tail = 0;
    ts_co_enter(co);
    return 1;
}

/* ---- actors ----

   With threads, an actor has a lock word: 0 free, 1 held, 2 held with tasks
   parked on it. A task holds the lock of the actor whose method it runs,
   one at a time, and not while it is suspended. */
#ifdef TS_PARALLEL
static int64_t ts_co_block(int64_t key);

static void ts_actor_acquire(int64_t *lock) {
    int64_t unlocked = 0;
    if (__atomic_compare_exchange_n(lock, &unlocked, 1, 0, __ATOMIC_ACQUIRE, __ATOMIC_RELAXED)) return;
    int64_t key = (int64_t)(intptr_t)lock;
    ts_co_lock(key);
    while (__atomic_exchange_n(lock, 2, __ATOMIC_ACQUIRE) != 0) {
        if (!ts_co_block(key)) abort();
    }
    ts_co_unlock(key);
}

static void ts_actor_release(int64_t *lock) {
    if (__atomic_exchange_n(lock, 0, __ATOMIC_RELEASE) != 2) return;
    /* Wakes the first task that waits for it. */
    int64_t key = (int64_t)(intptr_t)lock;
    struct ts_bucket *b = ts_co_bucket(key);
    pthread_mutex_lock(&b->lock);
    ts_co *prev = 0, *co = b->head;
    while (co && co->key != key) prev = co, co = co->next;
    if (co) {
        if (prev) prev->next = co->next; else b->head = co->next;
        if (b->tail == co) b->tail = prev;
        ts_co_ready(co);
    }
    pthread_mutex_unlock(&b->lock);
}

/* Moves the running task to the actor with `lock`; returns the lock of the
   actor it was on (0 if none), for `ts_co_actor_leave`. */
int64_t ts_co_actor_enter(int64_t *lock) {
    ts_co *co = ts_worker_get()->current;
    int64_t *old = co->actor;
    if (old == lock) return (int64_t)(intptr_t)old;
    if (old) ts_actor_release(old);
    co->actor = 0;
    ts_actor_acquire(lock);
    co->actor = lock;
    return (int64_t)(intptr_t)old;
}

void ts_co_actor_leave(int64_t *lock, int64_t before) {
    int64_t *old = (int64_t *)(intptr_t)before;
    if (old == lock) return;
    ts_co *co = ts_worker_get()->current;
    ts_actor_release(lock);
    co->actor = 0;
    if (old) {
        ts_actor_acquire(old);
        co->actor = old;
    }
}
#endif

/* Leaves the running task, which has been parked or made ready. Outside
   any task, runs the others until it is woken; 0 if nothing can. */
static int ts_co_leave(ts_worker *w) {
    ts_co *co = w->current;
    if (co != &w->top) {
        ts_co_jump(co, co->resumer);
        return 1;
    }
    while (co->parked) {
        if (!ts_co_run_next(w, 1)) return 0;
    }
    return 1;
}

/* `ts_co_leave`, off the actor the task is on. */
static int ts_co_suspend(ts_worker *w) {
#ifdef TS_PARALLEL
    ts_co *co = w->current;
    int64_t *actor = co->actor;
    if (actor) {
        co->actor = 0;
        ts_actor_release(actor);
        int r = ts_co_leave(w);
        ts_actor_acquire(actor);
        co->actor = actor;
        return r;
    }
#endif
    return ts_co_leave(w);
}

int64_t ts_co_yield(void) {
    ts_worker *w = ts_worker_get();
    if (w->current == &w->top) { /* after all that are ready by now */
        int64_t n = 0;
        for (ts_co *co = w->head; co; co = co->next) n++;
        int64_t r = ts_co_run_next(w, 0);
        while (--n > 0) ts_co_run_next(w, 0);
        return r;
    }
    ts_co_push(w, w->current);
#ifdef TS_PARALLEL
    w->yielded = 1;
#endif
    return ts_co_suspend(w);
}

int64_t ts_co_run(void) {
    ts_worker *w = ts_worker_get();
    if (w->current != &w->top) return ts_co_yield();
    w->top.parked = 1; /* so that it blocks */
    int r = ts_co_run_next(w, 1);
    w->top.parked = 0;
    return r;
}

/* Adds the running task to those parked on `key`, whose lock is held. */
static void ts_co_enqueue(ts_worker *w, int64_t key) {
    ts_co *co = w->current;
    struct ts_bucket *b = ts_co_bucket(key);
    co->key = key;
    co->parked = 1;
    co->next = 0;
    if (b->tail) b->tail->next = co; else b->head = co;
    b->tail = co;
}

#ifdef TS_PARALLEL
/* Parks the running task on `key`, for the lock of an actor. */
static int64_t ts_co_block(int64_t key) {
    ts_worker *w = ts_worker_get();
    ts_co_enqueue(w, key);
    ts_co_unlock(key);
    int r = ts_co_leave(w);
    ts_co_lock(key);
    return r;
}
#endif

int64_t ts_co_park(int64_t key) {
    ts_worker *w = ts_worker_get();
    ts_co_enqueue(w, key);
    ts_co_unlock(key);
    int r = ts_co_suspend(w);
    ts_co_lock(key);
    return r;
}

int64_t ts_co_park_for(int64_t key, int64_t ns) {
    ts_worker *w = ts_worker_get();
    ts_co *co = w->current;
    int64_t now = ts_co_now();
    ts_co_enqueue(w, key);
    co->timed = 1;
    ts_co_add_timer(w, ns > INT64_MAX - now ? INT64_MAX : now + ns, co);
    ts_co_unlock(key);
    ts_co_suspend(w);
    co->timed = 0;
    for (int64_t i = 0; i < w->ntimers; i++) {
        if (w->timers[i].co == co) {
            ts_co_drop_timer(w, i);
            break;
        }
    }
    ts_co_lock(key);
    return 1;
}

int64_t ts_co_current(void) {
    ts_worker *w = ts_worker_get();
    return w->current == &w->top ? 0 : w->current->arg;
}

void ts_co_wake(int64_t key) {
    struct ts_bucket *b = ts_co_bucket(key);
    ts_co *co = b->head;
    b->head = b->tail = 0;
    while (co) {
        ts_co *next = co->next;
        if (co->key == key) {
            ts_co_ready(co);
        } else {
            co->next = 0;
            if (b->tail) b->tail->next = co; else b->head = co;
            b->tail = co;
        }
        co = next;
    }
}

int64_t ts_co_sleep(int64_t ns) {
    if (ns <= 0) {
        ts_co_yield();
        return 1;
    }
    ts_worker *w = ts_worker_get();
    int64_t now = ts_co_now();
    w->current->parked = 1;
    ts_co_add_timer(w, ns > INT64_MAX - now ? INT64_MAX : now + ns, w->current);
    ts_co_suspend(w);
    return 1;
}

int64_t ts_co_wait_fd(int64_t fd, int64_t events) {
    struct pollfd p = { (int)fd, (short)events, 0 };
    if (poll(&p, 1, 0) > 0) return 1;
    ts_worker *w = ts_worker_get();
    struct ts_bucket *b = ts_co_bucket(fd);
    ts_fd_wait f = { w->current, fd, TS_FD_WAITING, 0 };
    ts_co_lock(fd);
    f.next = b->fds;
    b->fds = &f;
    ts_co_unlock(fd);
    int state;
    do {
        int64_t cap = w->capwaiting;
        w->waiting = ts_co_grow(w->waiting, w->nwaiting + 1, &cap, sizeof *w->waiting);
        w->fds = ts_co_grow(w->fds, w->nwaiting + 1, &w->capwaiting, sizeof *w->fds);
        w->current->parked = 1;
        w->waiting[w->nwaiting] = &f;
        w->fds[++w->nwaiting] = p;
        ts_co_suspend(w);
        /* Checks again after waiting: of several tasks woken for the same
           connection or data, only the first gets it, and the call the
           others would go on to make would hold up every task. */
        state = TS_FD_READY;
    } while (__atomic_load_n(&f.state, __ATOMIC_SEQ_CST) == TS_FD_READY && poll(&p, 1, 0) <= 0 &&
             __atomic_compare_exchange_n(&f.state, &state, TS_FD_WAITING, 0, __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST));
    ts_co_lock(fd);
    ts_fd_wait **at = &b->fds;
    while (*at != &f) at = &(*at)->next;
    *at = f.next;
    ts_co_unlock(fd);
    if (f.state != TS_FD_CLOSED) return 1;
    /* `ts_co_poll` may not have seen it. */
    for (int64_t i = 0; i < w->nwaiting; i++) {
        if (w->waiting[i] != &f) continue;
        w->waiting[i] = w->waiting[--w->nwaiting];
        w->fds[i + 1] = w->fds[w->nwaiting + 1];
        break;
    }
    return 0;
}

void ts_co_unwait_fd(int64_t fd) {
    ts_co_lock(fd);
    for (ts_fd_wait *f = ts_co_bucket(fd)->fds; f; f = f->next) {
        if (f->fd == fd && __atomic_exchange_n(&f->state, TS_FD_CLOSED, __ATOMIC_SEQ_CST) == TS_FD_WAITING)
            ts_co_ready(f->co);
    }
    ts_co_unlock(fd);
}
#else
/* No stack switching here: a task runs to completion when it starts. */
static int64_t ts_co_running;
void ts_co_spawn(int64_t fn, int64_t arg, int64_t parallel, int64_t busy) {
    (void)parallel; (void)busy;
    int64_t before = ts_co_running;
    ts_co_running = arg;
    ((ts_co_fn)(intptr_t)fn)(arg);
    ts_co_running = before;
}
int64_t ts_co_current(void) { return ts_co_running; }
int64_t ts_co_park_for(int64_t key, int64_t ns) { (void)key; (void)ns; return 0; }
int64_t ts_co_yield(void) { return 0; }
int64_t ts_co_run(void) { return 0; }
void ts_co_lock(int64_t key) { (void)key; }
#ifndef TS_PARALLEL
void ts_par_mutex_lock(int64_t *lock) { (void)lock; }
void ts_par_mutex_unlock(int64_t *lock) { (void)lock; }
#endif
void ts_co_unlock(int64_t key) { (void)key; }
int64_t ts_co_actor_enter(int64_t *lock) { (void)lock; return 0; }
void ts_co_actor_leave(int64_t *lock, int64_t before) { (void)lock; (void)before; }
int64_t ts_co_park(int64_t key) { (void)key; return 0; }
void ts_co_wake(int64_t key) { (void)key; }
int64_t ts_co_sleep(int64_t ns) { (void)ns; return 0; }
int64_t ts_co_wait_fd(int64_t fd, int64_t events) { (void)fd; (void)events; return 1; }
void ts_co_unwait_fd(int64_t fd) { (void)fd; }
#endif
"#;

/// The runtime functions the library calls with the object they are about.
pub const KEYED: [(&str, &str); 4] = [
    ("__tsCoLock", "ts_co_lock"),
    ("__tsCoUnlock", "ts_co_unlock"),
    ("__tsCoPark", "ts_co_park"),
    ("__tsCoWake", "ts_co_wake"),
];

/// The builtins that move the running task to an actor, whose lock it then
/// holds, and back to where it was (see `sema::parallel`).
pub const ACTOR_ENTER: &str = "__tsActorEnter";
pub const ACTOR_LEAVE: &str = "__tsActorLeave";
/// The builtins that take and release the lock of a `Mutex`, its stored
/// property `MUTEX_LOCK`.
pub const MUTEX: [(&str, &str); 2] =
    [("__tsMutexLock", "ts_par_mutex_lock"), ("__tsMutexUnlock", "ts_par_mutex_unlock")];
pub const MUTEX_LOCK: &str = "__lock";
/// The hidden stored property of an actor that is its lock.
pub const ACTOR_LOCK: &str = "$lock";

/// Whether C function `name` belongs to the runtime, which prints nothing.
pub fn is_runtime(name: &str) -> bool {
    name.starts_with("ts_co_") || name.starts_with("ts_par_")
}

/// Whether C function `name` belongs to the runtime and never waits, so
/// that native code need not write out its buffered output before calling it.
pub fn is_quiet(name: &str) -> bool {
    is_runtime(name)
        && !matches!(
            name,
            "ts_co_park" | "ts_co_park_for" | "ts_co_yield" | "ts_co_run" | "ts_co_sleep" | "ts_co_wait_fd"
        )
}
