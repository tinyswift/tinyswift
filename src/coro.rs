//! Coroutines for tasks: the C runtime that gives each task its own stack,
//! so a task can suspend (waiting for a continuation, a task's value or
//! time to pass) and let the others run. The C backend includes it in the
//! program; the native backends compile it with the program's C shims.
//!
//! `ts_co_spawn(fn, arg)` starts `fn(arg)` on a new stack and returns when
//! it finishes or first suspends. A suspended task is either ready (in the
//! ready queue), or parked: waiting for an object to be woken, for a file
//! descriptor or for a time. Whoever is outside any task (the program's top
//! level) runs the ready tasks while it waits itself.
//!
//! - `ts_co_park(key)` parks the caller until `ts_co_wake(key)`, `key` being
//!   the address of the object that will change. It returns 0 when nothing
//!   is left that could wake it (a deadlock), else 1. `ts_co_lock(key)` and
//!   `ts_co_unlock(key)` bracket the check of the condition and the change
//!   to it; `ts_co_park` is called, and returns, with the lock held. With
//!   all tasks on one thread they have nothing to do.
//! - `ts_co_yield()` lets the other ready tasks run.
//! - `ts_co_sleep(ns)` parks the caller for a time (0 if it can't).
//! - `ts_co_wait_fd(fd, events)` parks it until a file descriptor is ready
//!   (`poll` events: 1 to read, 4 to write).
//! - `ts_co_run()` runs one ready task, waiting for one if need be; 0 when
//!   no task is left that could run.
//!
//! The context switch is a few lines of assembly per architecture
//! (x86-64, AArch64, RISC-V 64). Elsewhere (bare metal, 32-bit targets)
//! a task runs to completion when it is started, as before.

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
    struct ts_co *next; /* in the ready queue or a list of parked tasks */
    int64_t key;        /* the object it is parked on */
    int parked;
    char *stack;
    size_t size;
    ts_co_fn fn;
    int64_t arg;
    int done;
#ifdef TS_CO_ARP
    void **arp; /* the C backend's autorelease pool, one per task */
    size_t arp_len, arp_cap;
#endif
} ts_co;

static ts_co ts_co_main;
static ts_co *ts_co_current = &ts_co_main;
static ts_co *ts_co_head, *ts_co_tail;
/* Tasks parked on objects, by a hash of the object's address, each list in
   the order they were parked. */
#define TS_CO_BUCKETS 256
static struct { ts_co *head, *tail; } ts_co_parked[TS_CO_BUCKETS];
/* Tasks waiting for file descriptors. */
static ts_co **ts_co_waiting;
static struct pollfd *ts_co_fds;
static int64_t ts_co_nwaiting, ts_co_capwaiting;
/* Sleeping tasks: a binary heap, the first to wake at the top. */
typedef struct {
    int64_t at, seq;
    ts_co *co;
} ts_co_timer;
static ts_co_timer *ts_co_timers;
static int64_t ts_co_ntimers, ts_co_captimers, ts_co_seq;

void ts_co_switch(void **save, void *to);

#if defined(__APPLE__)
#define TS_CO_SYM "_ts_co_switch"
#else
#define TS_CO_SYM "ts_co_switch"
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
    ts_co_switch(&from->sp, to->sp);
}

/* Switches from the running coroutine to `to`, which will return here. */
static void ts_co_enter(ts_co *to) {
    ts_co *from = ts_co_current;
    to->resumer = from;
    ts_co_current = to;
    ts_co_jump(from, to);
    ts_co_current = from;
    if (to->done) {
#ifdef TS_CO_ARP
        free(to->arp);
#endif
        munmap(to->stack, to->size);
        free(to);
    }
}

static void ts_co_start(void) {
    ts_co *co = ts_co_current;
    co->fn(co->arg);
    co->done = 1;
    ts_co_jump(co, co->resumer);
}

void ts_co_spawn(int64_t fn, int64_t arg) {
    size_t page = (size_t)sysconf(_SC_PAGESIZE);
    size_t size = 256 * 1024 + page;
    char *stack = mmap(NULL, size, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANON, -1, 0);
    if (stack == MAP_FAILED) {
        ((ts_co_fn)(intptr_t)fn)(arg);
        return;
    }
    mprotect(stack, page, PROT_NONE); /* a guard page below the stack */
    ts_co *co = calloc(1, sizeof(ts_co));
    co->stack = stack;
    co->size = size;
    co->fn = (ts_co_fn)(intptr_t)fn;
    co->arg = arg;
    uintptr_t top = ((uintptr_t)stack + size) & ~(uintptr_t)15;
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
    ts_co_enter(co);
}

static void *ts_co_grow(void *p, int64_t n, int64_t *cap, size_t size) {
    if (n < *cap) return p;
    *cap = *cap ? *cap * 2 : 16;
    p = realloc(p, (size_t)*cap * size);
    if (!p) abort();
    return p;
}

/* Makes `co` ready to run. The top level is not queued: it runs the
   scheduler and looks at its flag. */
static void ts_co_push(ts_co *co) {
    co->parked = 0;
    if (co == &ts_co_main) return;
    co->next = 0;
    if (ts_co_tail) ts_co_tail->next = co; else ts_co_head = co;
    ts_co_tail = co;
}

/* Makes the tasks whose descriptors are ready ready to run, waiting up to
   `timeout` milliseconds for one (forever if negative). */
static void ts_co_poll(int timeout) {
    if (poll(ts_co_fds, (nfds_t)ts_co_nwaiting, timeout) <= 0) return;
    int64_t k = 0;
    for (int64_t i = 0; i < ts_co_nwaiting; i++) {
        if (ts_co_fds[i].revents) {
            ts_co_push(ts_co_waiting[i]);
        } else {
            ts_co_waiting[k] = ts_co_waiting[i];
            ts_co_fds[k++] = ts_co_fds[i];
        }
    }
    ts_co_nwaiting = k;
}

static int64_t ts_co_now(void) {
    struct timespec t;
    clock_gettime(CLOCK_MONOTONIC, &t);
    return (int64_t)t.tv_sec * 1000000000 + t.tv_nsec;
}

static int ts_co_before(ts_co_timer a, ts_co_timer b) {
    return a.at != b.at ? a.at < b.at : a.seq < b.seq;
}

static void ts_co_add_timer(int64_t at, ts_co *co) {
    ts_co_timers = ts_co_grow(ts_co_timers, ts_co_ntimers, &ts_co_captimers, sizeof *ts_co_timers);
    ts_co_timer t = { at, ts_co_seq++, co };
    int64_t i = ts_co_ntimers++;
    while (i > 0 && ts_co_before(t, ts_co_timers[(i - 1) / 2])) {
        ts_co_timers[i] = ts_co_timers[(i - 1) / 2];
        i = (i - 1) / 2;
    }
    ts_co_timers[i] = t;
}

/* Wakes the sleepers whose time has come; how long until the next one, in
   nanoseconds (-1 without any). */
static int64_t ts_co_fire_timers(void) {
    if (ts_co_ntimers == 0) return -1;
    int64_t now = ts_co_now();
    while (ts_co_ntimers > 0 && ts_co_timers[0].at <= now) {
        ts_co_push(ts_co_timers[0].co);
        ts_co_timer t = ts_co_timers[--ts_co_ntimers];
        int64_t i = 0, k;
        while ((k = 2 * i + 1) < ts_co_ntimers) {
            if (k + 1 < ts_co_ntimers && ts_co_before(ts_co_timers[k + 1], ts_co_timers[k])) k++;
            if (!ts_co_before(ts_co_timers[k], t)) break;
            ts_co_timers[i] = ts_co_timers[k];
            i = k;
        }
        ts_co_timers[i] = t;
    }
    return ts_co_ntimers ? ts_co_timers[0].at - now : -1;
}

/* Outside any task: runs the next ready task. Without one, and if `block`,
   waits for a descriptor or a sleeper. Returns 0 when there is nothing to
   run or wait for. */
static int ts_co_run_next(int block) {
    static unsigned turn;
    int64_t left = ts_co_fire_timers();
    /* With tasks ready, look at the descriptors only now and then. */
    if (ts_co_nwaiting && (!ts_co_head || ++turn % 32 == 0)) ts_co_poll(0);
    if (!ts_co_main.parked && block) return 1; /* woken just now */
    if (!ts_co_head) {
        if (!ts_co_nwaiting && !ts_co_ntimers) return 0;
        if (!block) return 1;
        if (ts_co_nwaiting) {
            int64_t ms = left < 0 ? -1 : left / 1000000 + 1;
            ts_co_poll(ms > 1000000 ? 1000000 : (int)ms);
        } else if (left > 0) {
            struct timespec t = { (time_t)(left / 1000000000), (long)(left % 1000000000) };
            nanosleep(&t, 0);
        }
        return 1;
    }
    ts_co *co = ts_co_head;
    ts_co_head = co->next;
    if (!ts_co_head) ts_co_tail = 0;
    ts_co_enter(co);
    return 1;
}

/* Leaves the running task, which has been parked or made ready. Outside
   any task, runs the others until it is woken; 0 if nothing can. */
static int ts_co_leave(void) {
    ts_co *co = ts_co_current;
    if (co != &ts_co_main) {
        ts_co_jump(co, co->resumer);
        return 1;
    }
    while (co->parked) {
        if (!ts_co_run_next(1)) return 0;
    }
    return 1;
}

int64_t ts_co_yield(void) {
    if (ts_co_current == &ts_co_main) return ts_co_run_next(0);
    ts_co_push(ts_co_current);
    return ts_co_leave();
}

int64_t ts_co_run(void) {
    if (ts_co_current != &ts_co_main) return ts_co_yield();
    ts_co_main.parked = 1; /* so that it blocks */
    int r = ts_co_run_next(1);
    ts_co_main.parked = 0;
    return r;
}

static unsigned ts_co_bucket(int64_t key) {
    return (unsigned)(((uint64_t)key * 0x9E3779B97F4A7C15u) >> 56) % TS_CO_BUCKETS;
}

void ts_co_lock(int64_t key) { (void)key; }
void ts_co_unlock(int64_t key) { (void)key; }

int64_t ts_co_park(int64_t key) {
    ts_co *co = ts_co_current;
    unsigned b = ts_co_bucket(key);
    co->key = key;
    co->parked = 1;
    co->next = 0;
    if (ts_co_parked[b].tail) ts_co_parked[b].tail->next = co; else ts_co_parked[b].head = co;
    ts_co_parked[b].tail = co;
    return ts_co_leave();
}

void ts_co_wake(int64_t key) {
    unsigned b = ts_co_bucket(key);
    ts_co *co = ts_co_parked[b].head;
    ts_co_parked[b].head = ts_co_parked[b].tail = 0;
    while (co) {
        ts_co *next = co->next;
        if (co->key == key) {
            ts_co_push(co);
        } else {
            co->next = 0;
            if (ts_co_parked[b].tail) ts_co_parked[b].tail->next = co; else ts_co_parked[b].head = co;
            ts_co_parked[b].tail = co;
        }
        co = next;
    }
}

int64_t ts_co_sleep(int64_t ns) {
    if (ns <= 0) {
        ts_co_yield();
        return 1;
    }
    int64_t now = ts_co_now();
    ts_co_current->parked = 1;
    ts_co_add_timer(ns > INT64_MAX - now ? INT64_MAX : now + ns, ts_co_current);
    ts_co_leave();
    return 1;
}

void ts_co_wait_fd(int64_t fd, int64_t events) {
    struct pollfd p = { (int)fd, (short)events, 0 };
    if (poll(&p, 1, 0) > 0) return;
    int64_t cap = ts_co_capwaiting;
    ts_co_waiting = ts_co_grow(ts_co_waiting, ts_co_nwaiting, &cap, sizeof *ts_co_waiting);
    ts_co_fds = ts_co_grow(ts_co_fds, ts_co_nwaiting, &ts_co_capwaiting, sizeof *ts_co_fds);
    ts_co_current->parked = 1;
    ts_co_waiting[ts_co_nwaiting] = ts_co_current;
    ts_co_fds[ts_co_nwaiting++] = p;
    ts_co_leave();
}
#else
/* No stack switching here: a task runs to completion when it starts. */
void ts_co_spawn(int64_t fn, int64_t arg) { ((ts_co_fn)(intptr_t)fn)(arg); }
int64_t ts_co_yield(void) { return 0; }
int64_t ts_co_run(void) { return 0; }
void ts_co_lock(int64_t key) { (void)key; }
void ts_co_unlock(int64_t key) { (void)key; }
int64_t ts_co_park(int64_t key) { (void)key; return 0; }
void ts_co_wake(int64_t key) { (void)key; }
int64_t ts_co_sleep(int64_t ns) { (void)ns; return 0; }
void ts_co_wait_fd(int64_t fd, int64_t events) { (void)fd; (void)events; }
#endif
"#;

/// The runtime functions the library calls with the object they are about.
pub const KEYED: [(&str, &str); 4] = [
    ("__tsCoLock", "ts_co_lock"),
    ("__tsCoUnlock", "ts_co_unlock"),
    ("__tsCoPark", "ts_co_park"),
    ("__tsCoWake", "ts_co_wake"),
];

/// Whether C function `name` belongs to this runtime and never waits, so
/// that native code need not write out its buffered output before calling it.
pub fn is_quiet(name: &str) -> bool {
    matches!(name, "ts_co_lock" | "ts_co_unlock" | "ts_co_wake")
}
