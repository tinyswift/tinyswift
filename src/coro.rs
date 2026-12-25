//! Coroutines for tasks: the C runtime that gives each task its own stack,
//! so a task can suspend (waiting for a continuation, a task's value or
//! time to pass) and let the others run. The C backend includes it in the
//! program; the native backends compile it with the program's C shims.
//!
//! `ts_co_spawn(fn, arg)` starts `fn(arg)` on a new stack and returns when
//! it finishes or first suspends. `ts_co_yield()` suspends the running
//! task (to the end of the ready queue) and returns to whoever switched to
//! it; called outside any task, it runs the next ready task instead. It
//! returns how many tasks are ready, so that a wait with nothing else to
//! run can report a deadlock.
//!
//! `ts_co_wait_fd(fd, events)` waits until a file descriptor is ready
//! (`poll` events: 1 to read, 4 to write) while the other tasks run; when
//! every task waits for I/O, the scheduler blocks in `poll`.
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
    struct ts_co *next;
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
static int64_t ts_co_ready;
/* Tasks waiting for file descriptors. */
static ts_co **ts_co_waiting;
static struct pollfd *ts_co_fds;
static int64_t ts_co_nwaiting, ts_co_capwaiting;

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

static void ts_co_push(ts_co *co) {
    co->next = 0;
    if (ts_co_tail) ts_co_tail->next = co; else ts_co_head = co;
    ts_co_tail = co;
    ts_co_ready++;
}

/* Moves the tasks whose descriptors are ready to the ready queue, waiting
   up to `timeout` milliseconds for one. */
static void ts_co_poll(int timeout) {
    if (ts_co_nwaiting == 0 || poll(ts_co_fds, (nfds_t)ts_co_nwaiting, timeout) <= 0) return;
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

int64_t ts_co_yield(void) {
    if (ts_co_current != &ts_co_main) {
        ts_co *co = ts_co_current;
        ts_co_push(co);
        ts_co_jump(co, co->resumer);
        return ts_co_ready + ts_co_nwaiting + 1;
    }
    /* Only I/O waits left: block in poll (briefly, so timed waits go on). */
    ts_co_poll(ts_co_head ? 0 : 10);
    ts_co *co = ts_co_head;
    if (!co) return ts_co_nwaiting;
    ts_co_head = co->next;
    if (!ts_co_head) ts_co_tail = 0;
    ts_co_ready--;
    ts_co_enter(co);
    return ts_co_ready + ts_co_nwaiting + 1;
}

void ts_co_wait_fd(int64_t fd, int64_t events) {
    struct pollfd p = { (int)fd, (short)events, 0 };
    if (poll(&p, 1, 0) > 0) return;
    if (ts_co_current == &ts_co_main) {
        /* Outside any task: run the others until the descriptor is ready. */
        while (poll(&p, 1, 0) == 0) {
            if (ts_co_yield() == 0) {
                poll(&p, 1, -1);
                return;
            }
        }
        return;
    }
    if (ts_co_nwaiting == ts_co_capwaiting) {
        ts_co_capwaiting = ts_co_capwaiting ? ts_co_capwaiting * 2 : 16;
        ts_co_waiting = realloc(ts_co_waiting, (size_t)ts_co_capwaiting * sizeof *ts_co_waiting);
        ts_co_fds = realloc(ts_co_fds, (size_t)ts_co_capwaiting * sizeof *ts_co_fds);
    }
    ts_co *co = ts_co_current;
    ts_co_waiting[ts_co_nwaiting] = co;
    ts_co_fds[ts_co_nwaiting++] = p;
    ts_co_jump(co, co->resumer);
}
#else
/* No stack switching here: a task runs to completion when it starts. */
void ts_co_spawn(int64_t fn, int64_t arg) { ((ts_co_fn)(intptr_t)fn)(arg); }
int64_t ts_co_yield(void) { return 0; }
void ts_co_wait_fd(int64_t fd, int64_t events) { (void)fd; (void)events; }
#endif
"#;
