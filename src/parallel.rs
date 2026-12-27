//! The C runtime of programs that run tasks on several threads
//! (`Checked::parallel`), for the native backends (Cranelift and LLVM):
//! the parts of their runtime that threads share. The C backend uses the C
//! library instead (`malloc`, `flockfile`).
//!
//! - **Memory.** Each thread allocates from free lists and a chunk of its
//!   own (`runtime.swift`). `ts_par_refill` serves a thread that has run
//!   out: from the pool of blocks other threads gave up, or with a new
//!   chunk. `ts_par_spill` shortens a long free list; what a thread frees it
//!   mostly uses again itself, and only megabytes of it go to the pool.
//! - **Output.** Each thread collects what it prints and hands it over in
//!   whole lines, so that lines from different threads don't mix.
//! - **Weak references** are read, made and cleared under one lock.
//!
//! A thread's runtime state is a block of linear memory laid out like the
//! first 16 KiB, which are the main thread's; `ts_thread_base` is its
//! address.

/// Setting each `static let` once, for all native backends. For static
/// property number `i`, `ts_par_once(i)` returns 1 to the first thread that
/// asks, which sets it and calls `ts_par_once_done(i)`; others wait. An
/// initializer that uses its own property finds it not set yet.
pub const ONCE_C: &str = r#"
#include <pthread.h>
#include <stdint.h>
static unsigned char ts_par_set[65536]; /* 1 being set, 2 set */
static pthread_mutex_t ts_par_once_lock;
static pthread_once_t ts_par_once_ready = PTHREAD_ONCE_INIT;
static void ts_par_once_init(void) {
    pthread_mutexattr_t a;
    pthread_mutexattr_init(&a);
    pthread_mutexattr_settype(&a, PTHREAD_MUTEX_RECURSIVE);
    pthread_mutex_init(&ts_par_once_lock, &a);
}
int64_t ts_par_once(int64_t i) {
    if (__atomic_load_n(&ts_par_set[i], __ATOMIC_ACQUIRE) == 2) return 0;
    pthread_once(&ts_par_once_ready, ts_par_once_init);
    pthread_mutex_lock(&ts_par_once_lock);
    if (ts_par_set[i] == 0) {
        __atomic_store_n(&ts_par_set[i], 1, __ATOMIC_RELAXED);
        return 1; /* with the lock */
    }
    pthread_mutex_unlock(&ts_par_once_lock);
    return 0;
}
void ts_par_once_done(int64_t i) {
    __atomic_store_n(&ts_par_set[i], 2, __ATOMIC_RELEASE);
    pthread_mutex_unlock(&ts_par_once_lock);
}

/* The lock of a `Mutex`: 0 free, 1 held, 2 held with threads waiting. The
   thread waits, not just the task: the function that waits isn't `async`, so
   no other task may run here meanwhile. Whoever holds the lock isn't
   suspended while it does. */
static struct { _Alignas(64) pthread_mutex_t lock; pthread_cond_t freed; } ts_par_mutexes[64] =
    { [0 ... 63] = { PTHREAD_MUTEX_INITIALIZER, PTHREAD_COND_INITIALIZER } };
#define TS_PAR_MUTEX(p) (&ts_par_mutexes[((uint64_t)(uintptr_t)(p) * 0x9E3779B97F4A7C15u) >> 58])
/* How many the thread holds; tasks it starts meanwhile wait (coro.rs). */
__thread int ts_par_held;
void ts_par_mutex_lock(int64_t *lock) {
    ts_par_held++;
    /* Look at it less and less often, for a few microseconds in all. */
    for (int pause = 1; pause <= 1024; pause *= 2) {
        int64_t unlocked = 0;
        if (__atomic_load_n(lock, __ATOMIC_RELAXED) == 0
            && __atomic_compare_exchange_n(lock, &unlocked, 1, 0, __ATOMIC_ACQUIRE, __ATOMIC_RELAXED)) return;
        for (int i = 0; i < pause; i++) {
#if defined(__x86_64__)
            __builtin_ia32_pause();
#elif defined(__aarch64__)
            __asm__ volatile("yield");
#else
            __asm__ volatile("");
#endif
        }
    }
    pthread_mutex_lock(&TS_PAR_MUTEX(lock)->lock);
    while (__atomic_exchange_n(lock, 2, __ATOMIC_ACQUIRE) != 0)
        pthread_cond_wait(&TS_PAR_MUTEX(lock)->freed, &TS_PAR_MUTEX(lock)->lock);
    pthread_mutex_unlock(&TS_PAR_MUTEX(lock)->lock);
}
void ts_par_mutex_unlock(int64_t *lock) {
    ts_par_held--;
    if (__atomic_exchange_n(lock, 0, __ATOMIC_RELEASE) != 2) return;
    pthread_mutex_lock(&TS_PAR_MUTEX(lock)->lock);
    pthread_cond_broadcast(&TS_PAR_MUTEX(lock)->freed);
    pthread_mutex_unlock(&TS_PAR_MUTEX(lock)->lock);
}

/* The next random number, for all threads: splitmix64, whose state only
   ever has a constant added to it. Never 0. */
#include <time.h>
static uint64_t ts_par_random_state;
static pthread_once_t ts_par_random_ready = PTHREAD_ONCE_INIT;
static void ts_par_random_init(void) {
    struct timespec t;
    clock_gettime(CLOCK_MONOTONIC, &t);
    ts_par_random_state = (uint64_t)t.tv_sec * 1000000000u + (uint64_t)t.tv_nsec;
}
uint64_t ts_par_random(void) {
    pthread_once(&ts_par_random_ready, ts_par_random_init);
    for (;;) {
        uint64_t z = __atomic_add_fetch(&ts_par_random_state, 0x9E3779B97F4A7C15u, __ATOMIC_RELAXED);
        z = (z ^ (z >> 30)) * 0xBF58476D1CE4E5B9u;
        z = (z ^ (z >> 27)) * 0x94D049BB133111EBu;
        z ^= z >> 31;
        if (z) return z;
    }
}
"#;
/// The most static properties a multi-threaded program can have.
pub const MAX_STATICS: usize = 65536;

/// The runtime's C source.
pub const PARALLEL_C: &str = r#"
#include <pthread.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

_Thread_local int64_t ts_thread_base;

/* ---- memory ---- */

#define TS_PAR_CLASSES 129   /* block sizes 0, 8, ..., 1024 */
#define TS_PAR_BATCH 128     /* half of a free list's limit (`_freeParallel`) */
#define TS_PAR_CHUNK (256 * 1024)
#define TS_PAR_STATE 16384   /* a thread's runtime state */
static pthread_mutex_t ts_par_heap = PTHREAD_MUTEX_INITIALIZER;
/* The pool: chains of TS_PAR_BATCH blocks, linked by their first words,
   and the chains by the second word of their first blocks. */
static int64_t ts_par_pool[TS_PAR_CLASSES];
/* The chains a thread keeps for itself, up to TS_PAR_KEEP bytes of each
   size, so that it rarely needs the pool (and its lock). */
#define TS_PAR_KEEP (8 * 1024 * 1024)
static _Thread_local struct { int64_t first; int count; } ts_par_own[TS_PAR_CLASSES];

static char *ts_par_base;    /* where linear memory starts */

static int64_t *ts_par_at(char *base, int64_t p) { return (int64_t *)(base + p); }

/* Blocks of more than 1024 bytes: size classes as in runtime.swift, four to
   each power of two. A thread keeps a few of each for itself, by bytes;
   the others are in lists all threads share. */
#define TS_PAR_LARGE 88
static int64_t ts_par_large[TS_PAR_LARGE];
static _Thread_local struct { int64_t first; int64_t bytes; } ts_par_own_large[TS_PAR_LARGE];

/* The class of `*n` bytes, rounding `*n` up to its size. */
static int ts_par_class(int64_t *n) {
    int64_t step = 256;
    int c = 0;
    while (step * 8 < *n) { step *= 2; c += 4; }
    int64_t k = (*n + step - 1) / step;
    *n = k * step;
    return c + (int)k - 5;
}

/* Fresh memory from the end of the heap, zeroed. The heap lock is held. */
static int64_t ts_par_fresh(char *base, int64_t n) {
    int64_t *top = ts_par_at(base, 12288);
    int64_t p = *top ? *top : 65536;
    if (n > ((int64_t)1 << 32) - p) {
        static const char msg[] = "Fatal error: out of memory\n";
        (void)!write(2, msg, sizeof msg - 1);
        abort();
    }
    *top = p + n;
    return p;
}

/* A block of `n` bytes for the calling thread, which has none left. `chunk`
   is where it keeps its chunk (`_chunk` in runtime.swift). */
int64_t ts_par_refill(int64_t *chunk, int64_t n) {
    char *state = (char *)chunk - 13368, *base = state - ts_thread_base;
    int64_t p = 0;
    if (n > 1024) {
        int c = ts_par_class(&n);
        p = ts_par_own_large[c].first;
        if (p) {
            ts_par_own_large[c].first = *ts_par_at(base, p);
            ts_par_own_large[c].bytes -= n;
        } else {
            pthread_mutex_lock(&ts_par_heap);
            ts_par_base = base;
            p = ts_par_large[c];
            if (p) ts_par_large[c] = *ts_par_at(base, p);
            int64_t fresh = p ? 0 : ts_par_fresh(base, n);
            pthread_mutex_unlock(&ts_par_heap);
            if (fresh) return fresh;
        }
        memset(base + p, 0, (size_t)n);
        return p;
    }
    if (n >= 16) {
        p = ts_par_own[n / 8].first;
        if (p) {
            ts_par_own[n / 8].first = ts_par_at(base, p)[1];
            ts_par_own[n / 8].count--;
        } else if (__atomic_load_n(&ts_par_pool[n / 8], __ATOMIC_RELAXED)) {
            pthread_mutex_lock(&ts_par_heap);
            p = ts_par_pool[n / 8];
            if (p) __atomic_store_n(&ts_par_pool[n / 8], ts_par_at(base, p)[1], __ATOMIC_RELAXED);
            pthread_mutex_unlock(&ts_par_heap);
        }
    }
    if (p) {
        *(int64_t *)(state + 12296 + n) = ts_par_at(base, p)[0];
        *(int64_t *)(state + 14336 + n) = TS_PAR_BATCH - 1;
        memset(base + p, 0, (size_t)n);
        return p;
    }
    pthread_mutex_lock(&ts_par_heap);
    ts_par_base = base;
    /* What is left of the old chunk (under 1 KiB) is lost. */
    p = ts_par_fresh(base, TS_PAR_CHUNK);
    chunk[0] = p + n;
    chunk[1] = p + TS_PAR_CHUNK;
    pthread_mutex_unlock(&ts_par_heap);
    return p;
}

/* Takes half of the thread's free list of `n`-byte blocks off it, as a
   chain for later or, with enough of those, for the pool. */
void ts_par_spill(int64_t *chunk, int64_t n) {
    if (n < 16) return; /* no room for the second link; never happens */
    char *state = (char *)chunk - 13368, *base = state - ts_thread_base;
    int64_t *list = (int64_t *)(state + 12296 + n);
    int64_t first = *list, last = first;
    for (int i = 1; i < TS_PAR_BATCH; i++) last = *ts_par_at(base, last);
    *list = *ts_par_at(base, last);
    *ts_par_at(base, last) = 0;
    *(int64_t *)(state + 14336 + n) -= TS_PAR_BATCH;
    ts_par_at(base, first)[1] = ts_par_own[n / 8].first;
    ts_par_own[n / 8].first = first;
    if (++ts_par_own[n / 8].count < TS_PAR_KEEP / (TS_PAR_BATCH * n)) return;
    /* The newer half goes, all at once. */
    int half = (ts_par_own[n / 8].count + 1) / 2;
    int64_t end = first;
    for (int i = 1; i < half; i++) end = ts_par_at(base, end)[1];
    ts_par_own[n / 8].first = ts_par_at(base, end)[1];
    ts_par_own[n / 8].count -= half;
    pthread_mutex_lock(&ts_par_heap);
    ts_par_at(base, end)[1] = ts_par_pool[n / 8];
    __atomic_store_n(&ts_par_pool[n / 8], first, __ATOMIC_RELAXED);
    pthread_mutex_unlock(&ts_par_heap);
}

/* Frees the block of `n` bytes, more than 1024, at `p`. */
void ts_par_free(int64_t *chunk, int64_t p, int64_t n) {
    char *base = (char *)chunk - 13368 - ts_thread_base;
    int c = ts_par_class(&n);
    if (ts_par_own_large[c].bytes + n <= TS_PAR_KEEP) {
        *ts_par_at(base, p) = ts_par_own_large[c].first;
        ts_par_own_large[c].first = p;
        ts_par_own_large[c].bytes += n;
        return;
    }
    pthread_mutex_lock(&ts_par_heap);
    *ts_par_at(base, p) = ts_par_large[c];
    ts_par_large[c] = p;
    pthread_mutex_unlock(&ts_par_heap);
}

/* Gives the calling thread runtime state of its own. The main thread has
   allocated memory before. */
void ts_par_attach(void) {
    pthread_mutex_lock(&ts_par_heap);
    ts_thread_base = ts_par_fresh(ts_par_base, TS_PAR_STATE);
    pthread_mutex_unlock(&ts_par_heap);
}

/* ---- weak references ---- */

static pthread_mutex_t ts_par_weak = PTHREAD_MUTEX_INITIALIZER;
void ts_par_weak_lock(void) { pthread_mutex_lock(&ts_par_weak); }
void ts_par_weak_unlock(void) { pthread_mutex_unlock(&ts_par_weak); }

/* ---- output ---- */

static pthread_mutex_t ts_par_out_lock = PTHREAD_MUTEX_INITIALIZER;
static char ts_par_buf[1 << 16];
static int64_t ts_par_len;
/* What this thread has printed of a line. */
static _Thread_local char *ts_par_line;
static _Thread_local int64_t ts_par_line_len, ts_par_line_cap;

static void ts_par_write(const char *p, int64_t n) {
#ifdef TS_LIBRARY /* after what the C program has printed */
    if (n > 0) fflush(stdout);
#endif
    while (n > 0) {
        ssize_t w = write(1, p, (size_t)n);
        if (w <= 0) return;
        p += w;
        n -= w;
    }
}

/* Appends to the shared buffer; its lock is held. */
static void ts_par_commit(const char *p, int64_t n) {
    if (ts_par_len + n > (int64_t)sizeof ts_par_buf) {
        ts_par_write(ts_par_buf, ts_par_len);
        __atomic_store_n(&ts_par_len, 0, __ATOMIC_RELAXED);
        if (n >= (int64_t)sizeof ts_par_buf) {
            ts_par_write(p, n);
            return;
        }
    }
    memcpy(ts_par_buf + ts_par_len, p, (size_t)n);
    __atomic_store_n(&ts_par_len, ts_par_len + n, __ATOMIC_RELAXED);
}

void ts_par_out(const char *p, int64_t n) {
    if (n <= 0) return;
    int whole = p[n - 1] == '\n';
    if (!whole || ts_par_line_len) {
        if (ts_par_line_len + n > ts_par_line_cap) {
            ts_par_line_cap = (ts_par_line_len + n) * 2;
            ts_par_line = realloc(ts_par_line, (size_t)ts_par_line_cap);
            if (!ts_par_line) abort();
        }
        memcpy(ts_par_line + ts_par_line_len, p, (size_t)n);
        ts_par_line_len += n;
        if (!whole) return;
        p = ts_par_line;
        n = ts_par_line_len;
    }
    pthread_mutex_lock(&ts_par_out_lock);
    ts_par_commit(p, n);
    pthread_mutex_unlock(&ts_par_out_lock);
    ts_par_line_len = 0;
}

/* Writes out everything printed so far, this thread's last line too. */
void ts_par_flush(void) {
    if (!ts_par_line_len && !__atomic_load_n(&ts_par_len, __ATOMIC_RELAXED)) return;
    pthread_mutex_lock(&ts_par_out_lock);
    if (ts_par_line_len) ts_par_commit(ts_par_line, ts_par_line_len);
    ts_par_line_len = 0;
    ts_par_write(ts_par_buf, ts_par_len);
    __atomic_store_n(&ts_par_len, 0, __ATOMIC_RELAXED);
    pthread_mutex_unlock(&ts_par_out_lock);
}
"#;
