//! The C runtime of programs that run tasks on several threads
//! (`Checked::parallel`), for the native backends (Cranelift and LLVM):
//! the parts of their runtime that threads share. The C backend uses the C
//! library instead (`malloc`, `flockfile`).
//!
//! - **Memory.** Each thread allocates from free lists and a chunk of its
//!   own (`runtime.swift`). `ts_par_refill` serves a thread that has run
//!   out: from the pool of blocks other threads gave up, or with a new
//!   chunk. `ts_par_spill` gives half of a long free list to the pool.
//! - **Output.** Each thread collects what it prints and hands it over in
//!   whole lines, so that lines from different threads don't mix.
//! - **Weak references** are read, made and cleared under one lock.
//!
//! A thread's runtime state is a block of linear memory laid out like the
//! first 16 KiB, which are the main thread's; `ts_thread_base` is its
//! address.

/// The runtime's C source.
pub const PARALLEL_C: &str = r#"
#include <pthread.h>
#include <stdint.h>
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

static int64_t *ts_par_at(char *base, int64_t p) { return (int64_t *)(base + p); }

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
    pthread_mutex_lock(&ts_par_heap);
    int64_t p;
    if (n > 1024) {
        p = ts_par_fresh(base, n);
    } else if (n >= 16 && ts_par_pool[n / 8]) {
        p = ts_par_pool[n / 8];
        ts_par_pool[n / 8] = ts_par_at(base, p)[1];
        *(int64_t *)(state + 12296 + n) = ts_par_at(base, p)[0];
        *(int64_t *)(state + 14336 + n) = TS_PAR_BATCH - 1;
        pthread_mutex_unlock(&ts_par_heap);
        memset(base + p, 0, (size_t)n);
        return p;
    } else {
        /* What is left of the old chunk (under 1 KiB) is lost. */
        p = ts_par_fresh(base, TS_PAR_CHUNK);
        chunk[0] = p + n;
        chunk[1] = p + TS_PAR_CHUNK;
    }
    pthread_mutex_unlock(&ts_par_heap);
    return p;
}

/* Moves half of the thread's free list of `n`-byte blocks to the pool. */
void ts_par_spill(int64_t *chunk, int64_t n) {
    if (n < 16) return; /* no room for the second link; never happens */
    char *state = (char *)chunk - 13368, *base = state - ts_thread_base;
    int64_t *list = (int64_t *)(state + 12296 + n);
    int64_t first = *list, last = first;
    for (int i = 1; i < TS_PAR_BATCH; i++) last = *ts_par_at(base, last);
    *list = *ts_par_at(base, last);
    *ts_par_at(base, last) = 0;
    *(int64_t *)(state + 14336 + n) -= TS_PAR_BATCH;
    pthread_mutex_lock(&ts_par_heap);
    ts_par_at(base, first)[1] = ts_par_pool[n / 8];
    ts_par_pool[n / 8] = first;
    pthread_mutex_unlock(&ts_par_heap);
}

/* Gives the calling thread runtime state of its own. `base` is where
   linear memory starts. */
void ts_par_attach(char *base) {
    pthread_mutex_lock(&ts_par_heap);
    ts_thread_base = ts_par_fresh(base, TS_PAR_STATE);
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
        ts_par_len = 0;
        if (n >= (int64_t)sizeof ts_par_buf) {
            ts_par_write(p, n);
            return;
        }
    }
    memcpy(ts_par_buf + ts_par_len, p, (size_t)n);
    ts_par_len += n;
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
    pthread_mutex_lock(&ts_par_out_lock);
    if (ts_par_line_len) ts_par_commit(ts_par_line, ts_par_line_len);
    ts_par_line_len = 0;
    ts_par_write(ts_par_buf, ts_par_len);
    ts_par_len = 0;
    pthread_mutex_unlock(&ts_par_out_lock);
}
"#;
