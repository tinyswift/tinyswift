# Benchmarks

The same five programs in tinyswift (Swift), Go and Rust, written the
straightforward way in each language. `scripts/bench.sh` builds each
program with every tinyswift backend, `go build` and `rustc -C opt-level=3`.
It times the build and the run, and prints the best of three.

| program | what it exercises |
|---|---|
| `fib` | recursive calls (`fib(40)`) |
| `sieve` | a 20-million-element `[Bool]`, loops, bounds checks |
| `nbody` | structs of `Double`s in an array, floating point (5 million steps) |
| `trees` | allocating and freeing 10 million class instances (ARC in Swift, `Rc` in Rust, GC in Go) |
| `words` | string concatenation and a dictionary with 2 million updates |

## Results

These were measured on 2026-12-25 on a 4-core Intel Xeon at 2.1 GHz under
Linux. The toolchains were tinyswift at this commit (release build), GCC 13
for the C backend, clang 18 for the LLVM backend, Go 1.24 and Rust 1.97.
Each cell gives the run time first, then the build time.

| benchmark | tinyswift (C) | tinyswift (LLVM) | tinyswift (Cranelift) | Go | Rust |
|---|---|---|---|---|---|
| fib | 0.66 s (build 0.09 s) | 0.44 s (build 0.17 s) | 0.51 s (build 0.05 s) | 0.46 s (build 0.04 s) | 0.31 s (build 0.11 s) |
| sieve | 0.18 s (build 0.12 s) | 0.16 s (build 0.23 s) | 0.25 s (build 0.06 s) | 0.13 s (build 0.04 s) | 0.13 s (build 0.13 s) |
| nbody | 1.14 s (build 0.19 s) | 0.34 s (build 0.31 s) | 0.85 s (build 0.08 s) | 0.68 s (build 0.04 s) | 0.19 s (build 0.17 s) |
| trees | 0.94 s (build 0.20 s) | 0.37 s (build 0.26 s) | 0.46 s (build 0.12 s) | 0.39 s (build 0.05 s) | 0.60 s (build 0.15 s) |
| words | 0.14 s (build 0.22 s) | 0.13 s (build 0.27 s) | 0.19 s (build 0.06 s) | 0.10 s (build 0.04 s) | 0.13 s (build 0.26 s) |

### What the numbers say

- **Build times:** Cranelift builds as fast as Go does with a warm build
  cache (about 0.05 s), and faster than `rustc`. Go's times rely on its
  build cache. tinyswift's build cache (on by default, turned off here)
  brings a rebuild of an unchanged program down to a few milliseconds.
- **Run times:** the LLVM backend is on par with Go for calls, arrays and
  dictionaries (`fib`, `sieve`, `words`), and twice as fast as Go on
  `nbody`.
- `nbody` was 0.62 s with LLVM and 1.55 s with Cranelift. Then tinyIR
  learned to drop repeated loads of globals and memory, repeated bounds
  checks and repeated copy-on-write uniqueness checks
  (`opt::forward_values`). Rust is still faster: it keeps the bodies in
  registers and vectorizes the loop.
- **Gaps:**
  - In `trees`, allocation and ARC cost about twice what Go's GC does.
    Pairing more retains with releases brought LLVM from 0.70 s to about
    0.61 s. Two changes did this: stores into fresh objects, and a borrowed
    call between a retain and a release of a value the function holds
    anyway. Values read from a `let` property of a borrowed object are no
    longer retained at all, because the object keeps them alive (`check`
    now does no reference counting). Stores that an initializer overwrites
    are also dropped. On a rerun in a noisier container, these took LLVM
    from about 0.63 s to 0.58 s. Then optional class references became
    one nullable word instead of a flag and a pointer, so a `Node` takes
    40 bytes instead of 56. That brought LLVM to about 0.37 s, on par with
    Go (the `trees` row above is from that run). The C backend does the
    same for its optional references. Arena or stack allocation
    for objects that don't escape is the next step.
  - The C backend, generated from the AST rather than tinyIR, doesn't get
    tinyIR's optimizations.

Run `scripts/bench.sh fib nbody` to measure some of them.
