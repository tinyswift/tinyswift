# Benchmarks

Ten programs, each in Swift, Go and Rust. tinyswift and the official Swift
compiler get the same source. `scripts/bench.py` builds and runs them and
prints the tables below:

```sh
scripts/bench.py                 # all of them; about three minutes
scripts/bench.py fib words       # some
scripts/bench.py --runs 11 --json results.json
```

| Program | What it exercises |
|---|---|
| `hello` | starting up, and the least an executable needs |
| `fib` | recursive calls (`fib(40)`) |
| `sieve` | a 20-million-element `[Bool]`, loops, bounds checks |
| `nbody` | structs of `Double`s in an array, floating point (5 million steps) |
| `fannkuch` | swapping and shifting in small integer arrays |
| `trees` | allocating and freeing 10 million small objects |
| `sort` | the standard library's sort, 3 million records with a closure |
| `words` | string concatenation and a dictionary with 2 million updates |
| `lines` | reading a million lines from standard input, splitting, a dictionary |
| `parallel` | 64 pieces of number crunching on all CPU cores |

## How they are compared

* **The same algorithm, written the way each language does it.** Rust owns
  the trees with `Box`, tinyswift counts references and Go collects garbage.
  Go starts a goroutine per piece of work in `parallel`, tinyswift a task,
  and Rust, whose standard library has no task pool, a thread per core. Each
  uses only its standard library. If you know a better idiomatic version of
  one, please send it.
* **The same output.** The script stops if two versions print different
  things.
* **Usual release settings.** `go build`, what `cargo build --release` passes
  to `rustc`, `swiftc -O` with its standard library in the executable (the
  others have theirs there too), and `tinyswift build` with each of its three
  back ends. Nothing is tuned for the machine or with a profile.
* **Overflow checks.** tinyswift always stops at an integer overflow, as Swift
  does. Rust checks only in debug builds and Go never does, so there is a
  column for Rust with `-C overflow-checks=on` too.
* **Medians**, with the languages taking turns, so that a slow moment of the
  machine doesn't hit just one.
* **Builds from scratch.** tinyswift's build cache is off, and Go
  recompiles the program but keeps its compiled standard library.

The [Benchmarks workflow](../.github/workflows/benchmarks.yml) runs the same
script with pinned versions on a machine of GitHub's, and that is where these
numbers come from. Shared machines are noisy, so don't read much into
differences below 10%.

## Results

Measured on 2026-12-28 with tinyswift 0.1.0 before its release
([the run](https://github.com/tinyswift/tinyswift/actions/runs/52378938014)).
The best of each row is in bold.

* CPU: AMD EPYC 7763 64-Core Processor, 4 cores
* System: Linux 7.0.0-1020-azure
* C compiler: cc (Ubuntu 13.3.0-6ubuntu2~24.04.1) 13.3.0
* clang: Ubuntu clang version 18.1.3 (1ubuntu1)
* Go: go version go1.27.5 linux/amd64
* Rust: rustc 1.100.1 (20ddd0171 2026-11-25)
* Swift: Swift version 6.4.3 (swift-6.4.3-RELEASE)
* Median of 11 runs

### Run time

| | tinyswift (LLVM) | tinyswift (C) | tinyswift (Cranelift) | Swift | Go | Rust | Rust, overflow checks |
|---|---|---|---|---|---|---|---|
| `fib` | 0.53 s | 0.64 s | 0.81 s | 0.53 s | 0.60 s | **0.31 s** | 0.53 s |
| `sieve` | 0.11 s | 0.23 s | 0.30 s | 0.22 s | 0.09 s | 0.09 s | **0.08 s** |
| `nbody` | 0.35 s | 1.68 s | 0.73 s | 0.94 s | 0.42 s | **0.26 s** | **0.26 s** |
| `fannkuch` | 0.22 s | 0.51 s | 0.46 s | 0.23 s | 0.22 s | 0.21 s | **0.20 s** |
| `trees` | **0.36 s** | 0.65 s | 0.50 s | 0.55 s | **0.36 s** | 0.49 s | 0.50 s |
| `sort` | 0.23 s | 0.36 s | 0.45 s | 0.43 s | 0.63 s | **0.14 s** | **0.14 s** |
| `words` | 0.12 s | 0.17 s | 0.19 s | 0.17 s | **0.11 s** | 0.17 s | 0.16 s |
| `lines` | 0.23 s | 0.40 s | 0.34 s | 1.39 s | **0.18 s** | 0.19 s | 0.19 s |
| `parallel` | 0.82 s | 0.94 s | 0.96 s | 0.81 s | 0.93 s | **0.80 s** | **0.80 s** |

### Start and exit

| | tinyswift (LLVM) | tinyswift (C) | tinyswift (Cranelift) | Swift | Go | Rust | Rust, overflow checks |
|---|---|---|---|---|---|---|---|
| `hello` | 0.8 ms | **0.7 ms** | **0.7 ms** | 1.8 ms | 1.6 ms | 0.9 ms | 0.8 ms |

### Peak memory

| | tinyswift (LLVM) | tinyswift (C) | tinyswift (Cranelift) | Swift | Go | Rust | Rust, overflow checks |
|---|---|---|---|---|---|---|---|
| `hello` | 1.6 MB | 1.3 MB | **1.2 MB** | 6.1 MB | 1.8 MB | 1.9 MB | 1.9 MB |
| `fib` | 2.4 MB | **1.3 MB** | 1.9 MB | 6.3 MB | 1.8 MB | 1.9 MB | 1.9 MB |
| `sieve` | 21.4 MB | **20.4 MB** | 21.0 MB | 25.6 MB | 21.2 MB | 20.9 MB | 20.8 MB |
| `nbody` | 2.3 MB | **1.5 MB** | 2.4 MB | 6.6 MB | 1.8 MB | 1.9 MB | 2.0 MB |
| `fannkuch` | 2.4 MB | **1.3 MB** | 1.9 MB | 6.5 MB | 1.9 MB | 2.0 MB | 2.0 MB |
| `trees` | 22.3 MB | 33.3 MB | 21.9 MB | 30.4 MB | 19.7 MB | **17.9 MB** | 18.0 MB |
| `sort` | 71.1 MB | 79.0 MB | 70.7 MB | 74.4 MB | 155.3 MB | **47.7 MB** | 47.8 MB |
| `words` | 2.4 MB | **1.3 MB** | 2.1 MB | 7.4 MB | 7.1 MB | 2.0 MB | 2.0 MB |
| `lines` | 3.5 MB | **2.2 MB** | 3.1 MB | 8.0 MB | 7.5 MB | 2.4 MB | 2.3 MB |
| `parallel` | 2.7 MB | **1.7 MB** | 2.2 MB | 7.5 MB | 2.1 MB | 2.2 MB | 2.2 MB |

### Build time

| | tinyswift (LLVM) | tinyswift (C) | tinyswift (Cranelift) | Swift | Go | Rust | Rust, overflow checks |
|---|---|---|---|---|---|---|---|
| `hello` | 0.20 s | 0.23 s | 0.08 s | 0.31 s | 0.13 s | **0.05 s** | **0.05 s** |
| `fib` | 0.21 s | 0.25 s | 0.08 s | 0.32 s | 0.13 s | **0.05 s** | **0.05 s** |
| `sieve` | 0.35 s | 0.28 s | 0.09 s | 0.40 s | 0.16 s | **0.08 s** | **0.08 s** |
| `nbody` | 0.39 s | 0.37 s | **0.10 s** | 0.66 s | 0.16 s | 0.13 s | 0.13 s |
| `fannkuch` | 0.39 s | 0.35 s | **0.09 s** | 0.59 s | 0.15 s | 0.10 s | 0.10 s |
| `trees` | 0.34 s | 0.33 s | 0.10 s | 0.43 s | 0.17 s | **0.08 s** | **0.08 s** |
| `sort` | 0.51 s | 0.35 s | **0.10 s** | 0.86 s | 0.18 s | 0.18 s | 0.18 s |
| `words` | 0.49 s | 0.40 s | **0.10 s** | 0.62 s | 0.16 s | 0.21 s | 0.21 s |
| `lines` | 0.80 s | 0.57 s | **0.11 s** | 1.41 s | 0.17 s | 0.26 s | 0.28 s |
| `parallel` | 0.61 s | 0.71 s | 0.45 s | 0.49 s | **0.15 s** | 0.29 s | 0.30 s |

### Executable size

| | tinyswift (LLVM) | tinyswift (C) | tinyswift (Cranelift) | Swift | Go | Rust | Rust, overflow checks |
|---|---|---|---|---|---|---|---|
| `hello` | **0.02 MB** | **0.02 MB** | **0.02 MB** | 8.95 MB | 2.35 MB | 0.45 MB | 0.45 MB |
| `fib` | **0.02 MB** | **0.02 MB** | **0.02 MB** | 8.95 MB | 2.35 MB | 0.45 MB | 0.45 MB |
| `sieve` | 0.03 MB | **0.02 MB** | 0.03 MB | 8.95 MB | 2.35 MB | 0.45 MB | 0.45 MB |
| `nbody` | **0.03 MB** | **0.03 MB** | **0.03 MB** | 8.96 MB | 2.36 MB | 0.45 MB | 0.45 MB |
| `fannkuch` | **0.03 MB** | **0.03 MB** | **0.03 MB** | 8.95 MB | 2.35 MB | 0.45 MB | 0.45 MB |
| `trees` | 0.03 MB | **0.02 MB** | 0.03 MB | 8.95 MB | 2.35 MB | 0.45 MB | 0.45 MB |
| `sort` | 0.03 MB | **0.02 MB** | 0.04 MB | 8.95 MB | 2.37 MB | 0.45 MB | 0.45 MB |
| `words` | **0.03 MB** | **0.03 MB** | 0.04 MB | 8.95 MB | 2.35 MB | 0.47 MB | 0.47 MB |
| `lines` | 0.05 MB | **0.04 MB** | 0.06 MB | 8.96 MB | 2.41 MB | 0.49 MB | 0.49 MB |
| `parallel` | **0.05 MB** | **0.05 MB** | **0.05 MB** | 10.24 MB | 2.35 MB | 0.51 MB | 0.51 MB |

### What the numbers say

* **With LLVM, tinyswift is faster than Swift** on `sieve`, `nbody`, `trees`,
  `sort`, `words` and `lines`, and level with it on the other three.
* **It is in the range of Go and Rust.** It is level with Go as the fastest
  on `trees`, and close to the fastest on `words`, `fannkuch` and
  `parallel`. Rust is the fastest, or level with it, on most of the rest.
* **It is still behind on some.** Rust takes 0.6 times as long for `sort`,
  with two thirds of the memory, and for `fib`, where the difference is the
  overflow checks. `sieve` and `nbody` take 1.2 to 1.4 times as long as in
  Rust, and `lines` 1.3 times as long as in Go.
* **`nbody` keeps its bodies in a global variable,** as the Go version does.
  Swift checks accesses to those as the program runs, which costs it time.
* **The C back end, still the default, is slower than LLVM everywhere**, up
  to five times on `nbody`, so use `--backend=llvm` for a release.
* **Cranelift builds are quick,** at about 0.1 s: level with Rust on the
  smallest programs and faster than all others on the larger ones. The
  exception is programs with tasks (0.45 s), where the C code for running
  them is compiled each time.
* **Executables are small:** 20 to 50 KB, against 0.5 MB for Rust, 2.4 MB
  for Go and 9 MB for Swift, which bring more of their libraries along.
