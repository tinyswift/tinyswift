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
([the run](https://github.com/tinyswift/tinyswift/actions/runs/52253636951)).
The best of each row is in bold.

* CPU: Intel(R) Xeon(R) 6975P-C, 4 cores
* System: Linux 7.0.0-1018-aws
* C compiler: cc (Ubuntu 13.3.0-6ubuntu2~24.04.1) 13.3.0
* clang: Ubuntu clang version 18.1.3 (1ubuntu1)
* Go: go version go1.27.5 linux/amd64
* Rust: rustc 1.100.1 (20ddd0171 2026-11-25)
* Swift: Swift version 6.4.3 (swift-6.4.3-RELEASE)
* Median of 11 runs

### Run time

| | tinyswift (LLVM) | tinyswift (C) | tinyswift (Cranelift) | Swift | Go | Rust | Rust, overflow checks |
|---|---|---|---|---|---|---|---|
| `fib` | 0.38 s | 0.48 s | 0.49 s | 0.39 s | 0.41 s | **0.26 s** | 0.40 s |
| `sieve` | 0.12 s | 0.14 s | 0.19 s | 0.15 s | **0.09 s** | **0.09 s** | **0.09 s** |
| `nbody` | 0.26 s | 1.02 s | 0.67 s | 0.51 s | 0.58 s | **0.18 s** | **0.18 s** |
| `fannkuch` | 0.26 s | 0.43 s | 0.52 s | 0.18 s | 0.18 s | **0.17 s** | 0.18 s |
| `trees` | **0.15 s** | 0.36 s | 0.21 s | 0.33 s | 0.21 s | 0.24 s | 0.24 s |
| `sort` | 0.51 s | 0.58 s | 0.60 s | 0.36 s | 0.64 s | **0.11 s** | **0.11 s** |
| `words` | 0.11 s | 0.12 s | 0.17 s | 0.11 s | **0.08 s** | 0.10 s | 0.10 s |
| `lines` | 0.26 s | 0.38 s | 0.45 s | 0.99 s | 0.12 s | **0.11 s** | **0.11 s** |
| `parallel` | 0.68 s | 1.12 s | 1.12 s | **0.67 s** | 1.11 s | **0.67 s** | **0.67 s** |

### Start and exit

| | tinyswift (LLVM) | tinyswift (C) | tinyswift (Cranelift) | Swift | Go | Rust | Rust, overflow checks |
|---|---|---|---|---|---|---|---|
| `hello` | **0.5 ms** | **0.5 ms** | **0.5 ms** | 1.1 ms | 0.9 ms | 0.6 ms | 0.6 ms |

### Peak memory

| | tinyswift (LLVM) | tinyswift (C) | tinyswift (Cranelift) | Swift | Go | Rust | Rust, overflow checks |
|---|---|---|---|---|---|---|---|
| `hello` | 1.6 MB | **1.4 MB** | **1.4 MB** | 6.2 MB | 1.8 MB | 2.1 MB | 2.0 MB |
| `fib` | 2.3 MB | **1.4 MB** | 1.8 MB | 6.5 MB | 1.8 MB | 2.1 MB | 2.1 MB |
| `sieve` | 21.5 MB | **20.5 MB** | 21.0 MB | 25.7 MB | 21.2 MB | 21.0 MB | 21.0 MB |
| `nbody` | 2.4 MB | **1.8 MB** | 2.4 MB | 6.7 MB | **1.8 MB** | 2.1 MB | 2.1 MB |
| `fannkuch` | 2.3 MB | **1.4 MB** | 1.9 MB | 6.6 MB | 1.8 MB | 2.0 MB | 2.0 MB |
| `trees` | 22.4 MB | 33.4 MB | 21.9 MB | 30.5 MB | 19.1 MB | **18.1 MB** | **18.1 MB** |
| `sort` | 226.7 MB | 92.9 MB | 226.3 MB | 74.6 MB | 128.9 MB | 47.9 MB | **47.8 MB** |
| `words` | 2.5 MB | **1.4 MB** | 2.0 MB | 7.5 MB | 6.9 MB | 2.2 MB | 2.1 MB |
| `lines` | 3.6 MB | **2.3 MB** | 3.2 MB | 8.2 MB | 7.6 MB | 2.5 MB | 2.6 MB |
| `parallel` | 2.8 MB | **1.8 MB** | 2.2 MB | 7.8 MB | 2.1 MB | 2.3 MB | 2.3 MB |

### Build time

| | tinyswift (LLVM) | tinyswift (C) | tinyswift (Cranelift) | Swift | Go | Rust | Rust, overflow checks |
|---|---|---|---|---|---|---|---|
| `hello` | 0.12 s | 0.15 s | **0.03 s** | 0.22 s | 0.09 s | **0.03 s** | **0.03 s** |
| `fib` | 0.12 s | 0.16 s | **0.04 s** | 0.23 s | 0.10 s | **0.04 s** | **0.04 s** |
| `sieve` | 0.18 s | 0.19 s | **0.04 s** | 0.27 s | 0.10 s | 0.05 s | 0.05 s |
| `nbody` | 0.21 s | 0.23 s | **0.04 s** | 0.41 s | 0.10 s | 0.09 s | 0.09 s |
| `fannkuch` | 0.24 s | 0.23 s | **0.04 s** | 0.41 s | 0.10 s | 0.07 s | 0.08 s |
| `trees` | 0.17 s | 0.20 s | **0.04 s** | 0.27 s | 0.10 s | 0.05 s | 0.05 s |
| `sort` | 0.22 s | 0.21 s | **0.04 s** | 0.52 s | 0.11 s | 0.14 s | 0.14 s |
| `words` | 0.23 s | 0.26 s | **0.04 s** | 0.39 s | 0.10 s | 0.15 s | 0.15 s |
| `lines` | 0.33 s | 0.38 s | **0.04 s** | 0.88 s | 0.10 s | 0.19 s | 0.19 s |
| `parallel` | 0.38 s | 0.52 s | 0.31 s | 0.34 s | **0.10 s** | 0.23 s | 0.23 s |

### Executable size

| | tinyswift (LLVM) | tinyswift (C) | tinyswift (Cranelift) | Swift | Go | Rust | Rust, overflow checks |
|---|---|---|---|---|---|---|---|
| `hello` | **0.02 MB** | **0.02 MB** | **0.02 MB** | 8.95 MB | 2.35 MB | 0.45 MB | 0.45 MB |
| `fib` | **0.02 MB** | **0.02 MB** | **0.02 MB** | 8.95 MB | 2.35 MB | 0.45 MB | 0.45 MB |
| `sieve` | **0.02 MB** | **0.02 MB** | **0.02 MB** | 8.95 MB | 2.35 MB | 0.45 MB | 0.45 MB |
| `nbody` | **0.03 MB** | **0.03 MB** | **0.03 MB** | 8.96 MB | 2.36 MB | 0.45 MB | 0.45 MB |
| `fannkuch` | **0.03 MB** | **0.03 MB** | **0.03 MB** | 8.95 MB | 2.35 MB | 0.45 MB | 0.45 MB |
| `trees` | **0.02 MB** | **0.02 MB** | **0.02 MB** | 8.95 MB | 2.35 MB | 0.45 MB | 0.45 MB |
| `sort` | 0.03 MB | **0.02 MB** | 0.03 MB | 8.95 MB | 2.37 MB | 0.45 MB | 0.45 MB |
| `words` | **0.03 MB** | **0.03 MB** | **0.03 MB** | 8.95 MB | 2.35 MB | 0.47 MB | 0.47 MB |
| `lines` | **0.04 MB** | **0.04 MB** | **0.04 MB** | 8.96 MB | 2.41 MB | 0.49 MB | 0.49 MB |
| `parallel` | **0.05 MB** | **0.05 MB** | **0.05 MB** | 10.24 MB | 2.35 MB | 0.51 MB | 0.51 MB |

### What the numbers say

* **tinyswift with LLVM is in the range of the others.** It is the fastest on
  `trees`, ahead of Swift and Go on `nbody`, and level with Swift on `fib`,
  `words` and `parallel`. Rust is the fastest, or level with the fastest, on
  most of them.
* **`sort` is its weakest spot:** 4.6 times slower than Rust and 1.4 times
  slower than Swift, with the most memory of all.
* **Arrays and text are slower than they should be.** `fannkuch` takes 1.5
  times as long as in the others, and `lines` more than twice as long as in
  Go and Rust, though a quarter of Swift's time. Each field in `lines` is a
  string of its own, where Rust and Go point into the line.
* **`nbody` keeps its bodies in a global variable,** as the Go version does.
  Swift checks accesses to those as the program runs, which costs it time.
* **The C back end, still the default, is slower than LLVM everywhere**, and
  almost four times on `nbody`, so use `--backend=llvm` for a release.
* **Cranelift builds are the fastest**, at about 0.04 s, except for programs
  with tasks (0.3 s), where the C code for running them is compiled each time.
* **Executables are small:** 20 to 50 KB, against 0.5 MB for Rust, 2.4 MB
  for Go and 9 MB for Swift, which bring more of their libraries along.
