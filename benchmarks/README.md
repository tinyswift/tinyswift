# Benchmarks

Ten programs, each in tinyswift (Swift), Go and Rust. `scripts/bench.py`
builds and runs them and prints the tables below:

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
  to `rustc`, and `tinyswift build` with each of its three back ends. Nothing
  is tuned for the machine or with a profile.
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

RESULTS

READING
