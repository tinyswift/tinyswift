# How tinyswift is checked against Swift

tinyswift is a subset of Swift: what it accepts has to mean what it means in
Swift. These checks run in CI on every pull request.

| Check | What it compares with |
| --- | --- |
| Swift's own tests | The Swift 6.2 compiler's test suite, cut into 17,195 pieces |
| Swift's own benchmarks | The 182 files of Swift's `benchmark/single-source`, which check their own results |
| Swift compatibility | Every program of `tests/run` and `examples`, and hundreds of invalid ones, compiled by Swift 6.2 |
| Differential testing | Random programs, on every back end and with Swift 6.2 |
| Self-hosting | The compiler's front end written in tinyswift against the one written in Rust |
| Sanitizers, fuzzing | The C output under ASan and UBSan; mutated programs against the front end |

## Swift's own tests

`scripts/swift-suite.py` takes a checkout of
[swiftlang/swift](https://github.com/swiftlang/swift), cuts its tests into
small programs, and runs each with tinyswift. No test file is copied here.

| Kind | As in Swift | Not supported | Wrong |
| --- | ---: | ---: | ---: |
| Checks of the type checker: a declaration that must be accepted, or rejected on a given line | 7,245 | 8,700 | 87 |
| Unit tests of the standard library | 52 | 878 | 0 |
| Programs whose output is checked | 37 | 195 | 1 |

* *Not supported* means that tinyswift reports an error for valid Swift. It
  never means a program that misbehaves.
* *Wrong* is nearly always invalid Swift that tinyswift accepts. Each one is
  listed with its reason in `tests/swift-suite/known.txt`; any other one fails
  the check, as does a crash of the compiler.
* An invalid piece counts as rejected when the error is on the right line,
  even if the message differs, or if the reason is that tinyswift lacks
  something on that line.
* Left out: tests of compiler internals (SIL, LLVM IR, debug information),
  of other tools, of Objective-C, C++ and Apple's platforms, and of
  experimental features.

## Swift's own benchmarks

`scripts/swift-bench.py` builds them with the LLVM, C and Cranelift back ends:
52 of 182 files run and give the right results, and the others use something
that is not supported.

`--time` compares their speed with `swiftc -O`, as the workflow "Swift's own
benchmarks" does. On 2026-12-28, against Swift 6.4.3 on GitHub's Linux
machines, over the 77 benchmarks that Swift does not optimize away:

| Back end | Time compared with Swift (geometric mean) |
| --- | ---: |
| LLVM | 0.99 |
| C | 2.03 |
| Cranelift | 2.86 |

The mean hides large differences. Much slower than Swift:

* **Editing the middle of a string.** A `String.Index` counts characters here,
  so using one walks the string. `insert(_:at:)` in a loop was up to 11,000
  times slower than in Swift.
* **Benchmarks that Swift works out while compiling**, 10 in number, take it
  no time at all.
* **Calls through protocols and superclasses:** about 6 times slower.

## What is left out

The features that Swift's tests use most and tinyswift lacks:

* **Types:** `Any` and `AnyHashable`, key paths, `Substring`,
  `ContiguousArray`, `OptionSet`, types nested in generic types,
  classes that inherit from generic ones, class methods, static subscripts.
* **Initializers:** failable, convenience and generic ones.
* **Protocols:** default associated types, generic requirements, `where`
  clauses on types, the `Collection` family, extensions of `Sequence`,
  `Hasher` and `hash(into:)`, `ExpressibleBy...Literal`.
* **Declarations:** `willSet` and `didSet`, property wrappers, result
  builders, macros, `callAsFunction`, globals without an initial value,
  several names in one declaration with a type (`let a, b: Int`).
* **Expressions:** `if` and `switch` as expressions, `type(of:)`, `inout` in
  function types (so no `reduce(into:)`), names of types used as functions
  (`map(String.init)`), `#line` and `#function`.
* **Patterns:** one-sided ranges (`case 1...:`), loops over `1...`.
* **Numbers:** `Double.nan`, `magnitude`, arithmetic that reports overflow,
  `Int(exactly:)`, `UInt32(bitPattern:)`.
* **Unsafe memory:** `withUnsafeBufferPointer` and its relatives.

Each gives an error at compile time.
