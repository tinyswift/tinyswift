# How tinyswift is checked against Swift

tinyswift is a subset of Swift: what it accepts has to mean what it means in
Swift. These checks run in CI on every pull request.

| Check | What it compares with |
| --- | --- |
| Swift's own tests | The Swift 6.2 compiler's test suite, cut into 18,910 pieces |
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
| Checks of the type checker: a declaration that must be accepted, or rejected on a given line | 13,564 | 3,991 | 192 |
| Unit tests of the standard library | 207 | 722 | 1 |
| Programs whose output is checked | 78 | 148 | 7 |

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
81 of 182 files run and give the right results, and the others use something
that is not supported.

`--time` compares their speed with `swiftc -O`, as the workflow "Swift's own
benchmarks" does. On 2026-12-28, against Swift 6.4.3 on GitHub's Linux
machines, over the 77 benchmarks that Swift does not optimize away:

| Back end | Time compared with Swift (geometric mean) |
| --- | ---: |
| LLVM | 0.49 |
| C | 0.84 |
| Cranelift | 1.50 |

The mean hides large differences, and a few benchmarks that build strings
pull it down. Much slower than Swift:

* **Benchmarks that Swift works out while compiling**, 10 in number, take it
  no time at all.
* **Calls through protocols and superclasses:** about 6 times slower.

## What is left out

The features that Swift's tests use most and tinyswift lacks:

* **Types:** tuples and functions as an `Any`, types of protocols
  (`P.Type`) and of objects whose class has subclasses as values,
  generic types nested in generic ones, generic functions that use the
  variables of the function around them.
* **Protocols:** `Dictionary` as a `Collection`, arrays as an
  `any Collection`, custom `StringInterpolation` types.
* **Declarations:** macros; several property wrappers on one variable, and
  wrappers of parameters; result builders whose `buildEither` has a type
  parameter that only the other branch says.
* **Unsafe memory:** pointers to anything but integers, floating point,
  `Bool`, pointers and structs of those.

Each gives an error at compile time.

One difference gives no error. Swift settles once for a generic function what
its names refer to, by what its constraints promise. tinyswift compiles the
function for each type; it settles functions, methods, properties and
initializers as Swift does, but a subscript or an operator of a protocol's
extension gives way to one that the type itself has:

```swift
protocol P {}
extension P { subscript(i: Int) -> String { "from the extension" } }
struct A: P { subscript(i: Int) -> String { "its own" } }
func ask<T: P>(_ x: T) -> String { x[0] }

print(ask(A())) // Swift: from the extension, tinyswift: its own
```
