# tinyswift

A small, fast compiler for a subset of Swift, aimed at the space Go and Rust
fill today: native tools and services, systems code, embedded devices and
WebAssembly.

Every tinyswift program is also a valid Swift program. See
[ROADMAP.md](ROADMAP.md) for the vision and milestones.

> **Status:** early. Milestones 0 and 1 are done: functions (including nested
> functions), structs, enums with associated values and exhaustive `switch`,
> optionals, tuples, computed and static properties, custom initializers, the
> full set of sized integer types with Swift's trapping and wrapping
> arithmetic, bitwise operators, and labeled control flow, compiled to native
> code through C. Every test program is checked against the official Swift
> toolchain in CI. M2 is under way: a reference-counting runtime, heap
> `String`s, copy-on-write `Array`s and `Dictionary`s, and classes with
> inheritance, dynamic dispatch, `is`/`as?` casts, `deinit` and
> `weak`/`unowned` references, closures with captures (`map`, `filter`,
> `reduce`), and Unicode-correct `Character`s are in.

## Quick start

You need Rust (1.88+) and a C compiler (`cc`, `gcc` or `clang`).

```sh
cargo build --release
./target/release/tinyswift run examples/fib.swift
```

```swift
func fib(_ n: Int) -> Int {
    if n < 2 {
        return n
    }
    return fib(n - 1) + fib(n - 2)
}

for i in 0...10 {
    print("fib(\(i)) = \(fib(i))")
}
```

## Commands

| Command | What it does |
| --- | --- |
| `tinyswift run file.swift` | Compile and run |
| `tinyswift build file.swift -o app` | Build a native executable |
| `tinyswift check file.swift` | Type-check only |
| `tinyswift emit-c file.swift` | Print the generated C |
| `tinyswift emit-ir file.swift` | Print the program in tinyIR (SSA) |
| `tinyswift run-ir file.swift` | Run through the tinyIR interpreter |

Add `--diagnostics=json` to get errors as JSON lines, for editors and AI
agents. Add `--no-alloc` to reject anything that would allocate on the heap,
for firmware and other heapless targets. Set `CC` to use a different C compiler, such as a cross compiler.

## Diagnostics

```
tests/errors/bad_label.swift:2:7: error: no 'area' accepts the argument labels '(w:h:)'
  |
2 | print(area(w: 1, h: 2))
  |       ^^^^^^^^^^^^^^^^
  = note: found candidate 'area(width:height:)'
```

## Safety

Like Swift, tinyswift traps instead of continuing with a wrong value: integer
overflow, division by zero, invalid ranges and failed preconditions all stop
the program with a clear message.

## Development

```sh
cargo test          # unit tests, end-to-end run tests, diagnostic tests
cargo clippy --all-targets
cargo fmt
```

* `src/lexer.rs`, `src/parser.rs`: source to AST.
* `src/sema.rs`: name resolution and type checking.
* `src/codegen_c.rs`: C backend and its small runtime.
* `tests/run/*.swift` with `.out` golden files; `tests/errors/*.swift` with an
  `// expect-error: line:col: message` line.
