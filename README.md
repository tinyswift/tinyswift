# tinyswift

A small, fast compiler for a subset of Swift, aimed at the space Go and Rust
fill today: native tools and services, systems code, embedded devices and
WebAssembly.

Every tinyswift program is also a valid Swift program. See
[ROADMAP.md](ROADMAP.md) for the vision and milestones.

> **Status:** early: 0.1.3 is the latest release. It has structs, enums,
> classes with ARC, generics, protocols, closures, typed throws,
> `async`/`await` and actors on all CPU cores, noncopyable types and spans.
> It lacks much that Swift programs use, such as macros and large parts of
> the standard library, so most existing Swift code needs changes. What is missing is an error at compile time.
> [How tinyswift is checked against Swift](docs/validation.md) has the
> results and the full list.

## Quick start

**[Getting started](docs/getting-started.md)** goes from installing tinyswift
to a web server and a WebAssembly module in ten minutes. Or try it in the
[playground](https://tinyswift.github.io/tinyswift/), without installing
anything.

On Linux and macOS:

```sh
curl -fsSL https://raw.githubusercontent.com/tinyswift/tinyswift/main/install.sh | sh
~/.tinyswift/bin/tinyswift run ~/.tinyswift/examples/fib.swift
```

Or build it from source, with Rust (1.97+) and a C compiler (`cc`, `gcc` or
`clang`):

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
| `tinyswift emit-wasm file.swift -o file.wasm` | Compile to a WebAssembly (WASI) module |

Every command also takes several files (`tinyswift run main.swift
util.swift`), which form one module: declarations are visible across files,
and top-level code goes in `main.swift`, as in Swift. Global variables in
the other files are initialized lazily, on first use.

### Packages

`tinyswift new hello` creates a package: a `tinyswift.toml` manifest and its
sources under `Sources/` (in any subdirectories). Inside the package
directory, the commands need no file names:

```sh
tinyswift new hello && cd hello
tinyswift run                        # Hello, world!
tinyswift build                      # .build/hello
```

```toml
[package]
name = "hello"
version = "0.1.0"

[dependencies]
Geometry = { path = "../Geometry" }
Json = { git = "https://github.com/someone/Json.git", tag = "v1.2.0" }
Text = "1.4"                         # from a registry, see below
```

Dependencies are library packages (no `main.swift`) from a directory, a
git repository (at a `rev`, `tag` or `branch`, or the default branch) or a
registry, and their own dependencies come along. `link = ["ssl", "crypto"]` under
`[package]` links C libraries, for the package and everything that uses it.
The exact versions go into `tinyswift.lock`, so every build uses the same
code until `tinyswift update`.

`import Geometry` makes a dependency's `public` declarations available in
that file. Every package has a namespace of its own, so two of them may
declare the same names. A package's own declarations hide imported ones,
and `Module.name` picks one explicitly:

```swift
import Json
import Xml

let a: Json.Value = Json.parse("12")
let b = Xml.parse("<a/>")            // an Xml.Value
```

Functions of one name in several modules are overloads of each other.

Members follow Swift's rules too: properties, methods, initializers,
subscripts and nested types need `public` of their own to be used from
another package, `public private(set) var` can only be read there, and only
`open` classes and methods can be subclassed and overridden. A struct's
memberwise initializer is internal, so a library writes a `public init`
for the types its users create.

Inside a package, `fileprivate` declarations are for one file and `private`
members for their type and its extensions in the same file. Several files
can have private functions, types and variables of the same name, and a
member can share its name with one it cannot see, in another file or in a
dependency.

### Package registries

A registry holds published packages by name and version. It is a directory
of plain files, used from disk or served by any web server (over https);
there is no public one yet. A package names the registries it uses, or
`TINYSWIFT_REGISTRY` gives the default one:

```toml
[registries]
default = "https://packages.example.com"
work = "../registry"                 # a directory

[dependencies]
Text = "1.4"
Tables = { version = ">=2.0, <2.5", registry = "work" }
```

```sh
tinyswift add Text                   # the newest version, or Text@1.4
tinyswift publish --registry ../registry
tinyswift yank Text 1.4.1            # no new uses; --undo takes it back
```

`"1.4"` takes any compatible version: `1.4.0` or later, below `2.0.0` (for
`"0.4"`, below `0.5.0`). `"~1.4.2"` takes patches only and `"=1.4.2"` just
that version. Each package is in the program once, in a version that fits
everything that requires it. `tinyswift.lock` keeps the versions and the
SHA-256 checksums of their archives: a build uses exactly those, and fails
if an archive changed.

`tinyswift publish` adds the package's current version to a registry in a
directory (when the registry is a git repository or a website, commit or
upload that directory). It publishes the manifest, `Sources/`, the README
and the license, after compiling the package from just those files. A
published version never changes. Dependencies must be in the same registry;
`{ path = "../Net", version = "0.1" }` uses the directory here and the
version `0.1` in the published package.

### Tests

`tinyswift test` runs the package's tests, written with Swift Testing:
files under `Tests/` mark functions with `@Test` and check conditions with
`#expect`. A failed expectation is reported with its location, source text
and values, and the run goes on; a test that `throws` fails with the error it
threw. Display names, `arguments:`, `@Suite` and other types of tests, traits
(`.disabled`, `.enabled(if:)`, `.tags`, `.bug`), `#require`,
`#expect(throws:)`, `withKnownIssue`, `confirmation` and `async` tests work as
in Swift (a `.timeLimit` is accepted, but does not stop a test). Classes of
XCTest (`import XCTest`) run too.

```swift
import Testing
@testable import hello

@Test func greetsByName() {
    #expect(greeting(for: "Ann") == "Hello, Ann!")
}
```

```
◇ Test run started.
✔ Test greetsByName() passed.
✔ Test run with 1 test passed.
```

If the name were wrong, the run would say
`Expectation failed: greeting(for: "Ann") == "Hello, Ann!"`, and for variables
what they hold: `(count → 3) == 4`.

`tinyswift fmt` formats code in place (the whole package without
arguments; `--check` only lists the files it would change, for CI). It
works on tokens, so it keeps every comment and also formats code that does
not type-check: it fixes indentation and spacing, but leaves line breaks
where they are. The playground has a Format button that runs the same
formatter.

```swift
func area(w:Int,h:Int)->Int{
return w*h   // pixels
}
```

becomes

```swift
func area(w: Int, h: Int) -> Int {
    return w * h // pixels
}
```

Add `--diagnostics=json` to get errors as JSON lines, for editors and AI
agents. Add `--no-alloc` to reject anything that would allocate on the heap,
for firmware and other heapless targets. Add `--strict-memory-safety` (Swift
6.2's strict memory safety) to require `unsafe` in front of every expression
that uses pointers, as in `let x = unsafe p.pointee`, so that the code where
memory safety rests on the programmer is easy to find. Set `CC` to use a different C compiler, such as a cross compiler.

`#if` compiles code for some targets only: `os(Linux)`, `os(macOS)`,
`os(WASI)`, `arch(arm64)`, `canImport(Foundation)`, `swift(>=6.0)`, and names
set with `-D NAME`, combined with `!`, `&&` and `||`. `emit-wasm` compiles for
`os(WASI)` and `arch(wasm32)`.

### Editors

`tinyswift lsp` is a language server (LSP over stdin/stdout) with no setup:
it type-checks the package a file belongs to as you type (unsaved text
included) and shows the error, and it does formatting, document symbols,
go-to-definition, hover and completion (keywords, the package's
declarations, names in scope, and members after `.`). Point any LSP client at it for `*.swift`
files, for example in Neovim:

```lua
vim.lsp.start({ name = "tinyswift", cmd = { "tinyswift", "lsp" }, root_dir = vim.fs.root(0, "tinyswift.toml") })
```

or in Helix (`languages.toml`):

```toml
[language-server.tinyswift]
command = "tinyswift"
args = ["lsp"]

[[language]]
name = "swift"
language-servers = ["tinyswift"]
```

### AI agents

`tinyswift mcp` is a [Model Context Protocol](https://modelcontextprotocol.io)
server, so coding agents get the compiler as tools: `check` (the compiler
error, with file, line and the source line), `run` (in the tinyIR
interpreter: no file, network or process access, and a step limit, so a
runaway program cannot hang the agent), `test` (a package's `@Test`
functions) and `format`. Each takes either `source` text or a `path` to a
file or package. For example, with Claude Code:

```sh
claude mcp add tinyswift -- tinyswift mcp
```

or in any client's JSON configuration:

```json
{ "mcpServers": { "tinyswift": { "command": "tinyswift", "args": ["mcp"] } } }
```

## Native code without C: the Cranelift backend

`--backend=cranelift` compiles tinyIR straight to machine code with
[Cranelift](https://cranelift.dev) (the code generator behind wasmtime and
`rustc_codegen_cranelift`). The C compiler is then only used to link, so
builds are much faster: about 3× faster than C at `-O0` and up to 8× faster
than C at `-O2` on the test programs (functions are compiled in parallel). It is meant for the edit–compile–run loop;
the C backend stays the default for optimized builds.

```
tinyswift run --backend=cranelift robots.swift
tinyswift build --backend=cranelift -O0 robots.swift -o robots
```

To build tinyswift without it (and without its dependencies), use
`cargo build --no-default-features`.

## Firmware

With `--no-alloc` and Swift's `_Volatile` module for hardware registers,
tinyswift programs run on microcontrollers.
[`examples/embedded`](examples/embedded) has firmware for an emulated
Cortex-M3 (run under QEMU in CI, about 6 KB) and blink examples for the
RP2040, STM32F4 and ESP32-C6.

## Optimized builds with LLVM

`--backend=llvm` turns tinyIR into LLVM IR and lets clang optimize it
(inlining, loop optimizations, vectorization) and compile it, with a small
C runtime. It needs clang 15 or later; `emit-llvm` prints the IR.

```
tinyswift build --backend=llvm robots.swift -o robots
tinyswift emit-llvm robots.swift -o robots.ll
```

### Cross-compilation and static executables

The Cranelift backend cross-compiles from any host to x86-64, AArch64 and
RISC-V 64 Linux and to x86-64 and AArch64 macOS. `emit-obj` writes the
object file, and `build` also links it with `$CC`. That can be a GCC cross
toolchain, or clang or `zig cc`, which get `-target <triple>`. `--static`
links a static executable.

```
tinyswift emit-obj --target=aarch64-apple-darwin robots.swift -o robots.o
CC=aarch64-linux-gnu-gcc tinyswift build --backend=cranelift --static \
    --target=aarch64-unknown-linux-gnu robots.swift -o robots-arm64
CC=musl-gcc tinyswift build --backend=cranelift --static \
    --target=x86_64-unknown-linux-musl robots.swift -o robots-musl
```

CI cross-compiles every test program to AArch64 and RISC-V and runs them
under qemu, and builds them as static musl executables
(`scripts/cross.sh`).

## WebAssembly

`tinyswift emit-wasm` compiles straight to a `.wasm` module for WASI, with
no C compiler or other tools involved. It covers the parts of the language
tinyIR handles so far (numbers, `Bool`, structs, enums, tuples, optionals,
`inout`, `switch`, `defer`, classes with reference counting and `deinit`,
copy-on-write arrays and strings). Part of its runtime, including the heap
allocator and the string functions, is written in Swift and compiled by
tinyswift itself.

```
tinyswift emit-wasm robots.swift -o robots.wasm
wasmtime robots.wasm
```

With `--component` it emits a WASI 0.2 component instead: the same code
plus a tiny built-in adapter, exporting `wasi:cli/run`, so it runs under
`wasmtime run`, jco and other component hosts. Hello world is 2.1 KB.

```
tinyswift emit-wasm --component robots.swift -o robots.wasm
wasmtime run robots.wasm
```

`@_expose(wasm)` exports a top-level function, as in Embedded Swift, so
JavaScript, Rust, Go or Python hosts can call it. In a component it becomes
a typed export in the component's WIT world, under its name in kebab case
(`countWords` → `count-words`). Parameters and results are integers,
floating point, `Bool`, `String`, arrays of those, structs of numbers
and `Bool`s and enums whose cases carry at most one number or `Bool`;
strings cross as UTF-8, arrays as lists, structs as records and enums as
enums or variants, following the component model's
canonical ABI (the core module exports `cabi_realloc` for hosts to
allocate them). Top-level code only runs from `_start`
(`wasi:cli/run`), so a program with exports keeps its state in `static`
properties or in globals of other files, which are initialized lazily.

```swift
@_expose(wasm, "add")
func add(_ a: Int32, _ b: Int32) -> Int32 { a &+ b }
```

```
tinyswift emit-wasm --component lib.swift -o lib.wasm
wasmtime run --invoke 'add(2, 40)' lib.wasm    # 42
```

A function taking and returning `String` becomes `greet: func(name:
string) -> string` in the component's WIT world, and one taking `[Int32]`
and returning `[Double]` becomes `func(xs: list<s32>) -> list<f64>`.

`@_extern(wasm)` imports a function from the host, as in Swift with the
`Extern` feature. In a core module it can be any function the host
provides, in a component a function of WASI 0.2 (clocks, polling, streams,
random numbers and so on, see [wasi.wit](src/wasm/wasi.wit)), declared with
the types the canonical ABI gives it, which the compiler checks:

```swift
#if arch(wasm32)
@_extern(wasm, module: "wasi:random/random@0.2.0", name: "get-random-u64")
func randomNumber() -> UInt64
#endif
```

Integers of up to 32 bits, `Bool` and pointers are `i32`; `Int` is `i64`, as
tinyswift's `Int` has 64 bits on every target. Lists a function returns are
in memory that `deallocate()` frees.

## Browser playground

`playground/` builds the compiler itself to WebAssembly and runs programs in
the browser, with no server. It is live at
<https://tinyswift.github.io/tinyswift/>, deployed from `main`. To build it
locally:

```sh
rustup target add wasm32-unknown-unknown
playground/build.sh
python3 -m http.server -d playground/dist   # then open http://localhost:8000
```

`node playground/test.mjs playground/dist/tinyswift.wasm` checks it against
the run tests.

## Diagnostics

```
tests/errors/bad_label.swift:2:7: error: no 'area' accepts the argument labels '(w:h:)'
  |
2 | print(area(w: 1, h: 2))
  |       ^^^^^^^^^^^^^^^^
  = note: found candidate 'area(width:height:)'
```

## Ownership: noncopyable types

Swift 6 ownership works as in Swift: a `struct` marked `~Copyable` is never
copied, only moved, and may have a `deinit`, so it can own a resource such as
a file descriptor. Parameters say whether they `borrowing` or `consuming`
their argument, methods can be `consuming` (and end with `discard self` to
skip `deinit`), and `consume x` ends a variable's lifetime explicitly. The
type checker reports uses after a consume, consumes of borrowed values,
consumes inside loops, and copies (into arrays, optionals, closures or
`print`):

```
error: 'h' used after consume
  |
4 |     look(h)
  |          ^
  = note: assign it a new value first to use it again
```

A move costs nothing at run time: backends hand the reference over instead
of retaining it. Classes can own noncopyable values, and closures passed
along and local functions can borrow them. See `tests/run/noncopyable.swift`
and `tests/run/noncopyable_in_class.swift`.

Swift 6.2's fixed-size and view types are there too: `InlineArray<3, Int>`,
or `[3 of Int]`, holds exactly three elements (an array literal must have
three, and copies are independent values; the elements are on the heap here).
Types and functions of your own can have numbers as parameters as well:
`struct Matrix<let rows: Int, let columns: Int>`. And `xs.span` (of an array or an inline array) is a
read-only `Span` that may not outlive what it views: functions do not return
spans, types do not store them and escaping closures do not capture them.
`xs.mutableSpan` is a `MutableSpan`, which changes the elements in place. The
compiler rejects changing an array (or, with a `MutableSpan`, using it at all)
while a span of it is still going to be used; for a property of an object,
`var span = object.array.mutableSpan`, such a use stops the program instead.
`span.extracting(2..<5)` is a
part of a span, and `span.bytes` a `RawSpan` that reads the elements' bytes:
`bytes.unsafeLoad(fromByteOffset: 4, as: UInt32.self)`, checked for bounds and
alignment. See `tests/run/inline_arrays.swift`, `tests/run/mutable_spans.swift`
and `tests/run/raw_spans.swift`.

## Exclusive access

As in Swift, nothing else may use a variable while a call changes it in
place. Overlaps the compiler can see are errors:

```
error: overlapping accesses to 'x'
  |
9 |     change(&x) { x = 2 }
  |            ^^
  = note: a closure passed to the same call uses 'x'; let it use a copy in a local constant
```

Those through objects, global variables and closures that were kept stop the
program when they happen. The compiler puts in checks only where the function
called could get back to the same storage, so most programs have none. See
`tests/run/exclusivity.swift`.

## Error handling

Errors work as in Swift 6: functions are `throws` or use typed throws
(`throws(ParseError)`), calls are marked with `try`, `try?` or `try!`, and
`do`/`catch` clauses match with patterns, `as`, `is` and `where`. The type
checker requires `try` on throwing calls, checks that errors are handled (and
that a typed-throws function only throws its error type), and reports catch
lists that are not exhaustive. An error propagates through an error
slot checked after each throwing call, like Swift's own calling convention,
so `throw` costs no stack unwinding and `defer` blocks and references are
cleaned up on the way out. See `tests/run/throws.swift`.

## Calling C

A function declared with `@_extern(c)` (as in Swift with the `Extern`
feature) is a C function: tinyswift calls it with the C calling convention
and links the program with the C sources, objects and libraries given on the
command line.

```swift
@_extern(c) func sqrt(_ x: Double) -> Double
@_extern(c, "crc32_update") func crc32(_ crc: UInt32, _ byte: UInt8) -> UInt32
```

```sh
tinyswift run main.swift crc.c        # or: main.swift libcrc.a, -lcrc -L./lib
```

Parameters and results are integers of any width, `Float`, `Double`,
`Bool` and pointers. Both native backends call any C function; the tinyIR
interpreter and the WebAssembly backend provide the C math functions
(`sqrt`, `floor`, `abs` and so on).

### Pointers

`UnsafeMutablePointer<T>` and `UnsafePointer<T>` work as in Swift, for
integer, floating-point and `Bool` pointees (and structs of them, below):
`allocate(capacity:)`,
`deallocate()`, `initialize(repeating:count:)`, `initialize(to:)`,
`pointee`, subscripts, `advanced(by:)`, `p + n` and `==`. They are passed
to C functions as C pointers. As in Swift, nothing is checked: they are the
explicit escape hatch for buffers shared with C and for low-level code.
Pointers to other types (`UnsafeMutablePointer<String>`) have the same members;
only C functions cannot take them.

Where a function takes a pointer, an array, text and `&x` can be passed, as in
Swift: `write(1, "text", 4)`, `read(0, &buffer, buffer.count)`. The pointer is
good for the call only, and it is to a copy, which is written back after the
call for `&x`. With `import Foundation` (or `Glibc`, `Darwin`), C's `malloc`,
`free`, `memcpy`, `strlen`, `strcmp`, `qsort` and others like them are there.

Raw pointers have `load(as:)`, `storeBytes(of:as:)`, `copyMemory`, and
arithmetic in bytes, and `UnsafeBufferPointer`, its mutable and its raw
variants are collections.
`withUnsafeBufferPointer`, `withUnsafeBytes` and their mutable variants give
one for the elements of an array or for one value. The buffer is a copy,
which the mutable ones write back at the end, so a call takes time in
proportion to the array. `MemoryLayout<T>` tells sizes as in Swift.

A pointee can also be a struct whose stored properties are such scalars or
structs of them. It is laid out in memory as C lays out the same struct, so
a C function can read and write it through the pointer:

```swift
// struct particle { uint8_t id; struct { int32_t x, y; } pos; double mass; };
struct Point { var x: Int32; var y: Int32 }
struct Particle { var id: UInt8; var pos: Point; var mass: Double }
@_extern(c) func step(_ p: UnsafeMutablePointer<Particle>, _ n: Int)

let ps = UnsafeMutablePointer<Particle>.allocate(capacity: 64)
ps.initialize(repeating: Particle(id: 0, pos: Point(x: 0, y: 0), mass: 1), count: 64)
step(ps, 64)
print(ps[3].pos.x)
```

```swift
@_extern(c) func fill(_ p: UnsafeMutablePointer<Int32>, _ n: Int, _ v: Int32)

let buf = UnsafeMutablePointer<Int32>.allocate(capacity: 16)
fill(buf, 16, 7)
print(buf[15])
buf.deallocate()
```

C's network API works the same way: [examples/http_server.swift](examples/http_server.swift)
is a small HTTP server on POSIX sockets, and the [Net package](packages/Net)
wraps it in TCP and HTTP types for any package to depend on
([examples/web](examples/web) uses it). The package also runs in
WebAssembly components, on WASI sockets.

`tinyswift import-c` writes these declarations for you from a C header:
its functions, structs, enums and integer `#define`s, with C types mapped
the way Swift imports them. `void *` becomes a raw pointer and a pointer
to a struct the header doesn't define becomes an `OpaquePointer`: handles
you keep and pass back to C. Pointer fields and pointers to pointers
(`char **`) are imported too, as non-optional pointers. What it can't
represent yet (variadic functions, bit fields, unions) is listed as
`// skipped:` comments.

```sh
tinyswift import-c vec.h -o vec.swift
tinyswift import-c /usr/include/math.h -o cmath.swift
tinyswift run main.swift vec.swift vec.c
```

### Libraries for C

`build --emit-library` makes a static library of a file or package without
top-level code, `lib<name>.a`, and a header, `<name>.h`, with its
`@_cdecl` functions. They take and return numbers, `Bool`, pointers and
structs of those:

```swift
struct Vec2 { var x: Double; var y: Double }

@_cdecl("geo_add") func add(_ a: Vec2, _ b: Vec2) -> Vec2 {
    return Vec2(x: a.x + b.x, y: a.y + b.y)
}
```

```sh
tinyswift build --emit-library geometry.swift   # libgeometry.a, geometry.h
cc app.c -L. -lgeometry -lm -lpthread -o app
```

C sources and objects on the command line go into the library too. A
program can use several such libraries. Each has a state of its own, which
one thread at a time uses: a call waits for the calls that other threads
make to the same library.

## Concurrency

`async` functions, `await`, `Task`, `async let` and actors are type-checked
as in Swift: async calls and actor-isolated accesses from outside the
actor must be marked with `await` and made from async code (an `async`
function, a task's body or top-level code), and only an actor's own
methods change its state. `Sendable` is checked as in Swift 6: structs and
enums of `Sendable` members (and actors) are `Sendable`, a class declared
`Sendable` must be `final` with only `let` properties (or say
`@unchecked Sendable`), and a task's result must be `Sendable`.

```swift
actor Counter {
    var count = 0
    func increment() -> Int {
        count += 1
        return count
    }
}

func fetch(_ id: Int) async -> Int {
    return id * 10
}

let counter = Counter()
let task = Task { await fetch(4) }
print(await counter.increment(), await task.value)
```

Child tasks (of a task group or `async let`) and `Task.detached` run on all
CPU cores in native programs, if they share nothing with the rest of the
program but `Sendable` values and actors; a task that uses a global variable,
or code marked `@MainActor`, takes turns with the others on one thread.
`Mutex` (`import Synchronization`) holds a value that such tasks change in
turns: `hits.withLock { $0 += 1 }`.
`TINYSWIFT_THREADS` sets the number of threads. In WebAssembly, tasks take
turns on one thread.

Task groups (`withTaskGroup`, `withThrowingTaskGroup`), `for await` and
`for try await` loops over task groups and your own `AsyncSequence`s, and
async function types (`(Int) async throws -> Int`, with closures that
await inferred as async) work too:

```swift
func square(_ i: Int) async -> Int {
    return i * i
}

let total = await withTaskGroup(of: Int.self) { group in
    for i in 1...4 {
        group.addTask { await square(i) }
    }
    var sum = 0
    for await v in group {
        sum += v
    }
    return sum
}
print(total)
```

Each task runs on its own stack. As in Swift, the code that makes a
`Task { ... }` goes on first: the task starts when that code waits or
finishes, in the order the tasks were made, and not at all if the program ends
before. Waiting lets the other tasks run: for a continuation, for another task's `value`, in
`Task.sleep` or in `Task.yield()`. A task whose body throws keeps its error
for `try await task.value`. Stacks switch with a few instructions on x86-64, AArch64 and
RISC-V 64 (C, Cranelift and LLVM backends). WebAssembly and the interpreter
have no stacks to switch: there a task that waits saves its variables and
returns, and is called again to go on (`src/ir/suspend.rs`), so that programs
behave the same. On bare metal a task runs to completion when it starts. A
wait that nothing can end is reported as a deadlock.

Continuations wrap callback APIs (`withCheckedContinuation`,
`withCheckedThrowingContinuation` and the unsafe forms). The callback may
run right away, as here, or later, from another task
([tests/tasks/suspend.swift](tests/tasks/suspend.swift)):

```swift
func legacyFetch(_ id: Int, completion: (Int?) -> Void) {
    completion(id > 0 ? id * 10 : nil)
}

func fetch(_ id: Int) async -> Int {
    return await withCheckedContinuation { continuation in
        legacyFetch(id) { value in
            continuation.resume(returning: value ?? -1)
        }
    }
}
```

## Standard library

### Standard input and arguments

`readLine()` and `CommandLine.arguments` work as in Swift, on every backend:
native code, tinyIR, WebAssembly (WASI preview 1 and 0.2 components) and the
browser playground.

```swift
// sum.swift: tinyswift run sum.swift -- --verbose < numbers.txt
let verbose = CommandLine.arguments.contains("--verbose")
var total = 0
while let line = readLine() {
    if let n = Int(line) {
        total += n
    } else if verbose {
        print("skipping \(line)")
    }
}
print(total)
```

### Files

With `import Foundation`, programs read and write files with the same calls
as in Swift (the part of Foundation tinyswift provides so far):

```swift
import Foundation

try "hello\n".write(toFile: "greeting.txt", atomically: true, encoding: .utf8)
let text = try String(contentsOfFile: "greeting.txt", encoding: .utf8)
print(FileManager.default.fileExists(atPath: "greeting.txt"))
try FileManager.default.removeItem(atPath: "greeting.txt")
```

`FileManager` also makes, lists, walks through (`enumerator(atPath:)`),
copies, moves and removes directories,
`FileHandle` reads and writes parts of files, and `Data` and `String` go to
and come from `URL`s. Directories and `FileHandle` need an operating
system, so WebAssembly has only whole files. Errors go to standard error with
`fputs("…\n", stderr)` or `FileHandle.standardError`, on every backend.
`Process` starts other programs and `Pipe` connects them (Linux and macOS).

Under WASI, paths are relative to the first preopened directory
(`wasmtime run --dir . prog.wasm`); WASI 0.2 components cannot use files
yet, nor `TimeZone`, which reads the system's. Programs that `tinyswift mcp` runs for an AI agent cannot touch files.

### Time

`ContinuousClock` and `Duration` measure time on every backend, components
included (`wasi:clocks`); with `import Foundation`, `Date` reads the wall
clock and prints as Swift does.

```swift
let clock = ContinuousClock()
let elapsed = clock.measure {
    work()
}
if elapsed > .milliseconds(100) {
    print("slow: \(elapsed)")  // slow: 0.1234 seconds
}
```

### JSON

Structs, enums and classes conform to `Codable` (or `Encodable`,
`Decodable`) as in Swift, and Foundation's `JSONEncoder` and `JSONDecoder`
read and write them, along with arrays, optionals, sets and dictionaries of
them:

```swift
import Foundation

struct Point: Codable {
    let x: Int
    let y: Int
    let label: String?
}

let encoder = JSONEncoder()
encoder.outputFormatting = [.prettyPrinted, .sortedKeys]
let data = try encoder.encode([Point(x: 1, y: 2, label: nil)])
print(String(data: data, encoding: .utf8)!)
let points = try JSONDecoder().decode([Point].self, from: data)
```

The conformances are synthesized at compile time (no reflection), so
encoding is plain generated code on every backend. A `CodingKeys` enum
renames or leaves out properties, and `encode(to:)` and `init(from:)` can be
written by hand with keyed, unkeyed and single value containers. Not yet:
`userInfo` and other formats than JSON. `JSONSerialization` reads and writes
JSON of any shape as dictionaries, arrays, numbers and texts.

### Wide integers

`Int128` and `UInt128` have the operators, conversions and checks for overflow
of the other integers. Not yet: as the `T` of a function for any
`BinaryInteger`, and literals past `Int.max` (`Int128("...")` reads those).

### Vectors

`SIMD2` to `SIMD64` hold numbers that are calculated with together:
`SIMD4<Float>(1, 2, 3, 4) * 2`, `a .< b` (a `SIMDMask`), `sum()`,
`replacing(with:where:)` and the rest of Swift's members. They are plain
structs here: LLVM makes vector instructions of them where it can.

### More of Foundation

`NSError`, `CustomNSError` and `CocoaError`, `NSRegularExpression`,
`NSString` and `NSRange` (counted in UTF-16, as in Swift), and `formatted()`
dates and durations work as in Foundation. So do texts without accents
(`folding`, normal forms, `localizedStandardContains`), searches with
`.regularExpression`, `Scanner`, `DateInterval`, `SortDescriptor`, and the signs,
significant digits and short forms of formatted numbers. `import Glibc` and
`import Darwin`
give the functions of C's library that `import Foundation` gives. C's
functions on numbers (`pow`, `sin`, `cbrt` ...) work for `Double` and `Float`,
in WebAssembly too, where tinyswift has its own. A `RunLoop` fires a `Timer`,
`NSLog` writes to standard error, and `NSCache` drops its oldest objects past
its limits.

These are the first parts of the standard library, written in Swift
(`src/sema/stdlib.rs`); a program's own declaration of the same name takes
precedence.

## Safety

Like Swift, tinyswift traps instead of continuing with a wrong value: integer
overflow, division by zero, invalid ranges and failed preconditions all stop
the program with a clear message.

## Benchmarks

[benchmarks/](benchmarks/README.md) compares ten programs in tinyswift,
Swift, Go and Rust: run time, memory, build time and size, including where tinyswift is
slower. `scripts/bench.py` repeats them on your machine.

## Development

```sh
cargo test          # unit tests, end-to-end run tests, diagnostic tests
TINYSWIFT_DIFF_ITERS=100 cargo test --test difftest  # random programs, all backends
TINYSWIFT_FUZZ_ITERS=100 cargo test --test fuzz      # mutated programs, no panics
scripts/swift-suite.py swift                         # Swift's own tests, from a checkout of it
scripts/swift-bench.py swift                         # and its benchmarks
cargo clippy --all-targets
cargo fmt
```

[docs/validation.md](docs/validation.md) says how tinyswift is checked against
Swift, with what result, and what it leaves out.

* `src/lexer.rs`, `src/parser.rs`: source to AST.
* `src/sema.rs`: name resolution and type checking.
* `src/codegen_c.rs`: C backend and its small runtime.
* `tests/run/*.swift` with `.out` golden files (and optionally a `.in` file
  for standard input and an `// args: ...` line); `tests/errors/*.swift`
  with an `// expect-error: line:col: message` line.

## License

[Apache 2.0 with the runtime library exception](LICENSE), as Swift itself:
programs you build with tinyswift contain parts of its runtime and need not
mention it.
