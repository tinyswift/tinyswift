# Self-hosting study

Can tinyswift compile a compiler written in tinyswift? Yes: this directory
is the compiler's front end in tinyswift, from source text to tinyIR, and it
compiles itself. It was ported one stage at a time, with each port checked
against the Rust original.

## Step 1: the lexer (done)

[`lexer.swift`](lexer.swift) is `src/lexer.rs` (about 450 lines of logic)
ported to tinyswift: about 440 lines. Built by tinyswift, it reads a file
and prints its tokens. `tests/selfhost.rs` builds it and checks that it
lexes every run test, example and itself exactly like the compiler's own
lexer (token kinds, text, string parts and interpolations, and the
newline and space flags the parser depends on). Build it with
`tinyswift build selfhost/lexer.swift selfhost/lexdump/main.swift`.

It is about as fast as it needs to be. On all the run tests concatenated
(5,300 lines, 120 KB), lexing and printing ~40,000 token lines takes 45 ms
built with `--backend=llvm` and 58 ms with C. The Rust lexer and formatter
take 19 ms together.

### What the port ran into

Fixed in the compiler along the way:

* Types that contain themselves through arrays (`enum Tok { case
  str([Part]) }`, `enum Part { case interp([Token]) }`, `struct Token {
  let tok: Tok }`). The C backend defined them in the wrong order, and the
  tinyIR backends inlined printing forever. Now arrays print through one
  function per type, and C defines element types after the type that
  holds them. `tests/run/recursive_types.swift` covers both.

Worked around in the port, and still missing (the next items of
language work for self-hosting, roughly in order of how much they cost a
compiler writer):

1. ✅ **Byte access to strings**: `s.utf8`, `Array(s.utf8)` and
   `String(decoding:as: UTF8.self)` now work (`tests/run/string_bytes.swift`);
   the port has not moved to bytes yet. The port lexes `[Character]`, so
   positions are character indices, not byte offsets. Swift's characters
   are grapheme clusters, so `"\r\n"` is *one* `Character`, a trap the
   port fell into (an escaping function compared against `"\n"`).
2. ✅ **Slices**: `a[i..<j]`, `a[i...]` and the other ranges on arrays, where
   a copy behaves like Swift's `ArraySlice` (`Array(...)`, `String(...)`,
   `for`, `count`, `map`, ...; `tests/run/slices.swift`). Strings still need
   `String.Index`. The port builds substrings one character at a time.
3. ✅ **Overloading by parameter type**: `send(_: UInt8)` and `send(_: Int)`
   can now both exist, as functions and as struct and enum methods
   (`tests/run/overloads.swift`); not yet in classes.
4. ✅ **`Int(_:radix:)`** and **`Unicode.Scalar`** (`Unicode.Scalar(v)`,
   `.value`, `Character(scalar)`, `s.unicodeScalars`;
   `tests/run/unicode_scalars.swift`). The port now decodes `\u{1F600}`
   escapes like the Rust lexer, so the test covers every file.
5. ✅ **`indirect` enums**: `indirect enum` and `indirect case` work
   (`tests/run/indirect_enums.swift`); a boxed payload is stored as a
   one-element array, so every back end already knows how to count it.

Already there and enough for a compiler: enums with payloads and
`switch`, structs with `mutating` methods, `throws`/`try`/`catch`,
dictionaries, closures, protocols, generics on types, files and command
line arguments.

## Step 2: the parser (done)

[`parser.swift`](parser.swift) is `src/parser.rs` ported to tinyswift
(about 2,900 lines with its S-expression printer; the Rust file is 2,800). It parses whole files:
expressions (precedence climbing, unary and postfix operators, optional
chains, labeled and trailing-closure calls, range subscripts, string
interpolation, literals, `try`/`await`, casts, closures), types, every
statement (`switch` patterns, loops, `do`/`catch`, `defer`, labels), and
every declaration: functions (generics, `where` clauses, `async`, typed
`throws`, `inout`, `borrowing`/`consuming`, defaults, operators),
structs, classes, actors, enums (payloads, raw values, `indirect`),
protocols, extensions, `@Test` and `@_extern(c)` functions, and imports. It
also does the Rust parser's rewrites: access modifiers are read (with the
places they apply to) and dropped, nested types and type aliases are hoisted to the top level under
qualified names, computed properties become getter and setter methods,
`discard self` becomes a hidden flag, and a `for ... where` loop gets an
`if` that skips. The AST is a set of `indirect enum`s and structs.
[`parsedump/main.swift`](parsedump/main.swift) prints a file (`--items`),
statement lists (`--stmts`) or expressions as S-expressions.

`tests/selfhost.rs` requires the same tree from both parsers on the
corpus at four levels: every statement-level expression (about 3,000),
every statement at the top of a function body or file (2,400), every
function and method (420), and every whole file of the run tests, error
tests, examples and the port itself (285 of 287; the two others use
`consume`, which the port leaves out).

Built with `--backend=llvm`, the port lexes, parses and prints all 287
files concatenated (10,800 lines, 270 KB) in 110 ms; 150 ms built with C.

Writing the port turned up gaps in tinyswift, which are now closed:
`if case`, optional patterns, `T??` types, `for x in try f()`, and global
variables outside `main.swift`. The token tables are still static members
of an enum, written before globals worked there. The port also found a formatter bug: `tinyswift fmt`
refused to reindent a file whose string interpolations moved, since it
compared their source positions.

## Step 3: the type checker (done)

[`checker.swift`](checker.swift) ports the type checker for the scalar
core: `Int`, `Double`, `Bool` and `String` values, optionals and arrays
of them, global functions, `let`/`var`, assignment, `if`/`guard`/`while`/
`repeat`/`for` with bindings, and the operators, literals, interpolation,
`print`, `??` and `!` on those. Structs come too: stored properties
(annotated or inferred from their default values), memberwise and
declared initializers (which must set every property), methods,
`mutating`, `self`, and the rule that a struct may not contain itself.
So do enums with associated values and `switch`: case construction
(`.circle(r: 2)`, `Shape.none`) and the compiler's label errors, enum
methods and `self = .case`, patterns (case, binding, value, range and
optional patterns, labels, `where` guards), and the exhaustiveness check
through nested patterns. Classes too: synthesized and inherited
initializers, single inheritance with `override` checks, `super.init`
on all paths and `super` members, upcasts, `is`/`as?`/`as!`/`as`
with the unrelated-cast check, `===`, `weak`/`unowned` properties,
`deinit`, and property changes through `let` references. Protocols
too: method and property requirements, refinement and its cycles,
protocol extensions copied into conforming types, extensions of user
types and of `String` ([`builtinextensions.swift`](builtinextensions.swift)), and `Equatable` (synthesized `==`) and `CustomStringConvertible`
conformances. Computed properties (getters, setters, overrides, protocol
requirements) and enums with `Int` or `String` raw values come too,
and so do generic structs, enums and classes, checked once per
instance, local functions, `Character`, the sized integer types
(`UInt8` ... `Int64`, `Float`) with their conversions and literal
overflow checks, `Unicode.Scalar`, array slices, optional chaining,
`if case`, `import Foundation` (`String(contentsOfFile:encoding:)`,
`CommandLine.arguments`), operator functions, `Hashable` and
`Comparable` conformances, default argument values and overloading by
parameter type. A file the ported parser rejects gets the parser's
error, with the compiler's message. It follows `src/sema.rs` pass by pass:
function signatures, then top-level statements, then function bodies. It
gives the same verdict: "ok", or the first error with the same message,
place, notes and fix-its.
On anything else it gives up and reports what it lacks ("skip: ..."), and
[`checkdump/main.swift`](checkdump/main.swift) prints the verdict for each
file.

Much of the library is written in Swift inside the compiler
(`src/sema/stdlib.rs`): clocks, dates, files, JSON, `Set`, `String` and
number methods, tasks, streams, `Mutex`. The port reads the same sources:
`tinyswift library-source` prints them, `checkdump` takes that file as its
first argument, and [`library.swift`](library.swift) declares what a
program uses and turns `s.split(separator: ",")` and the like into the
library calls the compiler makes of them. Only the library's signatures
are checked, not its function bodies. Rules the compiler checks on
generated code (JSON coding, `CaseIterable`, `lazy`, `async let`) are
checked directly.

`tests/selfhost.rs` (`ported_checker_agrees`) requires the compiler's
verdict on every corpus file the port covers, and on the small programs
of `tests/selfhost_probes.txt`: "ok", or the first error as
`--diagnostics=json` shows it. That is every file today: about 780, 500 of
them with errors. The port still skips a few things that no file there uses.
`scripts/selfhost-fuzz.py` compares the two on programs of the corpus with
one token, name or line changed; about one in 1,000 gets a different first error.

The ownership checker (`struct Mover`) and the span checker (`struct
SpanWalk`) run after everything else, as in the compiler. The port's AST
carries no types, so both keep a `Checker` that follows along with the same
variables in scope and works out the types again; `CallRecord` is how it
tells them what a call resolved to.

**Modules and access levels.** `parseProgram` in
[`modules.swift`](modules.swift) turns a program's files into one: it finds
what each file's names mean by module, import and `private`, and renames
the declarations that would clash (`src/modules.rs`).
[`members.swift`](members.swift) does that for members of one name that
cannot see each other (`src/sema/members.rs`), and
[`accesslevels.swift`](accesslevels.swift) has the rules of
`src/sema/access.rs`. The compiler walks the program again to check them;
the port notes every use while it checks types, and reports the first one
that is not allowed. The test runs the programs of `tests/access` through
both. `checkdump --module` takes the files of dependencies too, as
`Name=file.swift`, before those of the module being built.

**Bootstrap.** `checkdump library.txt --module` with the sources of the
checker and `checkdump/main.swift` checks them as one module, as
the compiler builds them (only `main.swift` holds top-level code;
globals elsewhere are lazy, like static properties), and prints "ok".
The same test checks mutated copies and requires the compiler's error
for each, with its file, line and column.

**Positions.** The ported parser records where each token, name,
expression, statement, pattern and type starts, as an index into the
source's characters (`at`, and `nameAt` for the name of a member). A
`CheckError` thrown without a place of its own gets that of the innermost
expression or statement around it (`CheckError.within`), and `namePlace`
stands for that expression's `nameAt`. Only starts are recorded: the port
has no ends, notes or fixes.

## Step 4: lowering to tinyIR (done for itself)

`class Lower` ([`lower.swift`](lower.swift) and the four files next to it)
walks the checked syntax tree, asks the checker again for the types and
what each call resolved to, and prints tinyIR as text. The Rust compiler
optimizes that and generates code from it (`tinyswift build
--backend=cranelift program.tir`).

**It compiles itself.** The compiler (this directory and the parts of the
library it uses), built by the Rust compiler, compiles its own sources to
tinyIR. Built from that, it compiles the same sources to the same bytes.
`ported_compiler_builds_itself` in `tests/selfhost.rs` checks this, and
that the port's code for every run test prints what it should and stops
where it should.

How the code differs from what `src/ir/lower.rs` makes:

* The Rust compiler passes a struct as its fields. The port keeps structs,
  tuples, enums with payloads and optional numbers in counted objects,
  copied on write. It is simpler, and for this program, whose structs are
  large, faster: the front end compiles itself about ten times as fast when
  built by itself as when built by the Rust compiler, and the binary is much
  smaller. Small structs in tight loops will be slower.
* Every object starts with its count and the address of the function that
  destroys it, which also tells its type (`is`, `as?`, protocol calls).
* Retains, strings, arrays and dictionaries are in
  [`support.swift`](support.swift), Swift with a few `__ir` intrinsics, and
  [`support.tir`](support.tir) (and one of the two files for reference
  counts, below). Only what a program uses is compiled.

* Overlapping accesses are found on the finished code
  ([`access.swift`](access.swift)): every use of a global, a property or a
  captured variable is noted, and becomes a check only where a call in
  progress may reach another use.

The code for JSON coding is written as Swift source, as in the Rust
compiler ([`json.swift`](json.swift)), and `#if` is decided before parsing
([`conditional.swift`](conditional.swift)).

Tasks use the runtime the Rust compiler uses (`src/coro.rs`): each has its
own stack, and waits for another task, a continuation or a time while the
others run (in WebAssembly and the interpreter, `src/ir/suspend.rs` changes
the lowered program so that they can). A task that is suspended while it changes a property or a global
variable works on a copy, so the others find the old value.

Child tasks and detached ones run on several threads where the rules of
`src/sema/parallel.rs` allow it ([`parallel.swift`](parallel.swift)). Those
depend on everything a task can reach, so the program is lowered with all
tasks on one thread first, and again if one may move: with atomic reference
counts ([`parallel.tir`](parallel.tir) instead of [`one.tir`](one.tir)),
locks for actors, and an error slot for each thread.

Not lowered: C functions that take or return structs or function pointers,
`@_expose(wasm)` and volatile registers.

## Step 5: the command line tool (done)

[`driver/`](driver) is the `tinyswift` command in tinyswift. It reads the
options, the manifest and the files, runs the ported front end, reports
errors with their source lines, and hands the finished tinyIR to the Rust
compiler, which optimizes it, generates code and links. `build`, `run`,
`check`, `test`, `run-ir` and `emit-ir` work this way. It finds the packages
that a package needs, in directories, git repositories and registries, and has
the commands `new`, `add`, `update`, `publish` and `yank`. `fmt` is
[`driver/formatter.swift`](driver/formatter.swift), which works on the ported
lexer's tokens and gives the same result as `src/fmt.rs`. Errors are shown
by [`diagnostics.swift`](diagnostics.swift), as text or, with
`--diagnostics=json`, as JSON, both exactly as `src/diag.rs` shows them. A
`Diagnostic` has where the error starts and ends, its notes and its fix-its,
and `Sources` turns positions into files, lines and columns.

`lsp`, the language server, is
[`driver/languageserver.swift`](driver/languageserver.swift): it reads an
editor's messages, checks the package with its unsaved text and answers from
the last check that passed. The checker writes down the types of names in a
`TypeRecorder` for it, as `sema::check_source_types` does.
[`driver/symbols.swift`](driver/symbols.swift) finds declarations from tokens,
which also works in the middle of an edit, and
[`driver/jsonvalue.swift`](driver/jsonvalue.swift) reads and writes the
messages. It sends the same bytes as `src/lsp.rs`:
`serves_editors_the_same` in `tests/selfhost.rs` holds the same sessions with
both.

`mcp`, the tool server for AI agents, is
[`driver/toolserver.swift`](driver/toolserver.swift). It checks and formats
code itself. To run programs and tests, it compiles them to tinyIR and has the
Rust compiler interpret that with `run-ir --sandbox=N`: without files, input
or arguments, and for at most `N` basic blocks. A request with a program that
the port can't compile goes to `mcp` of the Rust compiler. The answers are the
same as those of `src/mcp.rs` (`serves_agents_the_same` in
`tests/selfhost.rs`).

`build --emit-library` makes a C library. [`exports.swift`](exports.swift)
checks the `@_cdecl` functions and writes the header, the same as the Rust
compiler's, and C source with the functions that C code calls. Those pass
structs on by address to tinyIR functions that `lowerExport` makes. The C
source goes to the Rust compiler in the tinyIR file (`source "..."`), with
the names of the exported functions (`export @f name`); `src/library.rs` has
the rest. `builds_libraries` in `tests/selfhost.rs` runs one C program with
the libraries of both compilers.

`import-c`, which declares a C header's functions for Swift, is
[`driver/cheader.swift`](driver/cheader.swift). It runs the C preprocessor, as
`src/cheader.rs` does, and writes the same declarations
(`imports_headers_the_same` in `tests/selfhost.rs`): a change to one must be
made in the other.

`build --emit-library` makes a C library. [`exports.swift`](exports.swift)
checks the `@_cdecl` functions and writes the header, the same as the Rust
compiler's, and C source with the functions that C code calls. Those pass
structs on by address to tinyIR functions that `lowerExport` makes. The C
source goes to the Rust compiler in the tinyIR file (`source "..."`), with
the names of the exported functions (`export @f name`); `src/library.rs` has
the rest. `builds_libraries` in `tests/selfhost.rs` runs one C program with
the libraries of both compilers.

`emit-c`, and `build`, `run` and `test` with `--backend=c`, use the C back end
in [`driver/cbackend.swift`](driver/cbackend.swift). The Rust compiler
optimizes the tinyIR and adds the runtime library and its C source
(`emit-ir --linked`); the port turns that into one C file and
[`driver/cbuild.swift`](driver/cbuild.swift) runs the C compiler. Unlike
`src/codegen_c.rs`, which makes C from the syntax tree, it works like
`src/llvm.rs`: one linear memory, variables for tinyIR's values and labels for
its blocks. The tests run every run test, task test and library through it.
Memory is 4 GiB of address space, of which only what is used takes room. On
hardware without virtual memory it is an array of `TS_MEMORY` bytes (1 MiB
unless `-DTS_MEMORY=...` says otherwise, and at least 128 KiB):
`scripts/embedded.sh` runs such a program on an emulated Cortex-M3.

`scripts/bootstrap.sh` builds the tool with itself:

```sh
scripts/bootstrap.sh
target/selfhost/bin/tinyswift run examples/fib.swift
```

The Rust compiler is called `tinyswift-backend` there, and
`$TINYSWIFT_BACKEND` names another one. What the port cannot do yet is given
to the Rust compiler with the same arguments, so every command and program
still works: `--no-alloc`, `--strict-memory-safety`, programs with volatile
registers and what else isn't lowered (below). With
`TINYSWIFT_ONLY_PORTED=1` that is an error instead, which is how the tests
make sure that the port did the work.

[`driver/system.swift`](driver/system.swift) calls the C library for
processes and directories. The driver found these gaps in tinyswift:
`Array.dropFirst()`, a `case` with several
patterns that each bind names in a tuple, `try?` on calls without a
result, and pointers to optional pointers. The language server found
`while let x = try f()`, `.indices` on arrays of the program's own types,
overloaded methods that differ only in a parameter's type, and `map` with a
closure that makes `.case(...)` values. It also reports nothing for a file
with imports from Wasm modules (`@_extern(wasm)`), which the port can't check.

## Next steps

1. What isn't lowered yet: C functions with structs or callbacks, Wasm
   exports, and volatile registers.
2. `--no-alloc` needs a lowering that keeps structs and optional numbers out
   of the heap.

The optimizer, the interpreter and the other back ends are in Rust, behind
tinyIR.
