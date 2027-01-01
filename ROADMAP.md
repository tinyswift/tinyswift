# tinyswift roadmap

## Vision

tinyswift is a compiled language that is a **strict subset of Swift**, aimed at
the space where people reach for Go or Rust today: command-line tools, network
services, systems code and embedded devices.

Every tinyswift program is a valid Swift program with the same meaning, so
code, knowledge and editors carry over both ways. What tinyswift adds is a
different set of trade-offs from the full Swift toolchain:

| Goal | What it means in practice |
| --- | --- |
| **Fast builds, like Go** | A single small compiler binary written in Rust, no LLVM required for debug builds. Target: 100k lines/second for a full debug build. |
| **Memory safety without a GC, like Rust** | Value types by default, automatic reference counting for classes, Swift 6 ownership (`~Copyable`, `borrowing`, `consuming`) and exclusivity checks. No garbage collector, no undefined behavior in safe code, overflow and bounds checks on by default. |
| **One static binary, easy cross-compilation** | `tinyswift build --target aarch64-linux` should just work, like `GOOS=linux go build`. |
| **Small enough for microcontrollers** | A no-allocation mode in the spirit of Embedded Swift, for MCUs with kilobytes of RAM. |
| **Runs on the web** | WebAssembly 3.0 (GC, tail calls, exceptions) and WASI 0.2 components as first-class targets. The compiler itself compiles to Wasm for a browser playground. |
| **Built for humans and AI agents** | Swift-quality diagnostics with fix-its, also as machine-readable JSON; a language server from day one; one formatter; a deterministic, reproducible build. |

### Why a subset of Swift?

Swift already has a modern design that sits between Go and Rust: value
semantics, optionals instead of null, enums with payloads, protocols with
generics, `async`/`await` with structured concurrency and data-race safety
checks, and (since Swift 5.9/6) ownership control. What holds it back outside
Apple platforms is mostly the toolchain: large downloads, slow builds, heavy
runtime and a big standard library. tinyswift keeps the language and replaces
the toolchain.

### Non-goals (for now)

* Objective-C interop, `@objc`, macros.
* Source compatibility with Apple frameworks (Foundation, SwiftUI).
* Full ABI compatibility with `swiftc`-compiled libraries.

## Architecture

```
source ─▶ lexer ─▶ parser ─▶ AST ─▶ type checker ─▶ (M3) tinyIR ─▶ backends
                                                       │
                     ┌───────────────┬─────────────────┼────────────────┐
                     ▼               ▼                 ▼                ▼
                 C (today)     Cranelift (M5)    WebAssembly (M4)   LLVM (M8,
                 any C cc,     fast native        direct binary      release
                 MCUs          debug builds       emission           builds)
```

The C backend exists first because it gives working native binaries on every
platform, including microcontrollers, with almost no code. It stays as the
portability backend once the others land.

## Milestones

Status: ✅ done · 🚧 in progress · ⏳ planned

### M0 — Foundations ✅

* Lexer with nested comments, string interpolation, unicode escapes, numeric
  literals (hex, octal, binary, `_` separators, exponents).
* Recursive-descent parser with Swift operator precedence (non-associative
  comparisons) and newline-sensitive statement separation.
* Type checker: `Int`, `Double`, `Bool`, `String` literals, `let`/`var`,
  argument labels, overloading by label, literal type inference
  (`let d: Double = 1`), no implicit numeric conversions, missing-return
  checks.
* Control flow: `if`/`else if`/`else`, `while`, `for i in a..<b` / `a...b`,
  `break`, `continue`, `do { }` scopes, early `return`.
* Built-ins: `print` (with `separator:`/`terminator:`), `Int(_:)`,
  `Double(_:)`, `abs`, `min`, `max`, `precondition`, `fatalError`.
* Swift runtime semantics: trapping integer overflow, division by zero, range
  checks; Swift-compatible `Double` printing.
* C backend, `tinyswift run/build/check/emit-c`, JSON diagnostics.
* Test suite (run tests with golden output, trap tests, diagnostic tests) and CI.

### M1 — Values and types ✅

* ✅ `struct` with stored properties (with defaults), memberwise
  initializers, methods, `mutating` methods, implicit `self`, value
  semantics, Swift-style printing (`Point(x: 1.0, y: 2.0)`).
* ✅ `guard ... else`, `repeat ... while`.
* ✅ `enum` with `Int`/`String` raw values (`rawValue`) and associated
  values; `switch` with exhaustiveness checking, enum case patterns,
  `let`/`var` bindings, value and range patterns, multiple patterns per
  case, `where` clauses, `default`; the same patterns in conditions
  (`if case .rect(let w, let h) = s`, `guard case`, `while case`);
  optional patterns (`.some(let x)`, `let x?`, `nil`, `.none`) with nested
  exhaustiveness checking, and `.some(x)`/`.none` values; tuple
  patterns (`case (0, let y):`, `switch (a, b)`); implicit
  member expressions (`.north`); methods on enums; automatic `==` for enums
  without associated values.
* ✅ Optionals: `T?`, `nil`, implicit wrapping, `if let` / `guard let` /
  `while let` (including the `if let x` shorthand and mixed condition
  lists), `??`, `!`, optional chaining with flattening, `==` with `nil`,
  `Enum(rawValue:)`, Swift-style printing (`Optional(5)`, `nil`).
* ✅ Tuples: labeled and unlabeled tuple types and literals, `.0` / `.label`
  access and assignment, `let (a, b) = t` destructuring, tuple returns.
* ✅ Ternary `c ? a : b`.
* ✅ Computed properties (get-only, `get`/`set`, `set(name)`), custom
  `init` (replacing the memberwise one, `self.init(...)` delegation,
  definite-initialization check, `let` fields set in `init`, enum inits
  assigning `self`), `static` stored properties (lazily initialized like
  Swift's), `static` methods and computed properties, `Self`, `typealias`,
  implicit returns from single-expression bodies.
* ✅ Subscripts (`subscript(x: Int, y: Int) -> T { get set }`, labeled
  `subscript(row r: Int)`, overloads by parameter type) in structs,
  classes, enums and generic types, with `g[x, y] = v`, `g[i] += 1` and
  `p[0].x = 1`. They can be `static` or generic, and have default
  arguments. `try` may also appear in any condition of an `if` or `guard`.
* ✅ Ranges as values: `let r = 2..<5`, `Range<Int>`, `ClosedRange<String>`
  (`count`, `contains`, `isEmpty`, bounds, printing), `Array(0..<n)`,
  `(0..<n).map { ... }`, `for i in (0..<n).reversed()`, and
  `stride(from:to:by:)` / `stride(from:through:by:)`; a user `Sequence`
  also gets the array methods (`map`, `filter`, `reduce`, ...) and
  `S.Element`. Only integer ranges so far.
* ✅ Closure capture lists: `{ [x, total = a + b, self] in ... }` copy the
  values when the closure is made; `[weak self]`, `[weak x]` and
  `[unowned x]` hold the reference in a box (a zeroing weak reference for
  `weak`), with `guard let self = self` / `guard let self` in the body.
* ✅ Assignments through optional chains (`self?.count += 1`,
  `p?.x = 4`, written back for structs) and optional calls
  (`onTick?()`, `f?(x)`).
* ✅ Non-escaping closures (passed directly for a parameter that is not
  `@escaping`, including the array methods) may use `inout` parameters;
  the function works on a copy written back when it returns. The same
  holds for `self` in a mutating method (`xs.forEach { total += $0 }`).
* ✅ Operators as function arguments (`xs.reduce(0, +)`,
  `xs.sorted(by: >)`) and typed tuple patterns
  (`let (a, b): (Int, String) = ...`).
* ✅ A string's sequence methods (`s.map`, `s.filter` (a string),
  `s.enumerated()`, `s.sorted()`, `s.contains(where:)`, ...), and closures
  whose body is a closure (`{ x in { y in x + y } }`).
* ✅ Multi-statement closures infer their result type from the first
  `return` (`xs.map { x in let y = x * 2; return y + 1 }`; in
  `compactMap` it is made optional, so a later `return nil` works), and
  `[1.5, 2].reduce(0, +)` takes the integer literal as a `Double`.
* ✅ Labeled statements (`outer: for`, `break outer`, `continue outer`, labeled
  `if`/`switch`/`do`), `for ... where`.
* ✅ Integer types `Int8`…`Int64`, `UInt`, `UInt8`…`UInt64`, and `Float`, with
  contextual literal typing and compile-time literal range checks; trapping
  conversions (`Int8(x)`), `init(truncatingIfNeeded:)`; `&+ &- &*` wrapping
  operators; `& | ^ ~` and Swift's smart shifts `<< >>` plus masking shifts
  `&<< &>>`; compound forms; `.min`, `.max`, `.bitWidth`, `.pi`,
  `.infinity`; Swift-exact `Float` printing.
* ✅ Nested (local) functions, including recursion and overloads.

### M2 — Collections, strings and memory ✅

* ✅ `Array<T>` with copy-on-write value semantics: literals (element type
  inferred or from context), `[T]()`, `[T](repeating:count:)`, bounds-checked
  subscripts that update nested elements in place (`grid[r][c] = 1`,
  `items[i].count += 1`), `append`/`insert`/`remove(at:)`/`removeFirst`/
  `removeLast`/`popLast`/`removeAll`/`swapAt`, `+`/`+=`, `==`, `contains`,
  `firstIndex(of:)`, `sorted()`/`sort()` (stable), `min()`/`max()`,
  `reversed()`, `joined(separator:)`, `first`/`last`/`count`/`isEmpty`, and
  `for x in a`, `for (i, x) in a.enumerated()`, `for i in a.indices`.
  Structs may contain arrays of themselves.
* ✅ `Dictionary<K, V>` with copy-on-write value semantics: an
  insertion-ordered open-addressing hash table. Literals (`[:]` with
  context), `[K: V]()`, `d[k]` (optional), `d[k] = v` / `d[k] = nil`,
  `d[k, default: x] += 1` and `d[k, default: []].append(x)` updated in place,
  `removeValue(forKey:)`, `updateValue(_:forKey:)`, `removeAll()`, `keys`,
  `values`, `count`, `isEmpty`, `==`, and `for (k, v) in d`. Keys may be
  integers, `Bool`, `String` or payload-free enums (until `Hashable` arrives
  with protocols in M3). `x == nil` now works for any optional.
* ✅ Function types and closures: `(Int) -> Int`, `{ (x: Int) -> Int in }`,
  `{ x in x * 2 }`, `$0`, trailing closures (also for a labeled last parameter, as in
  `t.keep { $0 > 1 }` for `keep(where:)`, and memberwise inits), single-expression returns and
  result inference, functions as values, closures in properties and arrays.
  Captured `let`s are copied; captured `var`s live in a shared heap box, so
  closures and their scope see each other's changes, like Swift. Closure
  environments are reference counted. Arrays gained `map`, `compactMap`,
  `filter`, `reduce`, `forEach`, `sorted(by:)`, `sort(by:)`,
  `contains(where:)`, `first(where:)`, `firstIndex(where:)`, `allSatisfy`
  and `removeAll(where:)`.
* ✅ Local functions use the variables of the functions around them
  (including `self`, `inout` parameters and noncopyable values) and can be
  passed as values. Callers pass the variables along as hidden parameters,
  so a call allocates no closure; a captured `var` lives in the same box as
  one that a closure captures. A variable must be initialized where the
  function is called.
* ✅ Reference-counting runtime: retain on store, release at scope exit
  (including `break`/`continue`/`return`/labeled jumps), +0 arguments and
  +1 returns like Swift, and a per-statement autorelease pool for
  temporaries. Every test runs under ASan/UBSan in CI.
* ✅ Real `String` values: heap UTF-8 storage, `+`/`+=`, interpolation
  anywhere, `==`/`<`, `count`, `isEmpty`, `hasPrefix`/`hasSuffix`,
  `uppercased()`/`lowercased()`, `String(x)`, `String(describing:)`,
  `String(repeating:count:)`.
* ✅ Unicode-correct text: `Character` is one extended grapheme cluster
  (UAX #29, Unicode 15.1 tables generated by `scripts/gen_unicode.py` and
  emitted only into programs that need them), so `count`, `for c in s`,
  `first`/`last`, `Array(s)`, `reversed()` and `split(separator:)` agree with
  Swift on accents, Hangul, flags and emoji ZWJ sequences. `Character` has
  `isLetter`, `isNumber`, `isWhitespace`, `isUppercase`, `isLowercase`,
  `isPunctuation`, `isNewline`, `isASCII`, `asciiValue`, `wholeNumberValue`
  and works as a dictionary key. Also `String(chars)`, `s.append(_:)`,
  `s.contains(_:)`, and parsing with `Int("42")`/`Double("2.5")` (optional
  results, checked for range).
* ✅ `class`: reference semantics on the ARC runtime, `init`/`deinit`
  (`deinit` runs before the properties are released, like Swift), `===`/`!==`,
  zeroing `weak var` properties (through a per-object side box), `unowned`
  properties, a synthesized `init()` when every property has a default, and
  `var x: T?` properties that start as `nil` (in structs too).
* ✅ Single inheritance: `override` (checked like Swift), dynamic dispatch
  through per-method dispatch functions that switch on the object's class,
  `super.method()`/`super.init(...)`/`super.property`, inherited initializers,
  deinit chains from subclass to root, implicit upcasts (also `T?` and in
  `===`), and `is`/`as`/`as?`/`as!` casts that check the runtime class.
  Superclasses can be instances of generic classes (`class Names:
  Stack<String>`, `class Sorted<T: Comparable>: Stack<T>`). `Self` is the
  class of the object in inherited members, too, and `class func` and `class
  var` can be overridden: subclasses get copies of the members that depend on
  it. `final` classes and members are enforced, and an override may return a
  subclass. Not yet: calling an initializer of the superclass that depends on
  `Self`, and overriding generic methods.
* ✅ Allocation-free mode (`--no-alloc`): a check after type checking rejects
  every construct that can reach the heap (array/dictionary literals, class
  instances, capturing closures, string interpolation, concatenation and
  string-building methods), each with a diagnostic at the offending
  expression. What is left (structs, enums, tuples, optionals, string
  literals, non-capturing closures) never calls `malloc`, and the runtime is
  built with `TS_NO_ALLOC`, so any allocation that slipped through would trap.

### M3 — Generics, protocols and an IR ✅

* ✅ Generic functions (`func f<T: Comparable>(...)`, `where` clauses),
  compiled by monomorphization: each call infers its type arguments from the
  arguments (closures last, so `map(xs) { $0 * 2 }` works) or the expected
  result type, checks the `Equatable`/`Hashable`/`Comparable` constraints,
  and gets a specialized copy, shared by all calls with the same types.
  Generic bodies are checked per instance for now; checking them once
  against their constraints comes with protocols.
* ✅ Generic structs, classes and enums (`Stack<Element>`, `Pair<A, B>`,
  `Either<L, R>`, `final class Node<T>` with `Node<T>?` links): one concrete
  type per argument list, created on first use from a type annotation,
  `Stack<Int>()`, `Either<Int, String>.left(1)`, or inferred from
  initializer arguments (`Pair(first: 1, second: "one")`). Instances print
  like Swift (`Stack<Array<Int>>(...)`, `main.Node<Swift.Int>`), and
  `Array<T>`/`Optional<T>`/`Dictionary<K, V>` spellings work.
* ✅ Generic types inside generic types (`Tree<Int>.Pair<String>`), which use
  the parameters of both, and generic type aliases as members of types,
  protocols and extensions (`typealias Pairs<T> = [(Item, T)]`).
* ✅ Generic methods (`func map<U>(_ f: (Element) -> U) -> Stack<U>`,
  `static func make<T>(...)`) of structs, enums and generic types,
  instantiated per call like generic functions, also when called without
  `self.`. Not yet in classes, and no generic initializers.
* ✅ Protocols, resolved statically: method, static method, initializer
  and `{ get }`/`{ get set }` property requirements, protocol inheritance,
  conformance in the declaration or in an extension, protocol extensions
  whose members are copied into every conforming type (default
  implementations and extra methods, checked with the concrete `Self`),
  user protocols and classes as generic constraints (`<S: Shape>`,
  `where T: P`, `<A: Animal & Loud>`), and
  Swift's "does not conform" errors with the missing requirement.
* ✅ Operator functions (`static func + (lhs: V, rhs: V) -> V`, global ones
  too) and the standard protocols: `Equatable` (`==` synthesized for structs
  and enums with associated values, or a global `==` of the type;
  `!=` derived), `Comparable` (from `<`:
  `>`, `<=`, `>=`, `sorted()`, `max()`), `Hashable` structs as dictionary
  keys, with Swift's "preventing synthesized conformance" diagnostics.
* ✅ `CustomStringConvertible`: `print`, string interpolation and nested
  printing use a stored or computed `description` (dispatched dynamically
  for class hierarchies).
* ✅ Extensions of structs, classes, enums and generic types: methods,
  computed properties, static members and initializers (a struct keeps its
  memberwise initializer when the extra ones come from an extension).
* ✅ Extensions of `String`, `Character`, `Bool` and the numbers: methods,
  computed properties, subscripts (also by `Int` and `Range<Int>`), static
  members, initializers, operators, nested types and conformances to the
  program's own protocols, whose requirements the type's built-in members
  can meet. An extension's member may share a built-in one's name: it is
  used where it accepts the arguments (`src/sema/builtin_extensions.rs`).
* ✅ Extensions of `Array`, `Dictionary` and `Optional`, in the same way:
  the members are made for each list of type arguments, like those of
  generic types. Initializers too (`Array(twice: 3)`, `[Int](twice: 3)`).
* ✅ Constrained extensions: `extension Array where Element: Comparable`,
  `where Element == Int`, `where Element.Item: P`, `extension [Int]`,
  `extension Stack<Int>` and `where` on a single method or initializer.
  Conditional conformances (`extension Stack: Equatable where Element:
  Equatable`), and protocol extensions with `where Self: P` or `where Item
  == Int`. An instance has the members whose requirements its type
  arguments meet; using another gives Swift's error
  (`src/sema/constraints.rs`). `Numeric`, `BinaryInteger`,
  `FloatingPoint` and Swift's other number protocols can be used as
  constraints. Missing: choosing between two members of the same name by
  their constraints (except for what a protocol requires), conforming to
  the number protocols, and `T.zero`.
* ✅ Multi-line string literals (`"""`): the closing delimiter's
  indentation is removed from every line, with Swift's errors for lines
  that lack it, and `\` at a line's end joins it to the next. Raw
  literals (`#"\d"#`, `##"""`), whose escapes need as many `#`.
* ✅ Default argument values (`func f(x: Int, scale: Int = 1)`) for
  functions, methods, initializers and generic functions; each call that
  leaves an argument out gets its own copy of the default.
* ✅ Variadic parameters (`func sum(_ xs: Int...)`, an array in the body)
* ✅ Parameter packs (`func f<each T>(_ x: repeat each T)`), of functions,
  methods, initializers, subscripts, structs, classes and aliases, with
  `for x in repeat each xs`: one copy for each number of elements in use
* ✅ `KeyValuePairs`, `ContiguousArray`, `AnyHashable`, `TextOutputStream`
  with `print(to:)`, and `@available(*, unavailable)`
  and the standard `Result<Success, Failure>` (`get()`, `map`, `mapError`,
  `flatMap`); `throw .case` in a `throws(E)` function.
* ✅ A dictionary's `Sequence` methods over `(key:, value:)` pairs
  (`sorted(by:)`, `map`, `reduce`, `min(by:)`, ...), `min(by:)`/`max(by:)`
  on arrays, and protocol-extension members on `any P` values (called
  through the witness table, so a conforming type's own version wins where
  Swift would call the extension's).
* ✅ `Task.sleep(for:)`/`(nanoseconds:)` (waits on the clock, since tasks run
  one after another), `Task.isCancelled`, `Task { }` with no result,
  `@MainActor`, `nonisolated` actor members,
  `sending` parameters (no region checks yet), `try? f()` statements on
  calls with no result.
* ✅ `lazy var`; `String` `dropFirst`/`dropLast`/`prefix`/`suffix`
  (as `String`s, where Swift has `Substring`s), `starts(with:)`,
  `replacing(_:with:)`, and with Foundation `trimmingCharacters(in:)`,
  `replacingOccurrences(of:with:)`, `components(separatedBy:)`.
* ✅ Members of all number types, written in Swift once for both compilers
  (`src/sema/numbers.swift`): `magnitude`, `addingReportingOverflow(_:)` and
  its relatives, `byteSwapped`, `advanced(by:)`, `init(exactly:)`,
  `init(bitPattern:)`, `nextUp`, `ulp`, `exponent`, `significand`.
* ✅ `Double` `rounded()`/`rounded(_:)`, `squareRoot()`,
  `truncatingRemainder(dividingBy:)`, `isNaN`/`isInfinite`/`isFinite`/
  `isZero`, `magnitude`, `description`; `Int` `isMultiple(of:)`,
  `signum()`, `quotientAndRemainder(dividingBy:)`, `String(n, radix:)` of every kind of integer;
  Foundation's `floor`, `ceil`, `round`, `sqrt`, `pow`, `sin`, ... (in Wasm
  only those with instructions: `floor`, `ceil`, `round`, `trunc`, `sqrt`).
* ✅ Random numbers (`Int.random(in:)`, `Double.random(in:)`,
  `Bool.random()`, `randomElement()`, `shuffled()`, `shuffle()`; splitmix64
  seeded from the clock), `split(separator:maxSplits:omittingEmptySubsequences:)`
  and `split(whereSeparator:)`.
* ✅ `RandomNumberGenerator`: with a generator of the program, `random(in:using:)`,
  `shuffle(using:)` and the others give the same numbers as in Swift.
  `multipliedFullWidth(by:)`, and `T.Magnitude` in generic code.
* ✅ Errors with a type in function types and closures (`() throws(E) -> T`),
  also where a generic function works out `E`; `throws(Never)` cannot throw.
* ✅ Foundation's `Data` holds bytes: slices that keep their indices, base64,
  everything a collection has, and base64 text in JSON.
* ✅ `CollectionDifference` (`difference(from:)`, `applying`,
  `inferringMoves`), and what a `Character` is (`isSymbol`,
  `isCurrencySymbol`, `hexDigitValue`, ...).
* ✅ Tuples convert between types with and without labels, and compare up to
  six elements.
* ✅ `weak` and `unowned` properties of structs. (A program that changes an
  `unowned let` is not rejected yet.)
* ✅ Enums whose raw values are of any type that a literal can make
  (`UInt8`, `Double`, `Character`, types of the program), default
  values in the payloads of cases, `if let x: T = v`.
* ✅ `case let s as any P where ...:` in `switch`, `catch` and `if case`.
* ✅ `a? += b` changes what an optional holds. Arrays take a range that is a
  value (`a[r]`, `a[r] = xs`), and `RangeExpression` has `relative(to:)`.
  (`any RangeExpression<Int>` has no members yet.)
* ✅ `case 1?:` and `case "a":` for optional values, `type(of:)` and
  `Self.self` of objects whose class has subclasses,
  `isKnownUniquelyReferenced`, `weak` and `unowned` variables outside of
  types.
* ✅ Strings are equal when they show the same text (`"\u{e9}" ==
  "e\u{301}"`), also as keys, in `contains`, `hasPrefix` and `hasSuffix`,
  and in the order of `<`.
* ✅ The start value of `reduce(0) { $0 + $1.price }` takes its type from the
  closure, `filter` gives an array where one is wanted, closures given to
  initializers of generic types get their parameters' types from the other
  arguments, `some P` in initializers and subscripts, and array literals of
  tuples with `.member`, `[]` or `nil` in them.
* ✅ Foundation's `URL`, `URLComponents`, `URLQueryItem`, and percent
  encoding of strings. (No domain names outside ASCII; `URL` does not ask the
  file system whether a path is a folder.)
* ✅ Initializers as values: `Int.init`, `Box.init` and `Set.init` given to
  generic functions. Default values may stand before a trailing closure.
* ✅ Sets with sequences (`isSubset(of:)`, `symmetricDifference`, ...) and as
  keys, C strings (`withCString`, `String(cString:)`), `print(to:)`,
  `unsafeBitCast` and `withoutActuallyEscaping`.
* ✅ More of Foundation: `Decimal`, `NSDecimalNumber`, `NumberFormatter`,
  `Calendar`, `DateComponents` and `DateFormatter`, `ProcessInfo`, `NSLock`.
* ✅ Regular expressions: `/(\w+)=(\d+)/` and `#/.../#` with typed and named
  groups, `Regex(text)` at run time, and the methods of strings that take
  one (`firstMatch(of:)`, `matches(of:)`, `replacing`, `split`, ...). The
  literals become plain code before parsing (`src/regex.rs`), and what
  matches them is Swift for both compilers (`src/sema/regex.swift`).
  Not yet: looking behind.
* ✅ Static members of protocols where `Self` is known (`show(.warning)` for a
  generic parameter, `any P` or `some P`), also generic ones.
* ✅ More of Foundation: `JSONSerialization` (`src/sema/json_objects.swift`),
  `NSError` and its relatives (`ns_errors.swift`), `NSRegularExpression`,
  `NSString` and `NSRange` (`ns_regex.swift`, `ns_strings.swift`),
  `formatted()` dates and durations.
* ✅ Built-in types in a program's protocols: `extension Double: Ring {}`
  where `Ring` asks for `*`, `zero` or `init(_: Int)`, `extension Array:
  Container {}` (`src/sema/forwarding.rs`).
* ✅ Names with their module (`Swift.max`, `Foundation.pow`), protocols that
  only actors conform to.
* ✅ `RegexBuilder`: `Regex { ... }` with `Capture`, `TryCapture`, `OneOrMore`,
  `ChoiceOf`, `Reference`, `CharacterClass`, `Anchor` and the rest
  (`src/sema/regex_builder.swift`). Not yet: `CustomConsumingRegexComponent`.
* ✅ `DispatchQueue`, `DispatchGroup`, `DispatchSemaphore`, `Thread` and the
  locks. Jobs are tasks that take turns on one thread: they never run at the
  same moment, and one that waits in a loop for another
  (`while !done {}`) waits forever.
* ✅ `Mirror` and `dump`: the parts of any value, `CustomReflectable`,
  `descendant`, superclasses. The compiler writes them for the types that a
  program shows, so nothing is paid by others.
* ✅ `lazy` properties of structs, and settable properties whose getter
  changes the value (`mutating get`).
* ✅ `T` from a value and an optional is the optional; `Any?` and `[Any]` as
  `Any`; `@retroactive`.
* ✅ Patterns that `~=` decides: own operators, ranges in variables, and ranges of `Unicode.Scalar`.
* ✅ `Hasher`, `hash(into:)` and `hashValue`: types can write their own, and
  use enums with payloads, optionals, arrays, dictionaries and classes as
  keys. The compiler clones the hash function per type, so keys that do not
  write their own cost what they did before.
* ✅ `RawRepresentable`, `OptionSet` and the `ExpressibleBy...Literal`
  protocols, written in Swift for both compilers (`src/sema/literals.swift`).
  Types with a raw value are compared and hashed by it. Interpolations of
  the program's own (`appendInterpolation(_:width:)`), and types of its own
  that a string with interpolations makes (`src/sema/interpolation.rs`).
* ✅ `@main`, `#line`, `#function`, `#file`, `#fileID`, `#filePath` and
  `#column` (as a default argument, the caller's), `()` as a value of type
  `Void`, and Swift's rules for what a `rethrows` function may throw.
* ✅ `debugPrint`, `debugDescription` and `String(reflecting:)`,
  `StaticString`, `Optional(x)`, `callAsFunction`.
* ✅ `Substring`, which shares its string's text and indices, and
  `StringProtocol` (`src/sema/substring.swift`); `_read` and `_modify`.
* ✅ Generic functions inside functions, unless they use variables of the
  function around them; `@dynamicCallable`; `try if` and `await switch`.
* ✅ `AdditiveArithmetic`, `Numeric` and `SignedNumeric`; operators that a
  superclass has; tuples compared with `<`.
* ✅ `lazy` sequences, and `prefix`, `first`, `contains` and others that stop
  early, for sequences without an end (`src/sema/more.swift`).
* ✅ `uppercased()` and `lowercased()` for all of Unicode, from tables that
  `scripts/gen_cases.py` makes (`src/sema/cases.swift`).
* ✅ `LocalizedError`, `range(of:options:)`, `compare` and `CharacterSet` of
  Foundation; `task.result`.
* ✅ `reduce(into: [:]) { ... }`: what the closure does says which type the
  empty literal has (`src/sema/accumulators.rs`).
* ✅ Cancelling tasks: `cancel()` and `cancelAll()` reach child tasks, a
  sleeping task wakes with a `CancellationError`, `withTaskCancellationHandler`
  runs its handler, a stream that a cancelled task waits for ends, and an
  `async let` that nobody waited for is cancelled. The runtime tells which
  task runs (`ts_co_current`) and parks one for a time (`ts_co_park_for`).
  Not yet: ending a wait for a file descriptor.
* ✅ `map`, `filter`, `prefix`, `reduce` and the others of `AsyncSequence`,
  for every sequence that conforms and in extensions of the protocol
  (`src/sema/async_sequences.swift`); `some AsyncSequence<Int, Never>`;
  streams with `bufferingPolicy:`, `init(unfolding:)` and what `yield` says.
* ✅ `@TaskLocal` values, which child tasks get and detached ones don't
  (`src/sema/task_locals.swift`).
* ✅ `@globalActor` types and `MainActor.run`: all of them are the main actor
  here, so their code never overlaps. `Clock` types with `sleep(until:)` and
  `measure`, `TaskPriority` (which has no effect), discarding task groups.
* ✅ Casts of any value: `x as? Int`, `case let n as Int` for an `x: T`.
* ✅ Getters that are `async`, `throws` or `mutating`, `nonmutating set`,
  computed local variables, `async` initializers, several trailing closures.
* ✅ `if let (a, b) = x`, `for case`, `for x: T in` and nested patterns in
  loops; `copy x`, `Swift.Int`, `#warning` and `#error`.
* ✅ `Set<Element: Hashable>` (a library struct over a dictionary): literals
  (`let s: Set = [1, 2]`), `Set(sequence)`, `insert`/`remove`/`contains`,
  union/intersection/subtracting/symmetricDifference (and the `form`
  versions), subset/superset/disjoint tests, `filter`, iteration and the
  sequence methods (on a variable or property receiver).
* ✅ Foundation's `String(format:)`: `%d %i %u %x %X %o %f %F %e %E %g %G %s
  %@ %c %%` with flags, width, precision and length modifiers, rounding
  like C (from each double's exact decimal expansion).
* ✅ `AsyncStream` / `AsyncThrowingStream` (`makeStream(of:)`,
  `onTermination`, `finish(throwing:)`); the consumer waits for each element.
* ✅ Library methods on call receivers (`s.filter { .. }.sorted()`);
  dictionary `mapValues`, `compactMapValues`, `filter`.
* ✅ `String.Index` (`startIndex`, `endIndex`, `index(after:)`,
  `index(_:offsetBy:limitedBy:)`, `distance`, `firstIndex`, `lastIndex`,
  `s[i]`, index ranges, `prefix(upTo:)`, `suffix(from:)`), Foundation
  `capitalized`, `Optional.map`/`flatMap`, `Range<Double>` annotations.
* ✅ `zip`, array `flatMap`, `lastIndex(of:)`, `lastIndex(where:)`,
  `last(where:)`, `max`/`min` of any `Comparable`, `CaseIterable` enums.
* ✅ Integer `leadingZeroBitCount` / `trailingZeroBitCount` /
  `nonzeroBitCount` / `bitWidth`, `init(clamping:)`, `Double.bitPattern`,
  `Double(bitPattern:)`, `Double.sign`, floating-point `stride`, variadic
  `max`/`min`, ranges of `Double` (`0.0...1.0`: `contains`, bounds, `clamped`).
* ✅ Hexadecimal float literals (`0x1.8p3`, `0x1p-52`); `Double.ulpOfOne`,
  `leastNormalMagnitude`, `leastNonzeroMagnitude`.
* ✅ `Sequence`/`IteratorProtocol`: `for x in seq` over user types through
  `makeIterator()` and `next()` (or a type that is its own iterator).
* ✅ Tuple assignment (`(a, b) = (b, a + b)`).
* ✅ `defer`: runs on every exit from its scope (end of block, `return`,
  `break`, `continue`), in reverse order, before the scope's locals are
  released; control flow may not leave a `defer` body.
* ✅ `some P`: opaque result types (`func make() -> some Shape`, also on
  methods and computed properties), inferred from the body's return
  statements, which must agree on one underlying type; `some P` parameters
  as shorthand for generic parameters (`func draw(_ s: some Shape)`).
  Also for variables and stored properties, and as what an associated type
  is (`var body: some View` where `View` asks for a `Body`).
  Callers currently see the underlying type rather than an opaque one.
  In generic functions, generic types and protocol extensions, each instance
  has its own; members of generic types are looked at when they are used,
  since `func framed() -> some Shape { Framed(self) }` would never end.
* ✅ `any P` existentials (also written as a bare protocol name): a counted
  box plus a witness table per concrete type, so heterogeneous arrays,
  optionals and stored properties work; protocol requirements are called
  through the table, the value prints as its dynamic type, and `is`,
  `as?`, `as!` inspect the dynamic type. Protocols with `Self` or
  associated type requirements, mutating requirements and settable
  properties, members of protocol extensions, casts between protocols,
  `AnyObject` and `any P & AnyObject` values, `weak` ones, and passing an
  `any P` to a generic parameter (implicit opening). `any Store<Int>` says
  what associated types are, so members that mention them can be used, and
  an `any Collection<Int>` has the methods of a sequence. Tuples and
  functions can be an `Any` and be cast back; a cast that would change an
  element's type is an error for now. Not yet: `type(of:)` on an `any P`.
* ✅ `AnySequence`, `AnyIterator`, `sequence(first:next:)`,
  `sequence(state:next:)`, `repeatElement`, `Identifiable` and
  `ObjectIdentifier`; `removeAll(where:)`, `replaceSubrange` and
  `removeSubrange` of a `String`; `Dictionary` as a `Collection`, with
  indices that hold the pairs (`startIndex` copies them, later ones share).
* ✅ Types of protocols as values (`any P.Type`, `type(of:)` of an `Any`),
  with static members, initializers, casts and `==`
  (`src/sema/metatypes.rs`); `ObjectIdentifier` of a type.
* ✅ Chains that start with a member of the type they give
  (`let c: Color = .red.darker()`), local `lazy var`, closures called on the
  spot that take their result type from the context, `dynamic`,
  `@concurrent` and other markers that change nothing here.
* ✅ `associatedtype` (with protocol constraints): bound by a nested
  `typealias` or inferred from the members that satisfy requirements;
  `C.Item` in generic signatures and bodies, `where C.Item == T` and
  `where C.Item: P`, and associated types used in protocol extensions.
* ✅ Nested types: structs, enums and classes declared inside other types
  (and their extensions, `extension Outer.Inner`), named unqualified
  inside the enclosing types and as `Outer.Inner` elsewhere; values print
  as Swift prints them. Not yet inside generic types.
* ✅ `inout` parameters: `&x`, `&s.field`, `&array[i]` passed as pointers
  to the caller's storage, also for generic and method parameters, with
  Swift's static exclusivity check for overlapping arguments.
* ✅ tinyIR foundation (`src/ir/`): a typed SSA IR with block parameters
  instead of phis, built directly from the AST with Braun et al.'s SSA
  construction; a verifier; constant folding, branch folding, unreachable
  block and trivial-parameter removal, dead code elimination; and a
  reference interpreter (`tinyswift run-ir`) that the test suite runs on
  every program inside the IR's subset and diffs against the C backend.
  The subset is the scalar core: integers, floats, `Bool`, functions,
  globals, loops, labeled jumps, traps and `print`.
* ✅ tinyIR value types: structs, tuples, enums (with payloads and integer
  raw values) and optionals of scalars are split into scalar SSA values
  (scalar replacement of aggregates), so they never touch memory.
  Functions return several values; `inout` parameters and `mutating`
  methods use Swift's copy-in/copy-out model, returning final values to
  the caller. Also `switch` with patterns and guards, `if let`/`while
  let`/`guard let`, optional chaining, `??`, `!`, `defer`, synthesized
  and user `==`, and Swift's `print` formatting of nested values.
* ✅ tinyIR classes with ARC: objects in linear memory (reference count,
  class id, 8-byte property slots), `deinit`, `===`, and explicit
  `$retain`/`$release` calls placed by an "owned values" discipline
  (borrowed parameters, `inout` moved in and out, scopes releasing their
  variables after `defer`, bindings released on failing `if let`/`case`
  paths). The test suite checks that the interpreter leaves exactly as many
  objects alive at exit as the C backend. Not yet: inheritance, `weak` and
  `unowned`.
* ✅ tinyIR arrays: copy-on-write buffers (count, capacity, elements
  packed at their natural width for narrow scalars such as `[Bool]` and
  `[UInt8]`, else in 8-byte slots; the empty array is null), literals, `append`,
  `removeLast`/`popLast`/`removeAll`, subscripts as values and as storage
  (nested `a[i][j] = x`, `a[i].field += 1`, `&a[i]`), `for-in`, `==`,
  `count`/`isEmpty`/`first`/`last`, `[T](repeating:count:)` and printing.
* ✅ tinyIR strings: reference-counted UTF-8 buffers that grow in place
  when unique (the empty string is null; literals are static objects in
  the data segment), interpolation, `+`/`+=`, `==`/`<` and friends,
  `isEmpty`, `String(x)`/`String(describing:)`, `switch` on strings,
  `String` raw values, `CustomStringConvertible` and escaped printing
  inside collections. The string runtime is written in Swift.
* ✅ tinyIR static stored properties, initialized lazily on first use like
  Swift's (a flag per property and an initializer function).
* ✅ More of the array API in tinyIR: `contains`, `firstIndex(of:)`,
  `insert(_:at:)`, `remove(at:)`, `removeFirst`, `swapAt`,
  `append(contentsOf:)`, `+`/`+=`, `sort`/`sorted` (a generated stable
  merge sort per element type, using `<` or a user `Comparable`
  conformance), `reversed`, `min`/`max`, `enumerated` and `joined`. The
  tinyIR verifier now checks SSA dominance.
* ✅ tinyIR characters: `Character` values, `String.count`, iteration,
  `first`/`last`, `reversed()` and `Array(s)` by extended grapheme cluster
  (UAX #29, segmented by the Swift runtime library from the same Unicode
  table as the C backend, placed in memory only when a program needs it),
  plus `contains`, `hasPrefix`/`hasSuffix`, `split(separator:)`,
  `uppercased()`/`lowercased()`, `append`, `String(repeating:count:)` and
  `init?(rawValue:)` for `String` raw values. The test suite now checks
  that every program leaves as many objects alive as the C backend.
* ✅ tinyIR closures and function values: a value is a code address plus
  a counted environment of captured values; captured `var`s live in shared
  boxes; named functions become values through thunks. In Wasm, calls go
  through `call_indirect` and a function table. Also `map`, `filter`,
  `reduce`, `compactMap`, `forEach`, `contains(where:)`,
  `firstIndex(where:)`, `first(where:)`, `allSatisfy`, `sorted(by:)`,
  `sort(by:)` and `removeAll(where:)`.
* ✅ tinyIR dictionaries: open-addressing hash tables that keep insertion
  order (entries array plus an index of slots), copy-on-write, hashing
  written in Swift in the runtime. Literals, subscripts (with `default:`),
  `removeValue`, `updateValue`, `keys`, `values`, iteration, `==` and
  printing. Struct and enum keys hash through their fields.
* ✅ tinyIR `Character` properties (`isLetter`, `isNumber`, `isWhitespace`,
  `asciiValue`, `wholeNumberValue`, ...) from the Unicode property table,
  `Character(s)`, and parsing numbers from strings (`Int("42")`,
  `Double("2.5")`). Double parsing is correctly rounded: an exact fast
  path, then big-integer arithmetic in the Swift runtime (checked against
  `strtod` on random and halfway inputs).
* ✅ tinyIR class inheritance: subclass instances extend their
  superclass's layout; overridden members dispatch on the object's class
  id; `super` calls; `is`/`as?`/`as!` with Swift's trap messages;
  deinitializers from subclass to root; printing by dynamic type.
* ✅ tinyIR `weak` references (a shared box the object clears when it is
  destroyed) and `unowned` ones; local functions; `any P` values (a box
  plus the concrete type's id, with generated witness dispatchers) and
  casts from them. Every run test now goes through tinyIR and Wasm, and
  the test suite requires that.
* ✅ tinyIR ARC optimization, first step: retain/release pairs that
  cancel out within a block are removed when nothing between them can
  observe the count (borrowed parameters and values an earlier retain
  still holds stay alive across calls). About a quarter of the static
  retains go away, and a list/dictionary benchmark runs ~27% faster as
  Wasm.
* ✅ tinyIR inlining of small functions (which exposes more ARC pairs),
  merging of straight-line blocks, and removal of functions the program
  never reaches, including unused parts of the runtime library: a hello
  world is now an 876-byte Wasm module.
* ✅ tinyIR, next: ARC optimization across blocks (`arc_pairs_across`
  removes retain/release pairs that span blocks).

### M4 — WebAssembly 🚧

* ✅ Direct Wasm binary emission from tinyIR (`tinyswift emit-wasm`), no
  external tools: our own encoder, structured control flow from the CFG
  with Ramsey's "Beyond Relooper" algorithm (dominator tree, no relooper
  fallback needed), multi-value returns, Swift's trapping arithmetic and
  conversions spelled out, and a small built-in WASI runtime (buffered
  stdout, traps reported on stderr with exit status 134). The test suite
  runs every supported program under Node.js's WASI and diffs it against
  the C backend.
* ✅ A runtime library written in Swift (`src/ir/runtime.swift`) and
  compiled by tinyswift itself, using memory intrinsics only the runtime
  may call, linked into both the interpreter and Wasm. It prints
  `Float`/`Double` with the shortest round-trip digits (Steele & White /
  Burger & Dybvig with exact bignums), identical to Swift's output on
  thousands of random values, and holds the heap allocator: size classes
  with free lists, growing linear memory on demand.
* ✅ Classes, arrays and strings with ARC in Wasm (through tinyIR).
* ✅ WASI 0.2 component output (`emit-wasm --component`): the core module
  plus a small adapter, generated by tinyswift itself, implementing
  `fd_write`/`proc_exit` on `wasi:io/streams` and `wasi:cli`; exports
  `wasi:cli/run` (hello world: 2.1 KB). Every run test also runs as a
  component under wasmtime in CI.
* ✅ Exporting user functions: `@_expose(wasm[, "name"])` on a top-level
  function exports it from the core module and, lifted with `canon lift`,
  as a typed function of the component's WIT world (`add: func(a: s32,
  b: s32) -> s32`), so Rust, Go, JS and Python hosts can call tinyswift code.
  Parameters and results may be scalars and `String`s (UTF-8 through the
  canonical ABI, with `cabi_realloc`) and arrays of numbers or `Bool`
  (`list<s32>`, `list<f64>`, ...: Swift stores those elements just as the
  canonical ABI lays them out), arrays of strings (`list<string>`) and
  structs of numbers and `Bool`s, which become records exported under
  their names (`record point { x: f64, y: f64 }`), and enums, which
  become enums (`enum direction { north, east, ... }`, passed as the
  case's index) or, when cases carry a number or `Bool`, variants
  (`variant reading { celsius(f64), missing }`). Cases with several
  payloads (tuples) and payloads of strings, arrays or structs are next.
* ✅ Importing host functions: `@_extern(wasm, module:name:)`. In a
  component they are WASI 0.2 functions: `src/wasm/wasi.wit` holds the
  interfaces, from which the component's imports (the adapter's too) are
  generated and the declarations checked. Lists the host returns are
  allocated with the program's `cabi_realloc`.
* ✅ Wasm 3.0 tail calls: a call whose results the function returns as
  they are becomes `return_call` (or `return_call_indirect`), reusing the
  frame, so tail recursion runs in constant stack space (3,000,000 calls
  deep in the test; it overflowed before). Node 20+, wasmtime and current
  browsers run them by default.
* Wasm GC lowering for classes: on hold. Swift's classes have
  deterministic `deinit` and weak references, which ARC gives and a
  tracing GC does not, and strings and arrays (and the runtime written in
  Swift) live in linear memory, so GC objects would mix with linear-memory
  references. It would pay off for passing objects to JavaScript without
  copying; worth revisiting with the JS embedding API (`externref`)
  rather than as the default lowering.
* ✅ Browser playground (`playground/`): the tinyswift compiler built for
  Wasm (≈1.2 MB, no imports), compiling and running code client-side with a
  tiny WASI host. CI builds it and runs every run test through it.

### M5 — Fast native builds 🚧

* ✅ Cranelift backend for debug builds (the approach `rustc_codegen_cranelift`
  uses to cut debug build times): `--backend=cranelift` compiles tinyIR to
  an object file, keeping the Wasm backend's linear-memory model, and links
  it with `cc`. Every run test passes through it in CI; builds take about
  a third of the time of the C backend at `-O0`.
* ✅ Built-in cross-compilation and static linking: `--target=<triple>`
  (x86-64, AArch64 and RISC-V 64 Linux; x86-64 and AArch64 macOS),
  `emit-obj`, and `--static`. The linker is `$CC` (a GCC cross toolchain,
  clang, or `zig cc` for musl). CI runs every test program cross-compiled to
  AArch64 and RISC-V under qemu.
* ✅ Parallel code generation: Cranelift compiles functions on all cores.
  The tinyIR optimizer's passes are linear per round (the test suite runs
  2.7× faster), so a whole build of a test program takes ~60 ms.
* ✅ Build cache, step 1 of incremental builds: `build` and `run` keep each
  executable under a hash of everything that went into it (the compiler
  binary, the sources, the options, C inputs and `CC`), so an unchanged
  program is not compiled again (a cached `run` of a small program: about
  5 ms instead of 250 ms).
* ✅ Scaling to big functions: tinyIR lowering's SSA construction keys
  variables by interned ids, and the optimizer removes block parameters
  in one pass instead of one at a time (which was quadratic). The
  self-hosted checker (14,000 lines, functions of 50,000 instructions)
  now builds with Cranelift in 5.4 s instead of 9.8 s, with identical
  output. The type checker takes 0.1 s of that; the optimizer's fixpoint
  loop is the largest remaining cost.
* ✅ Incremental code generation, step 2: Cranelift builds keep the
  machine code of each function in the build cache (Cranelift's
  incremental cache, the same one Wasmtime uses), keyed by a hash of the
  function's Cranelift IR. Rebuilding after an edit compiles only the
  functions whose code changed: for the self-hosted checker, code
  generation goes from 1.6 s to 0.22 s. `TINYSWIFT_TIME_PASSES=1` prints
  how long each phase took and how many functions were reused.
* ✅ Parallel optimization: the tinyIR optimizer simplifies functions on
  all cores (inlining stays sequential), with identical output. The
  self-hosted checker's optimization phase: 2.2 s → 0.7 s on 4 cores.
* ✅ Edits that move data keep code cached: generated code finds string
  literals and global variables through relocations, so a longer literal
  no longer recompiles every function that uses a later one (it did 90 of
  the self-hosted checker's 750, the largest ones). With faster hashing in
  the optimizer, a linear verifier and leaf lookups remembered during
  lowering, rebuilding the checker after editing a message went from
  2.75 s to 1.4 s.
* ✅ Incremental optimization, step 3: builds keep the optimized tinyIR of
  each function (`src/ir/cache.rs`). A function's key covers its tinyIR as
  lowered and, round by round, the small functions inlined into it, so
  editing a function redoes only that one and those it is inlined into.
  Keys name types by what they are, not by their numbers, which change
  between builds. The checker's optimization phase after an edit:
  0.49 s → 0.09 s, the whole rebuild 0.9 s. Objects built from a warm
  cache are byte-identical to clean ones.
* ✅ Stable numbers: in Cranelift builds the numbers of types and object
  kinds come from their names, so a new type no longer renumbers those
  after it. Adding a class in front of the checker's sources recompiles 5
  functions instead of 209.
* Next: lowering (0.24 s of the 0.87 s a rebuild of the checker takes, on
  one core). The front end takes 0.09 s for 14,000 lines, so making it
  query-based would gain little yet.

### M6 — Ownership and safety 🚧

* ✅ Swift 6 ownership: `~Copyable` structs with `deinit`, `borrowing` and
  `consuming` parameters and methods, the `consume` operator and
  `discard self`, checked by a flow-sensitive move checker (use after
  consume, consuming borrowed values or inside loops, implicit copies).
  Moves hand over references without retain/release in every backend.
  Noncopyable enums (`enum Slot: ~Copyable { case held(Token) }`) may
  hold noncopyable values; `switch` borrows them, `if case` consumes
  them (as in Swift 6.2), and `consuming` methods and parameters take
  ownership.
  Noncopyable generics: `func take<T: ~Copyable>(_ x: consuming T)` and
  `struct Box<T: ~Copyable>: ~Copyable` accept noncopyable and copyable
  types (a plain `<T>` rejects noncopyable ones), and closures may borrow
  noncopyable arguments (`(borrowing T) -> Int`). For now, copies of a
  `~Copyable` value inside a generic body are caught only when it is
  instantiated with a noncopyable type.
  Optionals of noncopyable types (`var held: Token?`): `if let` consumes,
  `switch` and `?.` borrow, `== nil` and `!= nil` compare, `??` consumes,
  and `take()` moves the value out and leaves `nil`. An `inout` parameter
  may be consumed if it is given a new value before the function returns.
  Like Swift 6.2, noncopyable enums cannot have a `deinit` yet.
  Partial consumption (SE-0429): a stored property of an owned noncopyable
  struct without a `deinit` may be moved out (`let l = pair.left`, or
  `return left` in a `consuming` method); the rest stays usable, and, as
  in Swift, only the whole value may be assigned again.
  Conditional `Copyable` conformance: `extension Box: Copyable where T:
  Copyable {}` makes `Box<Int>` an ordinary copyable value type while
  `Box<Token>` stays noncopyable.
  `consuming` parameters are mutable bindings, as in Swift.
  `self = value` in `mutating` and `consuming` methods of noncopyable
  types: the new value is built first, then the old one is destroyed
  (implemented by swapping the two objects' stored properties).
  Closures passed to non-escaping parameters borrow the noncopyable
  variables they use (and may mutate a captured `var` in place); escaping
  closures cannot capture them.
  Local functions borrow them in the same way, and as in Swift a variable
  one captured cannot be consumed afterwards.
  Classes and actors own noncopyable stored properties, which can be
  borrowed, changed in place and replaced but not moved out.
  Initializers can assign `self` or call another initializer; the object
  they started with is freed without running `deinit`, or destroyed if it
  already had all its values (having only some of them is an error, as in
  Swift).
* ✅ Static exclusivity enforcement: overlapping `inout` arguments, and an
  `inout` argument overlapping a `mutating` method's receiver, are compile
  errors (distinct stored properties may be accessed at once; array
  elements may not), and so is a closure passed to a call that changes a
  local variable the closure uses.
* ✅ Exclusivity checks at run time, as in Swift, for what only shows when
  the program runs: properties of objects, global and static variables and
  variables that escaping closures captured. An overlap stops the program
  (`Fatal error: overlapping accesses to 'Counter.hits', but modification
  requires exclusive access`). The compiler sees the whole program
  (`src/sema/exclusivity.rs`), so it notes an access only if the function
  called may get to code that uses the same storage, and looks for noted
  accesses only in that code: the examples and benchmarks have no checks
  at all. A `switch` over a noncopyable value in such storage reads it while
  its cases run, and a `MutableSpan` of it uses it until the span's last use
  (`src/sema/holds.rs`). Each task has its own list of accesses in progress. The other
  arguments of a call are now evaluated before the access starts, so
  `add(&c.x, c.bump())` gives the same result in every back end.
* 🚧 `Span`/`InlineArray`-style safe views over contiguous memory:
  `InlineArray<N, Element>` (an integer generic parameter: literals are
  checked against the count; `init(repeating:)`, `init(_:)` from a closure,
  subscripts, `indices`, `swapAt`; not a `Sequence`, as in Swift) and
  read-only `Span<Element>` from `array.span` and `inlineArray.span`, which
  functions may not return, types may not store and escaping closures may
  not capture. `MutableSpan` (`array.mutableSpan`: subscripts, `swapAt`,
  `update(repeating:)`, `span`) changes the elements in place. A span
  shares the array's elements and keeps them alive, so it is safe whatever
  happens; `src/sema/spans.rs` also rejects, as Swift does, changing the
  array (using it, for a `MutableSpan`) while the span is still going to be
  used. `extracting(_:)`, `extracting(first:)` and the like give a part of a
  span without a copy. `span.bytes` is a `RawSpan` of the elements' bytes
  (`unsafeLoad(fromByteOffset:as:)`, `unsafeLoadUnaligned`, `byteCount`,
  `extracting`) and `mutableSpan.mutableBytes` a `MutableRawSpan`
  (`storeBytes(of:toByteOffset:as:)`), with bounds and alignment checked,
  for integers, floating point, `Bool` and structs of those (whose bytes
  are a copy, so `mutableBytes` needs numbers). `BitwiseCopyable` is a
  constraint for generic code.
  `var span = object.array.mutableSpan` works on properties of objects too:
  what else uses the array meanwhile stops the program.
  Still to come: storage inline rather than in a fixed-size array.
  (Functions that return spans need `@_lifetime`, which is experimental in Swift 6.2.)
* ✅ Changing a part of what a type's own subscript returns
  (`grid[row, column].count += 1`): the element is read, changed and
  written back once, and the index evaluated once.
* ✅ `unsafe` constructs behind an explicit opt-in, for FFI and drivers:
  Swift 6.2's `unsafe` expressions are accepted everywhere, and with
  `--strict-memory-safety` every expression that uses a pointer must be
  marked `unsafe` (an error rather than Swift's warning), and so must
  every call of a function or initializer declared `@unsafe`. `@safe`
  declarations and `for unsafe` loops are accepted.

### M7 — Concurrency and the ecosystem 🚧

* ✅ Error handling: `throws`, typed throws (`throws(E)`), `throw`,
  `try`/`try?`/`try!`, and `do`/`catch` with patterns, `as`, `is`, `where`
  and non-exhaustive catches that rethrow. `do throws(E)`, or calls that all
  throw an `E`, give `error` that type. Errors are `any Error`
  existentials passed back through an error slot checked after each call,
  in every backend; the type checker enforces `try` marking, handling and
  typed-throws conversions, and throwing initializers of structs and
  enums. Throwing closures and function types (`(Int) throws -> Int`,
  inferred from a body that throws), functions that throw used as values,
  `rethrows` (a call throws only when a function argument throws), and
  the array methods (`map`, `filter`, `reduce`, `forEach`, `compactMap`,
  `contains(where:)`, `first(where:)`, `allSatisfy`) with closures that
  throw, and `try` where a part runs only sometimes (`try a && f()`,
  `try x ?? g()`, `c ? (try f()) : y`; like Swift, `a && (try f())`
  without a `try` in front is an error), and on the value an optional
  chain starts from (`try f()?.name`). Protocol requirements may throw
  (`func load() throws -> T`, `init(...) throws`); a method that doesn't
  throw still meets them, and calls through `any P` check for errors.
  Class initializers may throw too, also through `try super.init(...)`;
  a failing one frees the new object, and runs its `deinit`s only once the
  stored properties of all its classes were set, as in Swift
  (`src/sema/initializers.rs`, which also checks that every path through an
  initializer sets all of them, and that none reads one, calls a method or
  captures `self` before that).
* ✅ Concurrency, step 1: `async` functions, `await`, `Task` (and
  `Task<T, Never>`), `async let` and actors, type-checked as in Swift
  (await marking, async contexts, actor isolation), with tasks run eagerly
  on one thread.
* ✅ Concurrency, step 2: task groups (`withTaskGroup`,
  `withThrowingTaskGroup`, groups of `Void` tasks), `for await` /
  `for try await` over task groups and user `AsyncSequence`s, async
  function types and async closures (inferred from `await` in the body,
  checked against synchronous function types), and `return f()` of a
  `Void` call.
* ✅ Throwing tasks: a `Task` whose body throws is a `Task<T, any Error>`;
  its `value` is read with `try await` and fire-and-forget errors are
  dropped, as in Swift.
* ✅ `Sendable`, step 1: the protocol, implicit conformance of structs and
  enums whose members are `Sendable` (and of actors), checked explicit
  conformances (a class must be `final` with only `let` properties of
  `Sendable` types; `@unchecked Sendable` opts out), `T: Sendable`
  constraints, and `Sendable` task and task group results.
* ✅ Continuations: `withCheckedContinuation`,
  `withCheckedThrowingContinuation` and the unsafe forms, for wrapping
  callback APIs. The result type comes from the context or from the
  closure parameter's annotation, and resuming twice traps as in Swift.
* ✅ Real suspension: each task runs on its own stack (`src/coro.rs`: a
  small C runtime that switches stacks in assembly on x86-64, AArch64
  and RISC-V 64). A task starts at once and runs until it waits. Waiting
  for a continuation, another task's value, `Task.sleep` or
  `Task.yield()` lets the other tasks run, round robin. In Wasm and the
  interpreter, which can't switch stacks, `src/ir/suspend.rs` changes the
  functions a task can wait in: they save their variables and return, and
  are called again to go on. Bare metal runs each task to completion when it
  starts.
* ✅ Tasks waiting on I/O: `ts_co_wait_fd` parks a task until its file
  descriptor is ready. When only such tasks are left, the scheduler blocks
  in `poll`. The Net package waits this way in `accept`, `read` and
  `write`, and `serveHTTP` serves each connection in its own task. In
  components, `ts_co_poll` parks a task until a `wasi:io` pollable is
  ready, and the scheduler waits for all of them, and the next sleeper,
  with one call of WASI's `poll`. Modules for WASI preview 1 sleep in
  `poll_oneoff`.
* ✅ Task groups and async streams wait too: each child task runs as a
  task, `next()` hands back results in the order they finish, a group's
  scope ends once its children have, and a stream's consumer waits for
  each element.
* ✅ Waiting without polling: a waiting task is parked on the object that
  will change, and whoever changes it wakes it. Sleepers sit in a timer
  heap, and a program whose tasks all wait uses no CPU.
* ✅ Task groups on several CPU cores: child tasks that share nothing with
  the rest of the program run on worker threads, one per core
  (`TINYSWIFT_THREADS` sets another number); the others take turns on the
  thread that started them. On 4 cores, 250,000 tiny tasks that
  start each other take 0.05 s (goroutines: 0.17 s).
* ✅ Actors on several cores: in programs whose tasks run in parallel, an
  actor's methods, the tasks they start and reads of its variables from
  outside hold the actor's lock, and give it up while they wait. An actor
  that exchanges values with others that aren't `Sendable` stays, with the
  tasks that use it, on one thread. `static let`s are set once, by
  whichever thread needs them first.
* ✅ `async let` as tasks: each value is worked out by a child task, on
  another core under the same rules as a group's, and its uses and the end
  of its scope wait for it. A recursive `fib(38)` that splits with
  `async let` is 3 times faster on 4 cores than on one.
* ✅ `Task.detached`, which may run on another core like a child task.
* ✅ `@MainActor` in programs whose tasks run in parallel: only the tasks
  that use code marked with it stay on the main thread. (Marks on
  initializers, computed properties, protocols and function types still
  keep all tasks there.) Random numbers come from one sequence that the
  threads share.
* ✅ `Mutex` (`import Synchronization`): `withLock` gives its closure the
  value in the mutex, one thread at a time. Tasks started inside it begin
  once the lock is free again. `Atomic` values of numbers and
  `Bool` have the operations of Swift; every ordering is the strongest one
  here. (`withLockIfAvailable` is not there yet.)
* ✅ The design of tasks on several CPU cores:
  * **What runs in parallel** is what Swift runs off the main actor: task
    group children and `async let`, then `Task.detached` and tasks started
    outside any actor. Tasks started by top-level code stay on the main
    thread, as Swift's `@MainActor` top level has it.
  * **Only when it is safe.** A task goes to another thread if everything
    it captures is `Sendable` and nothing it can reach uses mutable global
    state. Otherwise it runs as a task on the thread that started it, so
    code Swift 5 mode accepts never becomes a data race.
  * **Reference counting** is atomic only in programs that start parallel
    tasks, decided at compile time, so other programs pay nothing. The last
    release of an object (count 1) needs no atomic write, and string
    literals are never counted.
  * **Tasks stay on their thread once started.** Idle threads take tasks
    that have not started. Compiled code may then keep addresses of
    thread-local state across a wait, and a wake cannot race with the
    switch away from the task's stack.
  * **Per thread:** the allocator's free lists (with a shared pool to
    rebalance them), the runtime's scratch memory, the error slot, the
    ready queue, the sleepers and the descriptors waited for.
  * **Actors** hold a lock while one of their methods runs, and give it up
    while the method waits, as Swift's reentrant actors do.
* Concurrency, later: region-based checks of values sent into tasks and
  actors, and Wasm's own stack switching once engines have it.
* ✅ C interop, step 1: `@_extern(c)` functions with scalar types, called
  with the C ABI by the C and Cranelift backends, and C sources, objects
  and libraries on the command line. The interpreter and Wasm provide the
  C math functions.
* ✅ C interop, step 2: `UnsafeMutablePointer<T>`/`UnsafePointer<T>` for
  scalar pointees in every backend, passed to C as C pointers (the native
  backend translates linear-memory addresses).
* ✅ C interop, step 3a: pointers to structs of C scalars, laid out as in C
  in every backend, so C code reads and writes them.
* ✅ C interop, step 3b: structs of C scalars by value, as parameters and
  results of `@_extern(c)` functions. The C backend passes them directly;
  native code (Cranelift, LLVM) calls a generated C shim that takes the
  scalar leaves and stores a struct result, so no backend needs the
  platform's struct ABI.
* ✅ C libraries: `build --emit-library` compiles a module without
  top-level code to `lib<name>.a` and writes `<name>.h`, declaring its
  `@_cdecl("c_name")` functions (scalars, pointers and structs of C
  scalars) for C and C++ programs to call. A program can use several, from
  any thread. The command in tinyswift builds them through tinyIR, with
  Cranelift or LLVM.
* ✅ C header importer: `tinyswift import-c header.h` writes Swift
  declarations for a header's prototypes (`@_extern(c)`), structs (tagged
  and typedef'd), enums and integer `#define`s, mapping C types the way
  Swift imports them (`int` → `Int32`, `size_t` → `Int`, `const T *` →
  `UnsafePointer<T>`). It notes what it skips, such as variadics,
  `void *`, arrays and bit fields. With a C compiler present the header
  is preprocessed first (`cc -E -dD`, `-I`/`-D` passed through), so
  system headers such as glibc's `math.h` work: only the header's own
  declarations are imported, plus the structs from included headers that
  it uses. Names that clash with tinyswift's library are skipped.
* ✅ Raw pointers: `UnsafeMutableRawPointer`, `UnsafeRawPointer` and
  `OpaquePointer` (the same type here) are handles for C code: they can
  be stored, compared, converted among each other, turned into an
  address with `Int(bitPattern:)` and passed back to C, but not
  dereferenced. Declared optional (`UnsafeMutableRawPointer?`) in a C
  function's signature, `nil` is C's null pointer. `import-c` maps
  `void *` to them, and pointers to structs a header doesn't define
  (`sqlite3 *`) to `OpaquePointer`.
* ✅ Memory through raw pointers: `raw.assumingMemoryBound(to: T.self)`
  (and `bindMemory(to:capacity:)`) gives a typed pointer to memory C
  handed over, `UnsafeMutableRawPointer(typed)` passes a typed pointer
  where C takes `void *`, and `UnsafeMutableRawPointer(bitPattern:)`
  makes one from an address (nil for 0). The native backends translate
  between C's addresses and linear memory with C identity functions.
* ✅ C interop, step 3d: pointers stored in memory (fields of C structs,
  pointers to pointers such as `char **`) and nullable typed pointers
  (`UnsafeMutablePointer<T>?`) in C functions. The native backends keep
  C's addresses in C memory and translate them on load and store; null
  stays null. `import-c` imports pointer fields and pointers to pointers.
  Optional pointer fields (`var next: UnsafeMutablePointer<Link>?`, NULL
  for `nil`) work too: optional pointers are one word on every backend.
  Fixed-size arrays in C structs (`double w[4]`) are tuples, as Swift
  imports them, and `import-c` imports them so.
* ✅ C function pointers: an `@_extern(c)` function's parameter of type
  `@convention(c) (A, B) -> R` takes a top-level Swift function or a
  closure that captures nothing (`qsort(base, n, 8) { a, b in ... }`),
  which C calls directly (`qsort`'s comparator, callbacks with a `void *`
  context). Its parameters and result are C scalars and raw pointers,
  optional or not: every backend passes those as C does. `import-c`
  imports function pointer parameters (`int (*cmp)(const void *, const
  void *)`) as such types, with `void *` arguments optional as in Swift.
  A closure that captures context is an error, as in Swift. Next: typed
  pointers in callbacks.
* ✅ Modules of several files, and packages: `tinyswift new`, a
  `tinyswift.toml` manifest, sources under `Sources/`, and `run`/`build`/
  `check` without file names inside a package (output in `.build/`).
  Global variables in files other than `main.swift` are initialized on
  first use, as in Swift.
* ✅ `tinyswift test`: `@Test` functions and `#expect` in `Tests/`, reported
  like Swift Testing, with every backend.
* ✅ `tinyswift fmt` (and `fmt --check`): one formatting style, from
  tokens, keeping comments; every Swift file in the repository is a fixed
  point, checked by the tests.
* ✅ Dependencies: path and git (rev/tag/branch) library packages,
  transitive, with cycle and conflict checks, pinned in `tinyswift.lock`;
  `tinyswift update`. Access control modifiers are accepted.
* ✅ Access control across packages: a dependency's top-level declarations
  without `public` (or `open`) can't be used from the modules that import
  it ("'x' is inaccessible due to 'internal' protection level", naming the
  module).
* ✅ Package registry (`src/registry.rs`): `Json = "1.2"` depends on a
  published package by name and version. A registry is a directory of
  static files (an index with a line of JSON per version, and a tar file
  of each version), used from disk or from any https server. Version
  requirements as in Cargo (`1.2`, `~1.2`, `=1.2.3`, `>=1, <3`), one
  version per package, chosen by a backtracking search that explains
  conflicts; `tinyswift.lock` pins versions and SHA-256 checksums, and
  builds that have their packages need no network. `tinyswift add`,
  `publish` (which compiles the package from exactly the files its users
  get) and `yank`.
* ✅ A namespace per dependency (`src/modules.rs`): a pass before type
  checking resolves every name by module, file imports and scope, and
  gives declarations that clash (with another module's or the library's)
  names of their own. `Module.name` works everywhere a name does, files
  see only the modules they import, and a dependency no longer sees the
  names of the package that uses it. Next: two versions of one package in
  a program.
* ✅ Access control for members (`src/sema/access.rs`): properties,
  methods, initializers (the memberwise one and a class's implicit
  `init()` are internal), subscripts, static members, setters
  (`private(set)`) and nested types of a dependency are checked where they
  are used; subclassing and overriding across packages need `open`; and in
  every program a public declaration can only name public types, and what
  implements a public protocol's requirement must be public.
  `scripts/swift-access.sh` compares the errors with Swift's in CI.
* ✅ Declarations that may not share a name, such as a struct and a
  protocol or a property and a method, are rejected as in Swift
  (`src/sema/redeclared.rs`); `scripts/swift-redeclarations.sh` compares
  672 programs with Swift in CI.
* ✅ `private` and `fileprivate` inside a module: a file's private
  declarations are its own (two files can each have a `private func
  helper()`), a type's private members are for its body, the types nested in
  it and its extensions in the same file, and a memberwise initializer is
  as private as the properties it sets (one that has a value and is left
  out does not count, as from Swift 6.4 on). A declaration cannot show a
  type that is less visible than itself.
* ✅ Members that cannot see each other may share a name
  (`src/sema/members.rs`): private helpers in two files' extensions, a
  subclass's `private var` like its superclass's, or a program's method
  called like an internal one of a dependency, and also initializers and
  subscripts with the same argument labels.
* Package manager, next: SBOM output,
  publishing to a registry over the network, signed packages, and a public
  registry.
* ✅ Language server, step 1 (`tinyswift lsp`): diagnostics for the whole
  package as you type, formatting, document symbols, go-to-definition and
  hover by name.
* ✅ MCP server (`tinyswift mcp`): check, run (sandboxed interpreter with a
  step limit), test and format as tools for AI coding agents.
* ✅ Language server completion: keywords, the package's declarations,
  names declared earlier, library functions, and members after `.` for
  type names, `self`, variables declared with a type or initialized by a
  call of one, strings and arrays, and enum cases for implicit members.
* ✅ Language server, types from the checker: the last successful check
  records the types of names, members, calls and declared variables;
  hover shows `name: Type`, and completion after `x.` uses the checked
  type of `x` when the text alone does not tell.
* ✅ Language server references: every use of the name under the cursor
  in the module (by name; shadowing is not told apart).
* ✅ Language server rename: every occurrence of a name the module
  declares, in every file (refused for library names and for a new name
  that is not an identifier).
* ✅ Fix-its: errors can carry suggested edits ("did you mean 'total'?"
  for a likely typo of a name in scope, `let` → `var` for an assignment
  to a constant). They show as `fix-it:` lines, in `--diagnostics=json`
  (`fixes`), through MCP and as language server quick fixes
  (`textDocument/codeAction`).

### M8 — Production 🚧

* ✅ LLVM backend for optimized release builds (`--backend=llvm`,
  `emit-llvm`): textual LLVM IR from tinyIR (block parameters as phis,
  overflow intrinsics, struct returns, TBAA separating linear memory from
  globals), optimized and compiled by clang with a small C runtime. Every
  run test and the differential tests run on it. On the benchmarks it is up to
  5× faster than Cranelift and matches or beats the C backend. Packing
  narrow array elements made the `[Bool]` sieve 4× faster (2.4 s → 0.6 s,
  equal to C).
* ✅ Faster sorting, text and arrays. `sort` is written in Swift in the
  runtime library and compiled once per comparison, with the comparison
  inlined (`src/ir/specialize.rs`); it keeps runs that are in order, needs
  less memory and is almost 3× faster. Arrays at the end of memory grow in
  place. `split`, `readLine`, string comparison, hashing and `Int(_:)` read
  8 bytes at a time or in blocks.
* 🚧 Standard library: files, JSON and time are done; networking (HTTP
  client/server) is next.
  * ✅ Networking, step 1: sockets through C interop.
    `examples/http_server.swift` is an HTTP server on POSIX sockets,
    declared with `@_extern(c)` (with `nil` for C's null pointers),
    and it runs on the C, Cranelift and LLVM backends on Linux and macOS
    (CI drives it with a real client).
  * ✅ Networking, step 2: the `Net` package (`packages/Net`), TCP sockets
    and HTTP/1.1 in Swift: `TCPListener`, `TCPConnection`, `HTTPRequest`,
    `HTTPResponse`, `serveHTTP` and the client `fetch`/`httpGet`.
    `examples/web` is a service built on it; CI runs the package's tests
    and drives the service with its own client on the C and Cranelift
    backends. Host names resolve through `getaddrinfo`, to IPv4 or IPv6
    addresses; clients connect and servers listen over either.
    Connections are served concurrently, a task each. `packages/TLS` adds
    TLS clients and servers over OpenSSL, with certificate and host name
    checks; handshakes and I/O wait without blocking other tasks. A
    package manifest's `link = [...]` names the C libraries to link.
    A peer that hangs up is an error for its connection only: no SIGPIPE,
    in TLS either. Closing a listener or connection ends other tasks'
    waits for it, on any thread.
  * ✅ Networking, step 3: WASI sockets. In a component the `Net` package
    runs on `wasi:sockets` (`packages/Net/Sources/WASI.swift`, with
    `@_extern(wasm)`): TCP clients and servers over IPv4 and IPv6, name
    lookup and HTTP, with the same API. CI runs `examples/web` under
    wasmtime. Tasks that wait for sockets let the others run, so a server
    takes many connections at once.
  * ✅ Conditional compilation (`src/conditional.rs`): `#if` with `os()`,
    `arch()`, `canImport()`, `swift()`/`compiler()` versions and `-D` names,
    decided before parsing, so libraries can have a version for each
    platform. `emit-wasm` compiles for `os(WASI)`.
  * ✅ Standard input and arguments: `readLine()`, `CommandLine.arguments`
    on every backend (tinyIR intrinsics `read`, `args.sizes`, `args.get`;
    WASI `fd_read`/`args_get`, adapted to `wasi:cli/stdin` and
    `wasi:cli/environment` in components).
  * ✅ Files with `import Foundation`: `String(contentsOfFile:encoding:)`,
    `write(toFile:atomically:encoding:)`, `FileManager.default`
    `fileExists(atPath:)` and `removeItem(atPath:)` (tinyIR `file.*`
    intrinsics; stdio in C and native code; WASI `path_open` relative to
    the first preopen). Directories, `FileHandle`, and data and texts at
    URLs on native targets (`src/sema/files.swift`), other programs with
    `Process` and `Pipe` (`src/sema/processes.swift`). Components are next.
  * ✅ Time: `ContinuousClock` (`now`, `measure`, instants and their
    differences), `Duration` (`.seconds`/`.milliseconds`/..., arithmetic,
    comparison, Swift's printing) and Foundation's `Date` (tinyIR `now`
    intrinsic; `clock_gettime`, WASI `clock_time_get`, `wasi:clocks` in
    components). Implicit members now name static members of any type
    (`.zero`, `.seconds(1)`), and operators can take operands of different
    types.
  * ✅ JSON: `Codable` as in Swift, synthesized for structs, enums and
    classes (generated Swift code per type, `src/sema/codable.rs`) or
    written by hand with `CodingKey` and containers
    (`src/sema/codable.swift`), Foundation's `JSONEncoder` (`.sortedKeys`,
    `.prettyPrinted`, `.withoutEscapingSlashes`, snake case keys) and
    `JSONDecoder`, `Data`, `T.self`. Dates in JSON have Foundation's
    strategies, and `UUID` and `ISO8601DateFormatter` are there too.
* ✅ Embedded examples (`examples/embedded`): Swift's `_Volatile` module
  (`VolatileMappedRegister<UIntN>` load/store, volatile C accesses),
  complete Cortex-M3 firmware that runs under QEMU in CI (`print` goes to
  the UART, 9 KB image), and blink examples for the RP2040, STM32F4 and
  ESP32-C6 that CI compiles for their CPUs (`scripts/embedded.sh`). Not yet
  tried on real boards. Next: typed register blocks (a `@Register`-style
  macro replacement) and interrupts.
* ✅ Differential testing: `tests/difftest.rs` generates random, well-typed
  programs (wrapping arithmetic, control flow, functions, structs, arrays,
  optionals, strings, closures) that never trap; every backend must print
  the same, and CI runs 60 new programs per run through `swiftc` as well
  (`scripts/swift-diff.sh`). Its first finds: arithmetic in an optional
  context (`let o: Int? = c ? a / b : nil`) was typed as optional; the C
  backend stored `a[f()] = g()` evaluating `g()` first; `x = x` and
  `!!b` were accepted although Swift rejects them.
* ✅ Continuous fuzzing of the front end: `tests/fuzz.rs` mutates every test
  program and example (deleting, duplicating, swapping tokens, cutting the
  program off) and requires the compiler never to panic; CI runs 500 mutants
  per file with a new seed each time.
* ✅ tinyIR as text (`src/ir/text.rs`): what `emit-ir` prints can be read
  back (`tinyswift build --backend=cranelift program.tir`, also `run`,
  `run-ir`, `emit-wasm`, `emit-llvm`), so another front end can use the
  optimizer and the back ends. The ported front end in `selfhost/` is the
  one it is for.
* ✅ Self-hosting study (`selfhost/`): step 1 done. The lexer ported to
  tinyswift lexes every test program exactly like the Rust lexer
  (`tests/selfhost.rs`). The port found and fixed a bug with types that
  contain themselves through arrays, and listed the language gaps to close
  before the parser can move. All are done now: `indirect` enums,
  `Unicode.Scalar`, byte access to strings (`s.utf8`, `String(decoding:as:)` with
  U+FFFD repair), `Int(_:radix:)`, array slices (`a[i..<j]` and friends), and overloading functions and
  methods by parameter type. Step 2 is done: the parser, ported, parses
  285 of the 287 test programs, error tests, examples and its own sources
  to the same trees as `src/parser.rs` (and their 3,000 expressions,
  2,400 statements and 420 functions one by one). Step 3 has started. The
  type checker, ported for the scalar core (scalars, optionals, arrays,
  functions and control flow), structs, enums with `switch`, and classes
  with single inheritance, agrees with `src/sema.rs` on every file it
  covers (all 527), now including protocols (requirements,
  refinement, protocol extensions), extensions, `Equatable`
  conformances, computed properties, raw-value enums, static
  members, `any P` existentials, generic functions, labeled
  statements, `defer`, tuples, dictionaries, `inout` parameters and
  error handling (`throws`, typed `throws(E)`, `try`/`try?`/`try!`,
  `do`/`catch`), closures, function types, functions used as values and array
  methods (`map`, `filter`, `reduce`, `sorted(by:)` and the rest) and
  generic structs and enums (instantiated per type argument, with
  inferred arguments in `Box(value: 3)`), generic classes, local
  functions, `Character`, the sized integer types and conversions,
  `Unicode.Scalar`, slices, optional chaining and `if case`. **The
  ported front end now checks its own sources**: built by the Rust
  compiler, it lexes, parses and type-checks `selfhost/` as one module
  (lazy globals outside `main.swift`, `import Foundation`) and finds it
  correct, and it reports the compiler's error on mutated copies. Since
  then: operator functions (with the derived `!=`, `>`, `<=`, `>=`),
  `Hashable`/`Comparable` conformances, default argument values,
  overloading by parameter type, `[T]()`, parse errors, type aliases and
  associated types (bound by a nested `typealias` or inferred from the
  members, with `where C.Item == T` and `where C.Item: P` clauses) and
  noncopyable types (the ownership checker of `src/sema/moves.rs`:
  borrows, consumes, use after consume, consumes in loops, `discard
  self`, partial consumption, noncopyable enums, optionals and generics,
  and spans), opaque result types (`-> some P`, inferred from the body),
  delegating `self.init`, extension initializers and `Self` in member
  signatures (which the compiler now accepts too), actors, `async`/`await`
  and `Task` (from the compiler's prelude), and closure arguments to
  generic functions, user `Sequence` and `IteratorProtocol` types in
  `for`-`in`, `a.indices`, `s.utf8`, `s.unicodeScalars` and
  `String(decoding:as:)`, nested types, members of generic type
  instances (`Box<Int>.make()`), `consume`, integer literals above
  `Int.max`, `@_extern(c)` functions and unsafe pointers. The
  library the compiler writes in Swift is read from the compiler itself
  (`tinyswift library-source`), so clocks, dates, files, JSON coding,
  `Set`, string and number methods, tasks, streams and `Mutex` are checked
  too, and so are throwing and async function types, `rethrows`,
  variadics, `Sendable`, `nonisolated`, `async let`, `lazy` properties and
  `@_expose(wasm)`. Its errors have the compiler's places, notes and fix-its too. It
  keeps modules apart and enforces access levels as the compiler does
  (`selfhost/modules.swift`, `accesslevels.swift`, `members.swift`). The port has
  found ten language gaps so far, and all are closed: declaring
  `let x: T` or `var x: T` without a value and assigning it later
  (checked by a definite-initialization pass, `src/sema/definite.rs`,
  which the port has too), tuple patterns in `switch` and `if case` (`case ("a", let n):`), `a?[i]`
  (a subscript in an optional chain), `any A & B`
  with spaces around `&`, comparing a
  literal with an optional (`s.first == "a"`, `opt == 2`), `for x in c ? a : b` and `for x in a ?? b`, a multi-pattern
  `case` that binds the same names in each pattern (`case .a(let x),
  .b(let x):`; a `where` clause now belongs to the last pattern only, as
  in Swift), assigning through a force unwrap (`d[k]!.x = v`), and a crash
  on a type named `try` that the fuzzer found.
* ✅ **The front end compiles itself.** Step 4 of `selfhost/` lowers the
  checked program to tinyIR text, which the Rust side optimizes and turns
  into code. Built by the Rust compiler, it compiles its own sources; built
  from that, it compiles them to the same bytes again
  (`ported_compiler_builds_itself` in `tests/selfhost.rs`). Every test
  program it compiles prints what it should, including those with C
  pointers, JSON coding, `#if` and checks for overlapping accesses. Left:
  C functions with structs or callbacks, and Wasm exports.
* ✅ **Tasks through the ported front end**: they suspend and wait for each
  other, and child tasks run on several CPU cores under the same rules as in
  the Rust front end (`selfhost/parallel.swift`). `pfib(40)` with `async let`
  takes 0.44 s on one core and 0.13 s on four.
* ✅ **The command line tool in tinyswift** (`selfhost/driver`): options,
  packages, tests, C libraries, error reports (as text and as JSON, with
  notes and fix-its), `fmt`, the language server, the tool server and
  `import-c`. The Rust compiler optimizes, interprets and generates machine
  code and WebAssembly.
  `scripts/bootstrap.sh` builds the tool with itself.
* ✅ **The C back end in tinyswift** (`selfhost/driver/cbackend.swift`): it
  makes C from tinyIR, not from the syntax tree as `src/codegen_c.rs` does,
  so C gets the same front end, optimizer and runtime library as the other
  back ends. The tool built from its own C compiles itself to the same C.
  The C also runs without an operating system, with an array as memory.
* ✅ **Firmware from the tool in tinyswift**: `--no-alloc` (structs, enums and
  optionals become plain numbers, `selfhost/flatten.swift`),
  `--strict-memory-safety` and volatile registers. The Cortex-M3 example
  takes 5.9 KB, down from 9.2 KB, and `scripts/embedded.sh` no longer uses
  the C back end in Rust.

## How we keep it honest

* **Swift compatibility test:** every program in `tests/run` and `examples`
  must also compile and produce the same output with the official `swiftc`.
* **Swift's own tests and benchmarks:** the pieces of them that tinyswift
  supports must behave as in Swift ([docs/validation.md](docs/validation.md)).
* **Benchmarks:** build-time and run-time benchmarks against Go and Rust
  versions of the same programs (`benchmarks/`, `scripts/bench.py`), with
  results in `benchmarks/README.md`, tracked per release.
* **Diagnostics are a feature:** every user-facing error has a test in
  `tests/errors`.
