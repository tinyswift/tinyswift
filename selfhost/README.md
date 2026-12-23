# Self-hosting study

Can tinyswift compile a compiler written in tinyswift? This directory is
the experiment that answers it, one compiler stage at a time, with each
port checked against the Rust original.

## Step 1: the lexer (done)

[`lexer.swift`](lexer.swift) is `src/lexer.rs` (about 450 lines of logic)
ported to tinyswift: about 440 lines. Built by tinyswift, it reads a file
and prints its tokens. `tests/selfhost.rs` builds it and checks that it
lexes every run test, example and itself exactly like the compiler's own
lexer (token kinds, text, string parts and interpolations, and the
newline and space flags the parser depends on).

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
   `tests/run/unicode_scalars.swift`). The port still keeps `\u{1F600}`
   escapes as written (and the test skips files with them); decoding them
   is now possible.
5. ✅ **`indirect` enums**: `indirect enum` and `indirect case` work
   (`tests/run/indirect_enums.swift`); a boxed payload is stored as a
   one-element array, so every back end already knows how to count it.

Already there and enough for a compiler: enums with payloads and
`switch`, structs with `mutating` methods, `throws`/`try`/`catch`,
dictionaries, closures, protocols, generics on types, files and command
line arguments.

## Next steps

1. Close gaps 1–5 above (each is a self-contained compiler PR, checked by
   the differential tests).
2. Port the parser. It is the first stage that needs `indirect` enums (or
   class-based AST nodes) and benefits from slices.
3. Port the type checker for a subset (the scalar core). This is where
   performance becomes a question: the Rust checker leans on hash maps
   and `Rc`-free borrowing, and tinyswift has reference counting.
4. Bootstrap: build the tinyswift-in-tinyswift front end with the Rust
   compiler, then have it check its own sources.

The whole compiler is about 30,000 lines of Rust. A self-hosted front end
(lexer, parser and checker for the language subset the compiler itself
uses) is the realistic goal. The backends can stay in Rust behind tinyIR.
