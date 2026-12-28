# Getting started with tinyswift

This guide goes from nothing to a small web server and a WebAssembly
module. It takes about ten minutes. You need no Swift experience, but
if you know Swift, all of this is Swift: tinyswift compiles a subset of it.

Every command and program here is run by CI on each platform, exactly as
written (`scripts/check-guide.py`).

## Install

> **There is no release yet.** Until 0.1.0 is out, build tinyswift
> [from source](#from-source); the rest of this guide works the same.

On Linux (x86-64, ARM64 or RISC-V, any distribution) and macOS 11 or later:

```
curl -fsSL https://raw.githubusercontent.com/tinyswift/tinyswift/main/install.sh | sh
export PATH="$HOME/.tinyswift/bin:$PATH"
```

The script puts everything in `~/.tinyswift`, without root, and checks the
download's checksum. Add the `export` line to your shell's profile. Run the
script again to update, and delete the directory to uninstall. On Windows,
use WSL.

tinyswift makes executables with the C compiler you have, so install one if
`cc --version` finds none:

| System | Command |
| --- | --- |
| macOS | `xcode-select --install` |
| Debian, Ubuntu | `sudo apt install gcc libc6-dev` |
| Fedora | `sudo dnf install gcc` |
| Alpine | `apk add build-base` |

### From source

With [Rust](https://rustup.rs) 1.97 or later:

```
git clone https://github.com/tinyswift/tinyswift
cd tinyswift
cargo build --release
mkdir -p ~/.tinyswift/bin
cp target/release/tinyswift ~/.tinyswift/bin/
cp -r packages ~/.tinyswift/
export PATH="$HOME/.tinyswift/bin:$PATH"
```

## Run a program

Save this as `hello.swift`:

<!-- file: hello.swift -->
```swift
let names = ["Ada", "Grace", "Barbara"]
for (i, name) in names.enumerated() {
    print("\(i + 1). Hello, \(name)!")
}
```

<!-- run -->
```sh
tinyswift run hello.swift
```

<!-- output -->
```
1. Hello, Ada!
2. Hello, Grace!
3. Hello, Barbara!
```

`tinyswift build` makes an executable that runs on its own:

<!-- run -->
```sh
tinyswift build hello.swift -o hello
./hello
```

## Start a package

Anything bigger than one file is a package:

<!-- run -->
```sh
tinyswift new shapes
cd shapes
tinyswift run
```

<!-- output -->
```
Hello, world!
```

It has a manifest, `tinyswift.toml`, sources in `Sources/` and tests in
`Tests/`. Replace `Sources/greeting.swift` with a file about shapes:

<!-- run -->
```sh
rm Sources/greeting.swift Tests/greeting_tests.swift
```

<!-- file: Sources/shape.swift -->
```swift
enum ShapeError: Error {
    case negativeSize(Double)
}

enum Shape {
    case circle(radius: Double)
    case rectangle(width: Double, height: Double)

    func area() throws -> Double {
        switch self {
        case .circle(let r):
            guard r >= 0 else { throw ShapeError.negativeSize(r) }
            return 3.14159 * r * r
        case .rectangle(let w, let h):
            guard w >= 0, h >= 0 else { throw ShapeError.negativeSize(min(w, h)) }
            return w * h
        }
    }
}
```

`Sources/main.swift` is where the program starts:

<!-- file: Sources/main.swift -->
```swift
let shapes: [Shape] = [.circle(radius: 1), .rectangle(width: 2, height: 3), .circle(radius: -1)]
for shape in shapes {
    do {
        print("\(shape) has area \(try shape.area())")
    } catch {
        print("\(shape) has no area: \(error)")
    }
}
```

<!-- run -->
```sh
tinyswift run
```

<!-- output -->
```
circle(radius: 1.0) has area 3.14159
rectangle(width: 2.0, height: 3.0) has area 6.0
circle(radius: -1.0) has no area: negativeSize(-1.0)
```

Leave a case out of the `switch`, forget the `try`, or use a value after it
was moved, and the compiler says so, with the place in your code.

## Test it

<!-- file: Tests/shape_tests.swift -->
```swift
import Testing
@testable import shapes

@Test func rectangleArea() throws {
    #expect(try Shape.rectangle(width: 2, height: 3).area() == 6)
}

@Test("negative sizes are errors") func negativeSize() {
    #expect((try? Shape.circle(radius: -1).area()) == nil)
}
```

<!-- run -->
```sh
tinyswift test
```

<!-- output -->
```
◇ Test run started.
✔ Test rectangleArea() passed.
✔ Test "negative sizes are errors" passed.
✔ Test run with 2 tests passed.
```

`tinyswift fmt` formats the package.

<!-- run -->
```sh
tinyswift fmt
cd ..
```

## Use all CPU cores

Child tasks run on all cores, and the compiler checks that they share
nothing they could race on:

<!-- file: primes.swift -->
```swift
func countPrimes(_ range: Range<Int>) async -> Int {
    var count = 0
    for n in range where n > 1 {
        var d = 2
        while d * d <= n && n % d != 0 {
            d += 1
        }
        if d * d > n {
            count += 1
        }
    }
    return count
}

let total = await withTaskGroup(of: Int.self) { group in
    for i in 0..<20 {
        group.addTask { await countPrimes(i * 10_000..<(i + 1) * 10_000) }
    }
    var sum = 0
    for await count in group {
        sum += count
    }
    return sum
}
print("\(total) primes below 200000")
```

<!-- run -->
```sh
tinyswift run primes.swift
```

<!-- output -->
```
17984 primes below 200000
```

## Write a web server

tinyswift comes with two packages: `Net` (TCP and HTTP) and `TLS`. There is
no public package registry yet, so copy `Net` into your project:

<!-- run -->
```sh
tinyswift new server
cd server
rm Sources/greeting.swift Tests/greeting_tests.swift
cp -r ~/.tinyswift/packages/Net .
```

<!-- file: tinyswift.toml -->
```toml
[package]
name = "server"
version = "0.1.0"

[dependencies]
Net = { path = "Net" }
```

<!-- file: Sources/main.swift -->
```swift
import Net

print("Listening on http://localhost:8080")
let listening = serveHTTP(port: 8080) { request in
    switch request.path {
    case "/":
        return HTTPResponse(text: "Hello from tinyswift!\n")
    default:
        return HTTPResponse(status: 404, text: "There is no \(request.path) here.\n")
    }
}
if !listening {
    print("Port 8080 is taken")
}
```

<!-- run in the background -->
```sh
tinyswift run
```

and in another terminal:

<!-- run -->
```sh
curl http://localhost:8080/
curl http://localhost:8080/nothing
```

<!-- output -->
```
Hello from tinyswift!
There is no /nothing here.
```

Each connection has a task of its own, so a slow client holds up nobody.

## Build for release

By default tinyswift compiles through C. For the fastest program, let LLVM
optimize it (this needs clang 15 or later); while you work, Cranelift builds fastest:

<!-- run -->
```sh
tinyswift build --backend=llvm -o server-release
tinyswift build --backend=cranelift -o server-debug
cd ..
```

## Compile to WebAssembly

This needs no other tools at all:

<!-- run -->
```sh
tinyswift emit-wasm hello.swift -o hello.wasm
```

Run it with any WASI runtime, such as [wasmtime](https://wasmtime.dev):

<!-- run if there is wasmtime -->
```sh
wasmtime hello.wasm
```

<!-- output -->
```
1. Hello, Ada!
2. Hello, Grace!
3. Hello, Barbara!
```

## Next steps

* **Your editor:** `tinyswift lsp` is a language server with errors,
  completion, hover and go-to-definition; the
  [README](../README.md#editors) shows how to set it up.
* **AI agents:** `claude mcp add tinyswift -- tinyswift mcp` gives a coding
  agent the compiler as a tool ([more](../README.md#ai-agents)).
* **The language:** the [README](../README.md) goes through what works
  today: ownership, C libraries, concurrency, files, JSON, firmware.
  What is Swift but not in tinyswift yet is an error that says so.
* **No install:** try programs in the
  [playground](https://tinyswift.github.io/tinyswift/).
* **Something wrong?** [Open an issue](https://github.com/tinyswift/tinyswift/issues)
  with the program and what you expected.
