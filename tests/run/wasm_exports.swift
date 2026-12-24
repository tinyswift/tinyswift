// `@_expose(wasm)` functions are exported from the Wasm module and the
// component; elsewhere they are ordinary functions. tests/compile.rs
// (`wasm_exports`) calls the exports from Node and wasmtime.

@_expose(wasm, "add")
func add(_ a: Int32, _ b: Int32) -> Int32 {
    return a &+ b
}

@_expose(wasm)
func scale(x: Double, by k: Double) -> Double {
    return x * k
}

@_expose(wasm, "count_words")
func countWords(_ n: Int) -> Int {
    var words: [String] = []
    for i in 0..<n {
        words.append("w\(i)")
    }
    print("made \(words.count) words")
    return words.count
}

@_expose(wasm, "isEven")
func isEven(_ x: UInt8) -> Bool {
    return x % 2 == 0
}

@_expose(wasm)
func greet() {
    print("hi from Swift")
}

// Strings cross as UTF-8 (the component model's canonical ABI).
@_expose(wasm)
func welcome(_ name: String, times: Int32) -> String {
    var out = ""
    for _ in 0..<times {
        out += "Hello, \(name)! "
    }
    return out
}

@_expose(wasm, "count_chars")
func countChars(_ s: String) -> Int {
    return s.count
}

print(add(2, 40))
print(scale(x: 1.5, by: 4))
print(countWords(3))
print(isEven(4), isEven(255))
greet()
print(welcome("Swift", times: 2))
print(countChars("héllo"))
