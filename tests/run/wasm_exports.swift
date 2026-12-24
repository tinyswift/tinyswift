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

// Arrays of numbers and Bools cross as lists, laid out as Swift stores them.
@_expose(wasm)
func total(_ xs: [Int32]) -> Int64 {
    var sum: Int64 = 0
    for x in xs {
        sum += Int64(x)
    }
    return sum
}

@_expose(wasm)
func squares(_ n: Int32) -> [Double] {
    var out: [Double] = []
    for i in 0..<n {
        out.append(Double(i) * Double(i))
    }
    return out
}

@_expose(wasm)
func flip(_ bits: [Bool]) -> [Bool] {
    return bits.map { !$0 }
}

// And arrays of strings, as lists of strings.
@_expose(wasm)
func words(_ s: String) -> [String] {
    return s.split(separator: " ").map { String($0) }
}

@_expose(wasm, "join_all")
func joinAll(_ parts: [String], with sep: String) -> String {
    return parts.joined(separator: sep)
}

// Structs of numbers and Bools are records.
struct Point {
    var x: Double
    var y: Double
}

struct Stats {
    var count: Int32
    var mean: Double
    var positive: Bool
}

@_expose(wasm)
func midpoint(_ a: Point, _ b: Point) -> Point {
    return Point(x: (a.x + b.x) / 2, y: (a.y + b.y) / 2)
}

@_expose(wasm)
func norm(_ p: Point) -> Double {
    return p.x * p.x + p.y * p.y
}

@_expose(wasm)
func summarize(_ xs: [Double]) -> Stats {
    var sum = 0.0
    for x in xs {
        sum += x
    }
    let mean = xs.isEmpty ? 0.0 : sum / Double(xs.count)
    return Stats(count: Int32(xs.count), mean: mean, positive: mean > 0)
}

// Enums without payloads are enums, passed as their case's index.
enum Direction {
    case north
    case east
    case south
    case west
}

@_expose(wasm)
func turn(_ d: Direction, clockwise: Bool) -> Direction {
    switch d {
    case .north: return clockwise ? .east : .west
    case .east: return clockwise ? .south : .north
    case .south: return clockwise ? .west : .east
    case .west: return clockwise ? .north : .south
    }
}

// Enums with payloads are variants.
enum Reading {
    case celsius(Double)
    case fahrenheit(Double)
    case missing
}

@_expose(wasm)
func celsius(_ r: Reading) -> Double {
    switch r {
    case .celsius(let c): return c
    case .fahrenheit(let f): return (f - 32) * 5 / 9
    case .missing: return -273.15
    }
}

@_expose(wasm)
func measure(_ c: Double, valid: Bool) -> Reading {
    return valid ? .celsius(c) : .missing
}

print(add(2, 40))
print(scale(x: 1.5, by: 4))
print(countWords(3))
print(isEven(4), isEven(255))
greet()
print(welcome("Swift", times: 2))
print(countChars("héllo"))
print(total([1, 2, 3]), squares(3), flip([true, false]))
print(words("a bb  ccc"), joinAll(["x", "", "z"], with: "-"))
print(midpoint(Point(x: 0, y: 0), Point(x: 2, y: 4)).y, norm(Point(x: 3, y: 4)), summarize([1, 2, 6]).mean)
print(turn(.north, clockwise: true), turn(.north, clockwise: false))
print(celsius(.fahrenheit(212)), measure(5, valid: false))
