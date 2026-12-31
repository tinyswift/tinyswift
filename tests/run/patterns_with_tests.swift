// Each pattern of a case can have a test of its own.
enum Reading {
    case low(Int), high(Int), text(String), none
}
func shown(_ r: Reading) -> String {
    switch r {
    case .low(let x) where x < 0, .high(let x) where x > 100: "out of range \(x)"
    case .low(let x), .high(let x): "\(x)"
    case .text(let s) where s.isEmpty, .text(let s) where s == "?": "nothing in \"\(s)\""
    case .text(let s): s
    case .none: "none"
    }
}
for r in [Reading.low(-1), .low(1), .high(101), .high(5), .text(""), .text("?"), .text("a"), .none] {
    print(shown(r))
}
func sorted(_ n: Int, _ strict: Bool) -> [String] {
    var out: [String] = []
    switch n {
    case 0: out.append("zero"); fallthrough
    case 1 where strict, 2, 3 where !strict:
        let twice = n * 2
        out.append("small \(twice)")
        fallthrough
    default: out.append("rest")
    }
    return out
}
for n in 0...3 { print(sorted(n, true), sorted(n, false)) }

// Initializers of arrays and dictionaries by context.
struct Board {
    var cells: [[Int]]
    var names: [String: Int]
    init(size: Int) {
        cells = .init(repeating: .init(repeating: 0, count: size), count: size)
        names = .init()
    }
}
let board = Board(size: 2)
print(board.cells, board.names.isEmpty, [Int].init(repeating: 7, count: 2), [Character].init("ab"))

// A closure that gives `nil` before a value.
extension BinaryInteger {
    var digits: [Int] {
        let all = sequence(state: self) { (n: inout Self) -> Int? in
            guard n > 0 else { return nil }
            defer { n /= 10 }
            return Int(n % 10)
        }
        return Array(all).reversed()
    }
}
print(90210.digits, UInt8(255).digits)
let lengths = ["a", "", "ccc"].compactMap { s -> Int? in
    if s.isEmpty { return nil }
    return s.count
}
print(lengths)

// A projected value that its first value says the type of.
@propertyWrapper struct Clamped<V: Comparable> {
    private var value: V
    let range: ClosedRange<V>
    private(set) var projectedValue = false
    var wrappedValue: V {
        get { value }
        set {
            projectedValue = !range.contains(newValue)
            value = min(max(newValue, range.lowerBound), range.upperBound)
        }
    }
    init(wrappedValue: V, _ range: ClosedRange<V>) {
        self.range = range
        value = min(max(wrappedValue, range.lowerBound), range.upperBound)
    }
}
struct Audio {
    @Clamped(0...100) var volume = 150
}
var audio = Audio()
print(audio.volume, audio.$volume)
audio.volume = -5
print(audio.volume, audio.$volume)
