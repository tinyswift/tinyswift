// What a call is to give says what its closure gives, as in
// `let all: [any P] = xs.map { S($0) }`.
protocol Shape {
    var area: Double { get }
    func scaled(by k: Double) -> Self
}
struct Square: Shape {
    var side: Double
    var area: Double { side * side }
    func scaled(by k: Double) -> Square { Square(side: side * k) }
}
struct Strip: Shape {
    var length: Double
    var area: Double { length }
    func scaled(by k: Double) -> Strip { Strip(length: length * k * k) }
}

let sides = [1, 2]
let squares: [any Shape] = sides.map { Square(side: Double($0)) }
print(squares.map(\.area))
let maybe: [any Shape]? = (1...2).map { Strip(length: Double($0)) }
print(maybe!.count)
let doubles: [Double] = sides.map { _ in 1 }
let bytes: [UInt8] = sides.map { _ in 7 }
let optionals: [Int?] = sides.map { $0 }
let nothing: [Int?] = sides.map { _ in nil }
let anything: [Any] = sides.map { $0 }
print(doubles, bytes, optionals, nothing, anything)
let nested: [[Double]] = sides.map { _ in [1, 2] }
let flat: [Double] = sides.flatMap { _ in [1, 2] }
let several: [Double] = sides.map { x in
    let y = x * 2
    return y > 2 ? 1 : 0
}
print(nested, flat, several)

// Named tuples.
let pairs: [(key: Int, value: String)] = sides.map { ($0, "v\($0)") }
let numbered: [(index: Int, side: Int)] = sides.enumerated().compactMap { $1 > 1 ? ($0, $1) : nil }
let first: (key: Int, value: Int)? = sides.first.map { ($0, $0) }
print(pairs[1].value, numbered[0].side, first!.key)
struct Bag<K: Hashable> {
    var counts: [K: Int]
    func makeIterator() -> AnyIterator<(key: K, count: Int)> {
        var rest = counts
        return AnyIterator {
            guard let next = rest.first else { return nil }
            rest[next.key] = nil
            return Optional(next).map { ($0.key, $0.value) }
        }
    }
}
let entry = Bag(counts: ["a": 3]).makeIterator().next()!
print(entry.key, entry.count)

// Functions of the program, dictionaries, results.
func made<T>(_ n: Int, _ make: (Int) -> T) -> [T] { (0..<n).map(make) }
let shapes: [any Shape] = made(2) { Square(side: Double($0 + 1)) }
print(shapes[1].area)
let halves: [String: Double] = ["a": 1].mapValues { _ in 2 }
let result: Result<any Shape, Error> = Result { Square(side: 3) }
print(halves, try! result.get().area)
func total(_ all: [any Shape]) -> Double { all.map(\.area).reduce(0, +) }
print(total(sides.map { Strip(length: Double($0)) }))
print(sides.compactMap { $0 * 2 })

// An initializer takes what an `any Shape` holds.
struct AnyShape: Shape {
    private let _area: () -> Double
    private let _scaled: (Double) -> AnyShape
    let name: String
    init<S: Shape>(_ shape: S) {
        _area = { shape.area }
        _scaled = { AnyShape(shape.scaled(by: $0)) }
        name = "\(S.self)"
    }
    init<S: Shape>(twice shape: S) { self.init(shape.scaled(by: 2)) }
    var area: Double { _area() }
    func scaled(by k: Double) -> AnyShape { _scaled(k) }
}
final class Holder {
    let area: Double
    init?<S: Shape>(large shape: S) {
        if shape.area < 2 { return nil }
        area = shape.area
    }
}
let mixed: [any Shape] = [Square(side: 1), Strip(length: 5)]
for shape in mixed {
    let any = AnyShape(shape)
    print(any.name, any.scaled(by: 2).area, AnyShape(twice: shape).area, Holder(large: shape)?.area ?? 0.0)
}
print(mixed.map { AnyShape($0) }.map(\.name))

// `-(3)` with an operator of the program's own.
indirect enum Expr: ExpressibleByIntegerLiteral {
    case number(Int), negative(Expr)
    init(integerLiteral value: Int) { self = .number(value) }
    static prefix func - (a: Expr) -> Expr { .negative(a) }
    var text: String {
        switch self {
        case .number(let n): "\(n)"
        case .negative(let a): "neg(\(a.text))"
        }
    }
}
let plain: Expr = -3
let outer: Expr = -(3)
let both: Expr = -(-3)
print(plain.text, outer.text, both.text)
