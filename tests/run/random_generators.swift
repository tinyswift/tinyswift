// Random numbers from a generator of the program are the same as in Swift.
struct Steps: RandomNumberGenerator {
    var state: UInt64
    mutating func next() -> UInt64 {
        state = state &* 6_364_136_223_846_793_005 &+ 1_442_695_040_888_963_407
        return state ^ (state >> 31)
    }
}
var g = Steps(state: 42)
print((0..<8).map { _ in Int.random(in: 1...6, using: &g) })
print((0..<8).map { _ in Int.random(in: -100..<100, using: &g) })
print((0..<8).map { _ in UInt8.random(in: 0...255, using: &g) })
print((0..<4).map { _ in Int8.random(in: -128..<127, using: &g) })
print(UInt64.random(in: 0...UInt64.max, using: &g), Int32.random(in: Int32.min...Int32.max, using: &g))
print(UInt16.random(in: 9...9, using: &g))
let r = 10..<20
print(Int.random(in: r, using: &g), Int.random(in: 5...7, using: &g))
print((0..<8).map { _ in Bool.random(using: &g) })
print(Double.random(in: 0..<1, using: &g), Double.random(in: -2...2, using: &g))
print(Float.random(in: 0..<1, using: &g), Float.random(in: 5...6, using: &g))
var deck = Array(1...10)
deck.shuffle(using: &g)
print(deck, deck.shuffled(using: &g))
print(["a", "b", "c", "d"].randomElement(using: &g)!, "hello".randomElement(using: &g)!)
print((1..<50).randomElement(using: &g)!, (1...50).randomElement(using: &g)!, (1...5).shuffled(using: &g))
print([Int]().randomElement(using: &g) ?? -1)
let raw: UInt32 = g.next()
print(raw, g.next(upperBound: UInt(1000)), g.next())

func roll<G: RandomNumberGenerator>(_ n: Int, with g: inout G) -> [Int] {
    return (0..<n).map { _ in Int.random(in: 1...20, using: &g) }
}
print(roll(5, with: &g))
func pick<T: FixedWidthInteger>(_ low: T, _ high: T, _ g: inout some RandomNumberGenerator) -> T {
    return T.random(in: low...high, using: &g)
}
print(pick(UInt16(3), 900, &g), pick(-7, 7, &g))

// The system's generator, and none.
var system = SystemRandomNumberGenerator()
let x = Int.random(in: 1...3, using: &system)
print((1...3).contains(x), UInt8.random(in: 7...7), Int64.random(in: 5..<6), Float.random(in: 2...2))
let wide = UInt32.random(in: 10..<20)
print((10..<20).contains(wide), (0..<100).allSatisfy { _ in (-5...5).contains(Int8.random(in: -5...5)) })

// A range of literals takes the type of the result.
func middle<T: FixedWidthInteger>(of r: Range<T>) -> T {
    return r.lowerBound + (r.upperBound - r.lowerBound) / 2
}
let m: UInt8 = middle(of: 100..<200)
print(m, middle(of: 0..<10) as Int16)
