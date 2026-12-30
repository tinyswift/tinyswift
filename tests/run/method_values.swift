// Methods, initializers and functions used as values.
struct Point: Equatable {
    var x: Int, y = 0
    init(x: Int) { self.x = x }
    init(_ x: Int, _ y: Int) { self.x = x; self.y = y }
    func added(to n: Int) -> Int { x + y + n }
    func scaled(_ k: Int) -> Point { Point(x * k, y * k) }
    static func make(_ n: Int) -> Point { Point(n, n) }
    func all(_ xs: [Int]) -> [Int] { xs.map(added) }
    static func pair(_ xs: [Int]) -> [Point] { xs.map(make) }
}
print([1, 2].map(String.init), ["1", "x"].compactMap(Int.init), ["3.5"].map(Double.init))
print([1, 2].map(Point.init(x:)).map { $0.x })
let convert: (Int, Int) -> Point = Point.init
print(convert(3, 4).y)
print([1, 2].map(Point.make).map { $0.y })
print([1, 2].map(Point(1, 2).added), Point(4, 0).all([1, 2]), Point.pair([7]).count)
let scale = Point.scaled
print(scale(Point(1, 2))(3) == Point(3, 6))
let bound = Point(5, 6).scaled
print(bound(2).x)

struct Named { var name: String, age: Int }
print(zip(["a", "b"], [1, 2]).map(Named.init).map { "\($0.name)\($0.age)" })

// The value is worked out once, when the function is made.
final class Counter {
    var n = 0
    func next(_ k: Int) -> Int { n += k; return n }
    func reset() { n = 0 }
    deinit { print("free counter") }
}
func counter() -> Counter { print("made"); return Counter() }
func count() {
    let next = counter().next
    print(next(1), next(2), [3, 4].map(next))
    let reset: () -> Void
    let c = Counter()
    reset = c.reset
    _ = c.next(5)
    reset()
    print(c.n)
}
count()

print([3, 1, 2].reduce(0, max), [3, 1, 2].reduce(9, min), [-1, 2].map(abs))
func twice<T>(_ x: T) -> [T] { [x, x] }
print([1, 2].map(twice))
enum Shape { case square(Int), circle(Double) }
func area(_ s: Shape) -> Int { switch s { case .square(let a): return a * a; case .circle: return 0 } }
print([2, 3].map(Shape.square).map(area))
let words: Set = ["a", "b"]
print(["a", "c"].filter(words.contains), ["ab", "b"].filter("ab".hasPrefix))
struct Failure: Error {}
struct Parser { func parse(_ s: String) throws -> Int { guard let n = Int(s) else { throw Failure() }; return n } }
print((try? ["1", "2"].map(Parser().parse)) ?? [], (try? ["1", "z"].map(Parser().parse)) ?? [])
extension Int { func plus(_ n: Int) -> Int { self + n } }
print([1, 2].map(10.plus))
