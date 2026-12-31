// A closure that gives a member without its type, which the result says.
enum Shape: Equatable {
    case dot
    case circle(Int)
    static let unit = Shape.circle(1)
}
struct Point: Equatable {
    var x: Int
    var y = 0
    static let zero = Point(x: 0)
}
let shapes: [Shape] = [1, 2].map { .circle($0) }
print(shapes)
let more: [Shape] = (0..<3).map { $0 == 0 ? .dot : .circle($0) }
print(more)
let points: [Point] = [3, 4].map { .init(x: $0) }
print(points.map { $0.x }, points.count)
let some: [Shape] = [1, 2, 3].map { n in
    if n == 2 {
        return .dot
    }
    return .unit
}
print(some)
func circles(_ sizes: Set<Int>) -> [Shape] {
    return sizes.sorted().map { .circle($0) }
}
print(circles([5, 7]))
let kept: [Shape] = [1, 2, 3].compactMap { $0 == 2 ? nil : Shape.circle($0) }
print(kept)

func mapped<A, B>(_ xs: [A], _ f: (A) throws -> B) rethrows -> [B] {
    var all: [B] = []
    for x in xs {
        all.append(try f(x))
    }
    return all
}
let own: [Shape] = mapped(["a", "bc"]) { .circle($0.count) }
print(own)
let limits: [Int8] = mapped([1, 2]) { _ in .max }
print(limits)
let maybe: [Shape]? = [4].map { .circle($0) }
print(maybe!)
let rolls: [Int] = (0..<20).map { _ in .random(in: 1...6) }
print(rolls.count, rolls.allSatisfy { (1...6).contains($0) })
let table: [[Point]] = (0..<2).map { row in (0..<2).map { .init(x: $0, y: row) } }
print(table.count, table[1][1] == Point(x: 1, y: 1))
let flat: [Shape] = [1, 2].flatMap { [.dot, .circle($0)] }
print(flat)
