// `some P` as the result of generic functions, of members of generic types
// and of protocol extensions: each instance has its own type behind it.
protocol Shape {
    func area() -> Double
}

struct Square: Shape {
    var side: Double
    func area() -> Double { side * side }
}

struct Two<A: Shape, B: Shape>: Shape {
    var a: A
    var b: B
    func area() -> Double { a.area() + b.area() }
}

extension Shape {
    func plus<O: Shape>(_ other: O) -> some Shape { Two(a: self, b: other) }
    func doubled() -> some Shape { plus(self) }
    var twice: some Shape { doubled() }
    var outline: some Shape { Square(side: area()) }
}

func pair<S: Shape>(_ s: S) -> some Shape { Two(a: s, b: s) }
func quad<S: Shape>(_ s: S) -> some Shape { pair(pair(s)) }

struct Box<T: Shape> {
    var content: T
    func both() -> some Shape { Two(a: content, b: content) }
    var three: some Shape { both().plus(content) }
    static func wrapped(_ t: T) -> some Shape { Box(content: t).both() }
    func with<U: Shape>(_ u: U) -> some Shape {
        if content.area() > 100 {
            return Two(a: content, b: u)
        }
        return Two(a: content, b: u)
    }
}

final class Numbers<Element: Comparable> {
    var items: [Element]
    init(_ items: [Element]) { self.items = items }
    func sorted() -> some Collection<Element> { items.sorted() }
    func largest(_ n: Int) -> some Sequence<Element> { items.sorted(by: >).prefix(n) }
}

enum Either<L: Shape, R: Shape> {
    case left(L), right(R)
    var shape: some Shape {
        switch self {
        case .left(let l): return Square(side: l.area())
        case .right(let r): return Square(side: r.area())
        }
    }
}

let one = Square(side: 1)
let two = Square(side: 2)
print(one.plus(two).area(), one.doubled().area(), two.twice.area())
print(one.plus(two).plus(two).area())
print(pair(two).area(), quad(one).area(), quad(pair(two)).area())
let box = Box(content: Square(side: 3))
print(box.both().area(), box.three.area(), Box.wrapped(one).area())
print(box.with(two).area(), box.with(box.both()).area())
let nums = Numbers([3, 1, 2])
print(nums.sorted().count, nums.sorted().first ?? 0, Array(nums.sorted()))
for n in nums.largest(2) {
    print(n)
}
let words = Numbers(["pear", "apple"])
print(words.sorted().map { $0 + "!" })
print(Either<Square, Square>.left(two).shape.area())

func total<S: Shape>(_ s: S, _ times: Int) -> Double {
    let shape = s.plus(s)
    return times == 0 ? shape.area() : shape.area() + total(s, times - 1)
}
print(total(two, 2))
var shapes: [any Shape] = [pair(one), box.three]
shapes.append(one.twice)
print(shapes.map { $0.area() })
// Of an `any P`, it is another one.
let bigger = shapes[1].outline
print(bigger.area(), shapes[0].outline.outline.area())
for s in shapes {
    print(s.outline.area())
}
