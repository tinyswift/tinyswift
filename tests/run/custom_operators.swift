// Operators in protocols, generic types, classes, closures and extensions.
infix operator <+> : AdditionPrecedence
infix operator |> : Pipe
infix operator ??= : AssignmentPrecedence
infix operator ∘ : MultiplicationPrecedence
prefix operator ++
postfix operator %
infix operator =~
precedencegroup Pipe {
    associativity: left
    higherThan: AssignmentPrecedence
    lowerThan: TernaryPrecedence
}

protocol Joins {
    static func <+> (a: Self, b: Self) -> Self
}

extension Int: Joins {
    static func <+> (a: Int, b: Int) -> Int { a * 10 + b }
}

struct Pair<T: Joins>: Joins {
    var a: T
    var b: T
    static func <+> (x: Pair<T>, y: Pair<T>) -> Pair<T> { Pair(a: x.a <+> y.a, b: x.b <+> y.b) }
}

func joined<T: Joins>(_ xs: [T]) -> T {
    var r = xs[0]
    for x in xs.dropFirst() {
        r = r <+> x
    }
    return r
}

func |> <A, B>(x: A, f: (A) -> B) -> B { f(x) }
func ??= <T>(a: inout T?, b: @autoclosure () -> T) {
    if a == nil {
        a = b()
    }
}
func ∘ <A, B, C>(f: @escaping (B) -> C, g: @escaping (A) -> B) -> (A) -> C { { f(g($0)) } }
prefix func ++ (x: inout Int) -> Int {
    x += 1
    return x
}
postfix func % (x: Double) -> Double { x / 100 }
func =~ (s: String, t: String) -> Bool { s.contains(t) }

final class Counter {
    var n = 0
    static func += (c: Counter, k: Int) { c.n += k }
    static func -= (c: inout Counter, k: Int) { c.n -= k }
}

enum Level: Int, Comparable {
    case low, mid, high
    static func < (a: Level, b: Level) -> Bool { a.rawValue < b.rawValue }
    static func | (a: Level, b: Level) -> Level { a < b ? b : a }
    static prefix func ! (a: Level) -> Level { a == .low ? .high : .low }
    static prefix func ~ (a: Level) -> Int { -a.rawValue }
}

func fails(_ x: Int) throws -> Int { x }
infix operator +!
struct Oops: Error {}
func +! (a: Int, b: Int) throws -> Int {
    if b == 0 { throw Oops() }
    return a + b
}

print(1 <+> 2 <+> 3, Pair(a: 1, b: 2) <+> Pair(a: 3, b: 4))
print(joined([4, 5, 6]), joined([Pair(a: 1, b: 1), Pair(a: 2, b: 3)]))
print([3, 1, 2] |> { $0.sorted() } |> { $0.map { x in x * 2 } })
var name: String? = nil
name ??= "first"
name ??= "second"
print(name ?? "none")
let twice = { (x: Int) in x * 2 }
let next = { (x: Int) in x + 1 }
print((twice ∘ next)(5), (next ∘ twice ∘ twice)(5))
var i = 1
print(++i + ++i, i)
let bump = { ++i }
print(bump(), i)
print(50.0%, 2.0 * 25.0%)
print("hello" =~ "ell", !("hello" =~ "x"))
var c = Counter()
c += 5
c -= 2
print(c.n)
print(Level.low | .high, !Level.low, ~Level.high, Level.mid | Level.low)
do {
    print(try 1 +! 2)
    print(try 1 +! 0)
} catch {
    print("oops")
}
let xs = [Level.low, Level.mid].reduce(Level.low, |)
print(xs, [1, 2, 3].reduce(0, <+>))
struct Box {
    var items: [Int] = []
    static func + (b: Box, x: Int) -> Box { Box(items: b.items + [x]) }
    static func + (b: Box, x: String) -> Box { Box(items: b.items + [x.count]) }
    static func += (b: inout Box, x: Int) { b.items.append(x) }
    static func == (b: Box, n: Int) -> Bool { b.items.count == n }
}
var boxes = [Box(), Box()]
boxes[0] += 7
boxes[1] += 8
print(boxes[0] + 1 + "four", boxes[1].items, boxes[1] == 1)
struct Holder { var box = Box() }
var h = Holder()
h.box += 3
print(h.box.items)
