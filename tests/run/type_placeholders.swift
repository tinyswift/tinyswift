// `_` stands for a type that the value tells.
struct Pair<A, B> {
    var a: A
    var b: B
}
let numbers: [_] = [1, 2, 3]
let ages: [String: _] = ["Ann": 31]
let names: Set<_> = ["x", "x"]
let pair: Pair<_, String> = Pair(a: 1.5, b: "y")
print(numbers.count, ages["Ann"] ?? 0, names.count, pair.a + 1, pair.b)
print(Set<_>([1, 1, 2]).count, Array<_>(repeating: 1.5, count: 2))
let made = Pair<_, _>(a: 1, b: "z")
print(made.a + 1, made.b)
let maybe: _? = 4
print((maybe ?? 0) + 1)
let cast = [1, 2] as [_]
print(cast.reduce(0, +))
func half() -> [Double] {
    let all: [_] = [1, 2.5]
    return all.map { $0 / 2 }
}
print(half())
