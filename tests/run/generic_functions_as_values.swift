// Generic functions as the values that other functions take.
func id<T>(_ x: T) -> T { x }

func pair<T, U>(_ a: T, _ b: U) -> (T, U) { (a, b) }

func apply<A, B>(_ f: (A) -> B, _ a: A) -> B { f(a) }

func apply<A, B, C>(_ f: (A, B) -> C, _ a: A, _ b: B) -> C { f(a, b) }

print([1, 2].map(id), Optional(3).map(id)!, apply(id, "x"))
print(apply(max, 1, 2), apply(pair, 1, "b").1, apply(+, 1.5, 2.5))

let numbers = [4, 1, 3]
print(numbers.reduce(.max, min), numbers.reduce(.min, max), numbers.reduce(.min) { max($0, $1) })
print(numbers.reduce(0, max), zip(numbers, [2, 2, 2]).map(max), zip(numbers, ["a", "b", "c"]).map(pair)[1])

let counts = Dictionary([("a", 1), ("b", 5), ("a", 3)], uniquingKeysWith: max)
print(counts["a"]!, counts.merging(["a": 2, "b": 9], uniquingKeysWith: min)["a"]!)

let choose: (Int, Int) -> Int = max
let both: [(Int, Int) -> Int] = [choose, min]
print(choose(3, 8), both.map { $0(1, 2) })
