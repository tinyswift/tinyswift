// Numbers in literals of tuples and arrays, and `==` of tuples.
let x = [[0.5, 1], [2, 4]]
print(x)
let y = [1, 2.5]
print(y, [[1], [2.5]], ["a": 1, "b": 2.5].count)
print((2.5, 1) > (2, 0), (1, "a") == (1, "a"))
struct M<T: Numeric>: ExpressibleByArrayLiteral { var g: [T]; init(arrayLiteral e: [T]...) { g = e.flatMap { $0 } } }
let m: M = [[0.5, 1], [2, 4]]
print(m.g)
func g<T: Numeric>(_ x: [[T]]) -> T { x[0][0] }
print(g([[1, 2], [0.5]]))
let a = (1, "a")
print(a == (1, "a"), a != (2, "a"), a < (2, "a"), a == (1, "b"), a != (1, "a"))
let p = (x: 1, y: 2.5)
print(p == (1, 2.5), (1, 2, 3) == (1, 2, 4))
func same<T: Equatable, U: Equatable>(_ a: (T, U), _ b: (T, U)) -> Bool { a == b }
print(same((1, "x"), (1, "x")), same((1.5, true), (1.5, false)))
let table = ["a": [1, 2], "b": [0.5]]
print(table["a"]![1], [(1, 2.5), (2.5, 1)].map { $0.0 + $0.1 })
