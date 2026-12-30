// The library's protocols as types, without `any`.
func show(_ x: CustomStringConvertible, and y: CustomStringConvertible) -> [CustomStringConvertible] { return [x, y] }
struct Box { var v: CustomStringConvertible; var all: [String: CustomStringConvertible] = [:] }
var b = Box(v: 1.5)
b.all["a"] = "z"
b.v = true
func grow(_ x: inout CustomStringConvertible) { x = "\(x)!" }
var c: CustomStringConvertible = 12
grow(&c)
print(show(1, and: "b"), b.v, b.all["a"] ?? 0, c)
func same<T: Hashable, U: Equatable>(_ a: T, _ b: U) -> Hashable { return a }
print(same(1, 2), 3 as CustomStringConvertible)
typealias T = Hashable
let x: T = 1
print(x)
