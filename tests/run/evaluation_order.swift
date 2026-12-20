// Swift evaluates left to right: arguments, interpolations, operands, and
// an assignment's subscripts before the value it stores.
func f(_ x: Int) -> Int {
    print("f", x)
    return x
}
print("a=\(f(1)) b=\(f(2) > f(3))", f(4), separator: "; ")
print(f(5) &+ f(6), [f(7), f(8)], min(f(9), f(10)))
var a = [1, 2]
a[f(0)] = f(5)
a[f(1)] += f(6)
var d: [String: Int] = [:]
d["\(f(1))"] = f(2)
var grid = [[0, 0], [0, 0]]
grid[f(1)][f(0)] = f(9)
print(a, d, grid)
