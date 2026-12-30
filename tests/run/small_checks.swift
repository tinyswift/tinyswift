// `if let _`, `~=`, and closures after subscripts.
let x: Int? = 4
let none: String? = nil
if let _ = x { print("some") }
if let _ = none { print("wrong") } else { print("none") }
func check(_ v: Int?) -> Bool {
    guard let _ = v, let w = v else { return false }
    return w > 0
}
print(check(3), check(nil))
let r = 1..<5
print(r ~= 7, r ~= 2, 1...3 ~= 3, 5 ~= 5, "a" ~= "b", (3...) ~= 9)
struct Grid {
    subscript(_ n: Int, _ f: (Int) -> Int) -> Int { return f(n) }
    subscript(row row: Int, col col: Int, _ f: (Int, Int) -> Int) -> Int { return f(row, col) }
}
let g = Grid()
print(g[3] { $0 * 2 }, g[row: 3, col: 4] { $0 * 10 + $1 })
