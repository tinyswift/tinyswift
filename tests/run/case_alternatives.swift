// A case with several patterns that bind the same names, and a ternary
// as the sequence of a for-in loop.
indirect enum Tree {
    case leaf(Int)
    case pair(Tree, Tree)
    case tagged(String, Int)
    case labeled(Int, String)
    case empty
}

func weight(_ t: Tree) -> Int {
    switch t {
    case .leaf(let n), .tagged(_, let n), .labeled(let n, _):
        return n
    case .pair(let a, let b):
        return weight(a) + weight(b)
    case .empty:
        return 0
    }
}

func name(_ t: Tree) -> String {
    switch t {
    case .tagged(let s, let n), .labeled(let n, let s) where n > 0:
        // The `where` clause applies to the last pattern only.
        return "\(s)#\(n)"
    case .labeled:
        return "nonpositive"
    default:
        return "-"
    }
}

let t = Tree.pair(.leaf(1), .pair(.tagged("x", 2), .labeled(3, "y")))
print(weight(t))
print(name(.tagged("a", 1)), name(.labeled(2, "b")), name(.tagged("c", 0)), name(.labeled(0, "d")), name(.empty))

func small(_ n: Int, _ strict: Bool) -> String {
    switch n {
    case 0, 1 where strict:
        return "small"
    default:
        return "other"
    }
}
print(small(0, false), small(1, false), small(1, true))

let o: Int? = 7
switch o {
case .some(let v) where v > 10:
    print("far", v)
case .some(let v):
    print("near", v)
case .none:
    print("none")
}

let reversed = true
for x in reversed ? [3, 2, 1] : [1, 2, 3] {
    print(x, terminator: " ")
}
print()
for x in !reversed ? [1] : [4, 5, 6] where x != 5 {
    print(x, terminator: " ")
}
print()
