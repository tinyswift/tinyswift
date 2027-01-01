enum Tree<T> { case leaf(T), node([Tree<T>]); indirect case link(Tree<T>, name: String) }
func size(_ t: Tree<Int>) -> Int {
    switch t {
    case Tree<Int>.leaf(let x) where x > 5: 100
    case Tree<Int>.leaf: 1
    case let Tree<Int>.node(kids): kids.map(size).reduce(0, +)
    case Tree<Int>.link(let t, name: "x"): size(t) * 2
    case Tree.link(let t, _): size(t)
    }
}
print(size(.node([.leaf(1), .leaf(9), .link(.leaf(2), name: "x"), .link(.leaf(2), name: "y")])))
enum Failed<T>: Error { case missing(T), late }
func f(_ n: Int) throws { switch n { case 0: throw Failed<Int>.missing(4); case 1: throw Failed<String>.missing("k"); case 2: throw Failed<Int>.late; default: break } }
for i in 0..<4 {
    do { try f(i); print("fine") }
    catch Failed<Int>.missing(let n) { print("number", n) }
    catch let Failed<String>.missing(s) { print("text", s) }
    catch Failed<Int>.late { print("late") }
}
let t: Tree<Int>? = .leaf(3)
if case Tree<Int>.leaf(let x)? = t { print(x) }
if case Optional<Int>.some(let v) = Optional(4) { print(v) }
let e: any Error = Failed<Int>.late
switch e { case Failed<Int>.missing(let n): print(n); case Failed<Int>.late: print("e late"); default: print("other") }
