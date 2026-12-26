// A subclass sets its own default values before `super.init` runs.
func mk(_ n: Int) -> Int { print("mk", n); return n }
class A { var a = mk(1) }
final class B: A { var b = mk(2); var c = mk(3) }
print(B().b)
class C: A { var d = mk(4); override init() { print("in"); super.init(); print("out") } }
print(C().d)
class P { weak var w: A?; var l = "p" + "q"; init() {} }
final class Q: P { let z = "z" + "y"; weak var u: A?; override init() { super.init(); l += z } }
let q = Q(); print(q.l, q.w == nil, q.u == nil, q.z)
