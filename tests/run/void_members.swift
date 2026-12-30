// Members and results of type `Void`.
protocol P { var done: Void { get }; func go() -> Void; static var all: Void { get } }
struct S: P { var done: Void { print("done") }; func go() -> () { print("go") }; static var all: () { print("all") } }
class C: P { var done: () { print("C.done") }; func go() { print("C.go") }; class var all: () { print("C all") }; var kept: Void = () }
class D: C { override var done: () { print("D.done") } }
let ps: [any P] = [S(), C(), D()]
for p in ps { p.done; print(p.done, p.go()) }
func f<T: P>(_ t: T) { t.done; print(t.go(), T.all); T.all }
f(S()); f(D())
S.all
print(S.all)
let d = D(); d.kept = (); d.kept = print("x"); print(d.kept)
let m: C? = d
m?.done
m?.go()
let q = d.done as Void
let w: ()? = print("y")
if m?.go() == nil { print("no") } else { print("yes") }
let fs: [() -> Void] = [{ print("z") }]
fs.map { $0() }.forEach { print($0) }
let dd = (print("t"), 3)
print(dd, w != nil, q)
