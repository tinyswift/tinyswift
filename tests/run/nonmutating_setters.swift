// A `nonmutating` setter works on constants: it changes something else.
final class Box {
    var v = 1
    var xs = [1, 2, 3]
}

protocol HasV {
    var v: Int { get nonmutating set }
}

struct S: HasV {
    let b = Box()
    var v: Int {
        get { b.v }
        nonmutating set { b.v = newValue }
    }
    subscript(i: Int) -> Int {
        get { b.xs[i] }
        nonmutating set { b.xs[i] = newValue }
    }
    func bump() {
        v += 1
        self.v += 1
        self[0] += 5
        self[1] = 9
    }
}

struct W { let s = S() }

enum E {
    case a(Box)
    var n: Int {
        get {
            if case .a(let b) = self { return b.v }
            return 0
        }
        nonmutating set {
            if case .a(let b) = self { b.v = newValue }
        }
    }
}

func make() -> S { S() }
func show<T: HasV>(_ t: T) { print(t.v) }

let s = S()
s.v = 5
s.v += 2
s[2] = 30
s[2] += 1
s.bump()
print(s.v, s.b.xs)
make().v = 3
show(s)
let w = W()
w.s.v = 8
w.s[0] = 7
print(w.s.v, w.s.b.xs)
let e = E.a(Box())
e.n = 4
print(e.n)
