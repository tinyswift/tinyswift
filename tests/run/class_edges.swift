// Class references through computed properties, user ==, enum payloads
// with guards, loops, optional chains and temporaries; the test suite
// checks that no object leaks (against the C backend).

final class K: Equatable {
    var v: Int
    var link: K?
    init(_ v: Int) { self.v = v }
    var double: Int { v * 2 }
    var linked: K? { link }
    static func == (a: K, b: K) -> Bool { a.v == b.v }
}
struct S {
    var k: K
    func get() -> K { k }
}
enum W { case has(K), none }
func pick(_ o: W) -> Int {
    switch o {
    case .has(let k) where k.v > 5:
        return 1
    case .has(let k):
        return k.v
    case .none:
        return 0
    }
}
func run() {
    let a = K(1)
    a.link = K(2)
    a.link!.link = K(3)
    print(a.link?.link?.v ?? 0, a.linked?.double ?? 0)
    print(pick(.has(a)), pick(.has(K(9))), pick(.none))
    let s = S(k: K(4))
    print(s.get().v, s.get() == K(4))
    _ = K(5)
    var cur: K? = a
    while let c = cur {
        if c.v == 2 { break }
        cur = c.link
    }
    print(cur?.v ?? 0)
    var i = 0
    repeat {
        let t = K(10 + i)
        i += t.v > 10 ? 2 : 1
    } while i < 3
    let tt = i > 1 ? K(20) : K(21)
    print(tt.v)
}
var g = K(100)
run()
g = K(101)
print(g.v)
