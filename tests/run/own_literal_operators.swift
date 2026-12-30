struct W: ExpressibleByIntegerLiteral, ExpressibleByStringLiteral, Equatable, Comparable {
    var n: Int
    init(integerLiteral value: Int) { n = value
    }
    init(stringLiteral value: String) { n = value.count
    }
    init(n: Int) { self.n = n
    }
    static func + (a: W, b: W) -> W { W(n: a.n + b.n)
    }
    static func < (a: W, b: W) -> Bool { a.n < b.n
    }
    static func += (a: inout W, b: W) { a = a + b
    }
    static prefix func - (a: W) -> W { W(n: -a.n)
    }
}
var w: W = 1
print((w + 2).n, (3 + w).n, 1 == w, w != "a", w < 5, "abc" > w)
w += 4
print(w.n)
let v: W = 1 + 2
print(v.n)
let m = -w
print(m.n)
let o: W? = 5
print(o == 5, o == nil)
func pick(_ c: Bool) -> W {
    c ? 1 : "four"
}
print(pick(true).n, pick(false).n)
switch w {
case 5: print("five")
default: print("other") }
