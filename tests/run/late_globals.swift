// Global variables that get their value later.
struct P { var x = 1; var s: String }
enum E { case a(String), b([Int]) }
class C { let n: Int; init(_ n: Int) { self.n = n }; deinit { print("free", n) } }
var o: Int?
var a: Int
a = 3
print(a, o == nil)
var s: String, xs: [Int], d: [String: Int]
let l: String
s = "x" + "y"
xs = [1, 2]
d = ["a": 1]
if a > 2 { l = "big" + s } else { l = "small" }
var p: P
p = P(s: l)
var e: E
e = .a(s)
e = .b(xs)
let f: (Int) -> Int
f = { $0 + a }
var c: C
c = C(1)
c = C(2)
func show() {
    print(s, xs, d, l, p, e, f(1), c.n)
    s += "!"
    xs.append(3)
    p.x += 1
    c = C(3)
}
show()
show()
let t: (Int, String)
t = (1, s)
print(t.1)
var o2: C?
print(o2 == nil)
o2 = C(9)
o2 = nil
