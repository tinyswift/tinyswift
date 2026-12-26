// Consuming a variable that a closure borrowed destroys it at once.
struct Token: ~Copyable {
    var n: Int
    consuming func close() { print("close", n) }
    deinit { print("deinit", n) }
}
func apply(_ f: () -> Void) { f() }
func eat(_ t: consuming Token) { print("eat", t.n) }
func tokens() {
    var t = Token(n: 1)
    apply { t.n += 1 }
    t.close()
    print("after")
    t = Token(n: 5)
    apply { t.n += 1 }
    eat(t)
    print("end")
}
tokens()
