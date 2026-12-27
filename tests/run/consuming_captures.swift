// `consuming` parameters that change, that local functions use, and that a
// superclass's initializer takes.
struct Token: ~Copyable {
    var n: Int
    deinit { print("deinit", n) }
}

func reads(_ t: consuming Token) {
    func show() { print("show", t.n) }
    show()
    print("read")
}

func replaces(_ t: consuming Token) {
    t = Token(n: 3)
    func bump() { t.n += 1 }
    bump()
    bump()
    print("replaced", t.n)
}

// The caller keeps its array.
func grows(_ xs: consuming [Int]) -> Int {
    xs.append(5)
    return xs.count
}

func resets(_ s: consuming String) -> Int {
    s = String(repeating: "long enough for the heap ", count: 2)
    return s.count
}

class Base {
    var n: Int
    init(_ t: consuming Token, _ xs: consuming [Int]) {
        xs.append(4)
        n = t.n + xs.count
    }
    func eat(_ t: consuming Token) { print("eat", t.n) }
}

class Derived: Base {
    init() {
        super.init(Token(n: 5), [1])
        print("derived", n)
    }
    override func eat(_ t: consuming Token) {
        print("derived eats")
        super.eat(t)
    }
}

func main() {
    reads(Token(n: 1))
    replaces(Token(n: 2))
    let xs = [1, 2]
    print(grows(xs), xs)
    let s = String(repeating: "text ", count: 9)
    print(resets(s), s.count)
    let d = Derived()
    print(d.n)
    d.eat(Token(n: 8))
    let b = Base(Token(n: 6), xs)
    print(b.n, xs)
}
main()
