// Noncopyable enums with a `deinit`, which runs when the value goes away.

struct Token: ~Copyable {
    let id: Int
    init(id: Int) { self.id = id }
    deinit { print("token \(id) dropped") }
}

enum Door: ~Copyable {
    case open(Int)
    case shut
    case locked(Token)

    deinit {
        switch self {
        case .open(let n): print("closing door \(n)")
        case .shut: print("shut door gone")
        case .locked(let t): print("unlocking \(t.id)")
        }
    }

    borrowing func label() -> String {
        switch self {
        case .open(let n): return "open \(n)"
        case .shut: return "shut"
        case .locked(let t): return "locked \(t.id)"
        }
    }

    consuming func done() {
        print("done with \(label())")
    }
}

func make(_ n: Int) -> Door {
    if n == 0 { return .shut }
    if n < 0 { return .locked(Token(id: -n)) }
    return .open(n)
}

func describe(_ d: borrowing Door) -> String {
    d.label()
}

func basics() {
    let a = make(1)
    print(describe(a))
}

func consumingMethod() {
    let c = make(-3)
    c.done()
    print("after done")
}

func moving() {
    let a = make(0)
    let d = a
    print("moved", d.label())
}

func optional() {
    var e: Door? = make(4)
    print(e?.label() ?? "none")
    e = nil
    print("end")
}

enum Holder<T: ~Copyable>: ~Copyable {
    case full(T)
    case empty

    deinit {
        switch self {
        case .full: print("full holder gone")
        case .empty: print("empty holder gone")
        }
    }
}

func generic() {
    let h = Holder<Int>.full(3)
    switch h {
    case .full(let n): print("holds \(n)")
    case .empty: print("nothing")
    }
}

func genericEmpty() {
    let e = Holder<String>.empty
    switch e {
    case .full(let s): print("holds \(s)")
    case .empty: print("nothing")
    }
}

basics()
consumingMethod()
moving()
optional()
generic()
genericEmpty()
