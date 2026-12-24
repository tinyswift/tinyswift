// Partial consumption: moving stored properties out of a noncopyable struct.

struct Token: ~Copyable {
    let id: Int
    init(id: Int) { self.id = id }
    deinit { print("drop \(id)") }
}

struct Pair: ~Copyable {
    var left: Token
    var right: Token
    let name: String

    consuming func takeLeft() -> Token {
        return left
    }
}

func finish(_ t: consuming Token) {
    print("finish \(t.id)")
}

func show(_ p: borrowing Pair) {
    print("pair \(p.name) \(p.left.id) \(p.right.id)")
}

func one() {
    let p = Pair(left: Token(id: 1), right: Token(id: 2), name: "a")
    let t = p.takeLeft()
    print("took \(t.id)")
}

func two() {
    let p = Pair(left: Token(id: 3), right: Token(id: 4), name: "b")
    print("splitting \(p.name)")
    let l = p.left
    let r = p.right
    finish(r)
    finish(l)
}

func three() {
    var p = Pair(left: Token(id: 5), right: Token(id: 6), name: "c")
    let l = p.left
    finish(l)
    p = Pair(left: Token(id: 7), right: Token(id: 8), name: "c2")
    show(p)
}

func four(_ p: consuming Pair) {
    finish(p.right)
    print("left still \(p.left.id)")
}

one()
two()
three()
four(Pair(left: Token(id: 8), right: Token(id: 9), name: "d"))
print("done")
