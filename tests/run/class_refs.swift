// Classes without strings: reference semantics and ARC in every place a
// reference can live (variables, struct fields, tuples, optionals, enum
// payloads, other objects), checked by deinit order and, in the test
// suite, by counting the objects still alive at exit on every backend.

final class Tracked {
    let id: Int
    var hits = 0
    init(_ id: Int) {
        self.id = id
    }
    deinit {
        print("deinit", id)
    }
    func hit() -> Int {
        hits += 1
        return hits
    }
}

struct Pair {
    var left: Tracked
    var right: Tracked?
    mutating func swapSides() {
        if let r = right {
            right = left
            left = r
        }
    }
}

enum Slot {
    case empty
    case one(Tracked)
    case two(Tracked, Tracked)
}

final class Box {
    var item: Tracked?
    var pair: Pair
    init(pair: Pair) {
        self.pair = pair
    }
}

func make(_ id: Int) -> Tracked {
    Tracked(id)
}

func describe(_ s: Slot) -> Int {
    switch s {
    case .empty:
        return 0
    case .one(let t) where t.id > 100:
        return -t.id
    case .one(let t):
        return t.id
    case .two(let a, let b):
        return a.id + b.id
    }
}

func replace(_ t: inout Tracked, with id: Int) {
    t = Tracked(id)
}

func scopes() {
    print("-- scopes")
    let a = make(1)
    do {
        let b = make(2)
        _ = b.hit()
        print("inner done")
    }
    print("outer", a.id)
}

func loops() {
    print("-- loops")
    for i in 0..<4 {
        let t = make(10 + i)
        if i == 1 {
            continue
        }
        if i == 3 {
            break
        }
        print("kept", t.id)
    }
    var n = 0
    while true {
        let t = make(20 + n)
        n += 1
        defer { print("defer", t.id) }
        if n == 2 {
            break
        }
    }
}

func early(_ flag: Bool) -> Int {
    let t = make(30)
    guard flag else {
        return -1
    }
    let u = make(31)
    return t.id + u.id
}

func aggregates() {
    print("-- aggregates")
    var p = Pair(left: make(40), right: make(41))
    p.swapSides()
    print(p.left.id, p.right?.id ?? -1)
    p.right = nil
    print("right cleared")
    let tuple = (make(42), 7)
    print(tuple.0.id + tuple.1)
    var slot = Slot.two(make(44), make(45))
    print(describe(slot))
    slot = .one(make(146))
    print(describe(slot))
    slot = .empty
    print(describe(slot))
}

func objects() {
    print("-- objects")
    let box = Box(pair: Pair(left: make(50), right: nil))
    box.item = make(51)
    box.pair.right = make(52)
    box.pair.swapSides()
    print(box.pair.left.id, box.item?.id ?? 0)
    box.item = box.pair.left
    print(box.item === box.pair.left, box.item!.hit(), box.pair.left.hit())
    var t = make(53)
    replace(&t, with: 54)
    print("replaced", t.id)
    replace(&box.pair.left, with: 55)
    print("boxed", box.pair.left.id)
    box.item = nil
    box.pair.right = nil
    print("one left")
}

func optionals() {
    print("-- optionals")
    var maybe: Tracked? = make(60)
    if let m = maybe, m.id == 60 {
        print("bound", m.id)
    }
    if let m = maybe, m.id == 0 {
        print("never", m.id)
    }
    let other: Tracked? = nil
    let either = other ?? make(61)
    print("either", either.id)
    print("chain", maybe?.hit() ?? 0)
    maybe = nil
    print("nil now", maybe == nil)
    let x = make(62)
    let same = x === (true ? x : make(63))
    print("same", same)
}

scopes()
loops()
print(early(false), early(true))
aggregates()
objects()
optionals()
let global = make(99)
print("end", global.id)
