// `if case`, `guard case` and `while case`: a pattern match in a condition.
enum Shape {
    case circle(radius: Int)
    case rect(w: Int, h: Int)
    case named(String)
    case empty
}

final class Tracker {
    let id: Int
    init(_ id: Int) { self.id = id }
    deinit { print("free", id) }
}

enum Slot {
    case full(Tracker)
    case free
}

func describe(_ s: Shape) -> String {
    if case .circle(let r) = s {
        return "circle \(r)"
    } else if case let .rect(w, h) = s, w == h {
        return "square \(w)"
    } else if case .rect(w: let w, h: _) = s {
        return "rect \(w) wide"
    } else if case .named(var n) = s {
        n += "!"
        return n
    }
    return "empty"
}

func area(_ s: Shape) -> Int {
    guard case .rect(let w, let h) = s else {
        return 0
    }
    return w * h
}

let shapes: [Shape] = [.circle(radius: 2), .rect(w: 3, h: 3), .rect(w: 4, h: 1), .named("hi"), .empty]
for s in shapes {
    print(describe(s), area(s))
}

// Expression and range patterns.
let n = 7
if case 1...9 = n {
    print("one digit")
}
if case 7 = n, n > 3 {
    print("seven")
}

// Bindings that hold references are released once, on every path.
func check(_ slot: Slot, _ limit: Int) {
    if case .full(let t) = slot, t.id < limit {
        print("small", t.id)
    } else {
        print("no")
    }
}
check(.full(Tracker(1)), 5)
check(.full(Tracker(9)), 5)
check(.free, 5)

var stack: [Shape] = [.empty, .circle(radius: 1), .circle(radius: 5)]
while case .circle(let r) = stack.removeLast() {
    print("popped", r)
}
print(stack.count)
