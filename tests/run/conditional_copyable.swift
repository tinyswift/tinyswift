// Conditional Copyable: a generic noncopyable type that is copyable when
// its type arguments are.

struct Token: ~Copyable {
    let id: Int
    init(id: Int) { self.id = id }
    deinit { print("drop \(id)") }
}

struct Box<T: ~Copyable>: ~Copyable {
    var value: T

    init(_ value: consuming T) {
        self.value = value
    }

    borrowing func peek() -> String {
        return "a box"
    }

    consuming func open() -> T {
        return value
    }
}

extension Box: Copyable where T: Copyable {}

enum Maybe<T: ~Copyable>: ~Copyable {
    case some(T)
    case none
}

extension Maybe: Copyable where T: Copyable {}

func copies() {
    let a = Box(3)
    let b = a
    var boxes = [a, b, Box(4)]
    boxes.append(b)
    print(boxes.count, a.value + b.value, boxes[2].value)
    let m = Maybe<String>.some("hi")
    let n = m
    if case .some(let s) = m, case .some(let t) = n {
        print(s + t)
    }
}

func moves() {
    let t = Box(Token(id: 1))
    print(t.peek())
    let u = t
    let token = u.open()
    print("opened \(token.id)")
}

copies()
moves()
print("done")
