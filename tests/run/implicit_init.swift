// `S()` is the initializer that a struct has by itself before one whose
// arguments can all be left out.

struct Plain {
    var items: [Int] = []
    var note: String?
}

extension Plain {
    init(all items: Int...) {
        self.init()
        self.items = items
        note = "all"
    }

    init(first: Int = 7, second: Int = 8) {
        self.init()
        items = [first, second]
        note = "two"
    }
}

print(Plain().items, Plain().note ?? "none")
print(Plain(all: 1, 2).items, Plain(all: 1, 2).note ?? "none")
print(Plain(first: 1).items, Plain(second: 2).note ?? "none")

protocol Stack<Element>: ExpressibleByArrayLiteral {
    associatedtype Element
    var items: [Element] { get set }
    init()
}

extension Stack {
    init(arrayLiteral elements: Element...) {
        self.init()
        items = elements
    }

    mutating func pop() -> Element? {
        return items.popLast()
    }
}

struct IntStack: Stack {
    var items: [Int] = []
}

struct Generic<T>: Stack {
    var items: [T] = []
}

func drain(_ s: inout some Stack<String>) -> String {
    var out = ""
    while let x = s.pop() {
        out += x
    }
    return out
}

var ints: IntStack = [1, 2, 3]
print(ints.pop()!, ints.items, IntStack().items)
var words: Generic<String> = ["a", "b"]
print(drain(&words), words.items.isEmpty)
