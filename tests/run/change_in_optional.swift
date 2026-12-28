// Changing the value in an optional in place: `x!.f()`, `x?.f()`, `&x!`.
struct Stack {
    var items: [Int] = []

    mutating func push(_ x: Int) {
        items.append(x)
    }

    mutating func pop() -> Int? {
        return items.isEmpty ? nil : items.removeLast()
    }
}

final class Box {
    var stack: Stack? = Stack()
    var names: [String]? = nil
    var next: Box? = nil
}

func bump(_ xs: inout [Int], by n: Int) {
    for i in xs.indices {
        xs[i] += n
    }
}

func arrays() {
    var xs: [Int]? = [1]
    xs!.append(2)
    xs?.append(3)
    let copy = xs
    xs!.append(contentsOf: [4, 5])
    xs![0] = 10
    xs?[1] = 20
    bump(&xs!, by: 1)
    print(xs!, copy!, xs!.removeLast(), xs?.popLast(), xs!)
    xs = nil
    xs?.append(6)
    xs?[0] = 7
    print(xs)
}

func nested() {
    var s: Stack? = nil
    s?.push(1)
    print(s == nil, s?.pop() == nil)
    s = Stack()
    s?.push(1)
    s!.push(2)
    s!.items.append(3)
    s?.items.append(4)
    s!.items[0] += 10
    print(s!.items, s!.pop()!, s?.pop())
    var t: (Stack?, Int) = (Stack(), 1)
    t.0!.push(t.1)
    t.0?.push(7)
    print(t.0!.items)
    var all: [Stack?] = [nil, Stack()]
    for i in all.indices {
        all[i]?.push(i)
    }
    all[1]!.push(5)
    print(all[0] == nil, all[1]!.items)
}

func objects() {
    let b = Box()
    b.stack!.push(1)
    b.stack?.push(2)
    b.names?.append("lost")
    print(b.stack!.items, b.names == nil)
    b.names = ["a"]
    b.names!.append("b" + "c")
    b.next?.stack?.push(1)
    b.next = Box()
    b.next?.stack?.push(8)
    b.next!.stack!.push(9)
    b.next?.names?.append("lost" + "!")
    print(b.names!, b.next!.stack!.items)
}

func dictionaries() {
    var groups: [String: [Int]] = ["a": [1]]
    groups["a"]!.append(2)
    groups["a"]?.append(3)
    groups["b"]?.append(4)
    let before = groups
    groups["a"]![0] = 9
    bump(&groups["a"]!, by: 100)
    print(groups["a"]!, before["a"]!, groups.count)
    var stacks: [Int: Stack] = [:]
    for i in 0..<6 {
        if stacks[i % 2] == nil {
            stacks[i % 2] = Stack()
        }
        stacks[i % 2]!.push(i)
    }
    stacks[2]?.push(1)
    print(stacks[0]!.items, stacks[1]!.items, stacks[1]?.pop(), stacks[7]?.pop() == nil, stacks.count)
    let b = Box()
    var boxes = ["x" + "y": b]
    boxes["xy"]?.stack?.push(3)
    boxes["z"]?.stack?.push(4)
    boxes["xy"]!.next = b
    b.next = nil
    print(b.stack!.items, boxes.count)
}

func order() {
    var xs: [Int]? = nil

    func value(_ x: Int) -> Int {
        print("value", x)
        return x
    }

    xs?.append(value(1))
    xs = []
    xs?.append(value(2))
    print(xs!)
}

arrays()
nested()
objects()
dictionaries()
order()
