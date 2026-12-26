// Copies of a variable that outlive its being changed through `inout`.
final class Counter {
    var n: Int
    init(_ n: Int) { self.n = n }
    deinit { print("drop \(n)") }
}

func replace(_ c: inout Counter, _ n: Int) {
    c = Counter(n)
    print("replaced")
}

func reset(_ items: inout [String]) {
    items = []
    items.append("z")
}

func clear(_ s: inout String) {
    s = ""
    s += "\(s.count) left"
}

func classes(_ a: inout Counter) {
    let b = a
    replace(&a, 3)
    print(b.n, a.n)
}

func arrays(_ n: Int) {
    var list = ["x\(n)", "y\(n)"]
    let saved = list
    reset(&list)
    print(saved, list)
    let again = list
    list[0] += "!"
    list.append("w")
    print(again, list)
}

func strings(_ s: inout String) {
    let t = s
    clear(&s)
    print(t, s)
}

struct Box {
    var c: Counter
    var items: [Int]

    mutating func change() {
        let (old, before) = (c, items)
        replace(&c, 7)
        items[0] = 9
        items.append(4)
        print(old.n, c.n, before, items)
    }

    mutating func twice() {
        let before = self
        change()
        print(before.c.n, before.items, c.n, items)
    }
}

func run() {
    var a = Counter(1)
    classes(&a)
    arrays(5)
    var s = "text \(a.n)"
    strings(&s)
    var box = Box(c: Counter(5), items: [1, 2])
    box.change()
    box.twice()
}
run()
