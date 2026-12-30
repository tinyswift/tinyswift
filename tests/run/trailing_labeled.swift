struct Box {
    var items: [Int]
    func keep(where pred: (Int) -> Bool) -> [Int] {
        var out: [Int] = []
        for i in items where pred(i) { out.append(i) }
        return out
    }
    func apply(_ x: Int, using f: (Int) -> Int) -> Int { return f(x) }
}
struct Button {
    var title: String
    var action: () -> Void
}
let b = Box(items: [1, 2, 3, 4])
print(b.keep { $0 % 2 == 0 })
print(b.apply(3) { $0 * 10 })
let btn = Button(title: "ok") { print("tapped") }
btn.action()
struct Timer {
    var ticks: Int
    init(ticks: Int, onTick handler: (Int) -> Void) {
        self.ticks = ticks
        for i in 0..<ticks { handler(i) }
    }
    static func make(count: Int, label: String = "t", body: (String) -> Void) -> Timer {
        body(label)
        return Timer(ticks: count) { _ in }
    }
}
func repeatTimes(_ n: Int, perform action: (Int) -> Void) {
    for i in 0..<n { action(i) }
}
func pick<T>(_ xs: [T], where pred: (T) -> Bool) -> [T] {
    var out: [T] = []
    for x in xs where pred(x) { out.append(x) }
    return out
}
repeatTimes(2) { print("rep", $0) }
let t = Timer(ticks: 2) { print("tick", $0) }
print(t.ticks)
let m = Timer.make(count: 1) { print("label", $0) }
print(m.ticks)
print(pick(["a", "bb", "ccc"]) { $0.count > 1 })

// Those between may be left out, and each may start on a line of its own.
func three(_ x: Int = 1, a: () -> Void, b: () -> Void = {}, c: (Int) -> Int = { $0 }) {
    a()
    b()
    print(c(x))
}
three { print("a") } b: { print("b") }
three(5) { print("a") } c: { $0 * 2 }
three {
    print("q")
}
b: { print("z") }
c: { $0 + 1 }
