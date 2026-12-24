// `[weak x]` and `[unowned x]` capture lists, `guard let self`, and
// assignments and calls through optional chains.
final class Counter {
    var count = 0
    var onTick: (() -> Void)?

    func start() {
        onTick = { [weak self] in
            guard let self = self else { return }
            self.count += 1
        }
    }

    func startShort() {
        onTick = { [weak self] in
            self?.count += 10
        }
    }

    func tick() {
        onTick?()
    }

    deinit {
        print("Counter deinit")
    }
}

final class Node {
    let name: String
    var next: Node?
    init(_ name: String) { self.name = name }
    deinit { print("deinit \(name)") }
}

func counters() {
    let c = Counter()
    c.start()
    c.tick()
    c.tick()
    print(c.count)
    c.startShort()
    c.tick()
    print(c.count)
    // The closure holds `c` weakly, so there is no cycle.
}
counters()

func weakLocal() -> () -> String {
    let n = Node("a")
    let f = { [weak n] () -> String in
        if let n { return n.name }
        return "gone"
    }
    print(f())
    return f
}
let g = weakLocal()
print(g())

func renamed() {
    let n = Node("b")
    let f = { [weak node = n, unowned m = n] in
        print(node?.name ?? "none", m.name)
    }
    f()
}
renamed()

// Optional chains: assigning through `?` and calling an optional closure.
struct Point {
    var x = 0
    var y = 0
}
var p: Point? = Point()
p?.x = 4
p?.y += 2
print(p!.x, p!.y)
var none: Point? = nil
none?.x = 1
print(none == nil)

let head: Node? = Node("c")
head?.next = Node("d")
print(head?.next?.name ?? "-")
head?.next = nil

var callback: ((Int) -> Int)? = nil
print(callback?(1) ?? -1)
callback = { $0 * 2 }
print(callback?(21) ?? -1)
