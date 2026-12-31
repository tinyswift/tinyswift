// Optional chains that change something in place, as arguments of a call and
// in closures: only the change itself excludes other accesses.
final class Bus {
    var handlers: [String: [Int]] = [:]
}

func show(_ x: Void?, _ f: () -> Int) {
    print(x == nil, f())
}

func go(_ b: Bus?, _ key: String, _ x: Bus) {
    let k = 1
    show(b?.handlers[key]?.removeAll { $0 == k }) {
        x.handlers["z"] = [3]
        return x.handlers.count
    }
    print(x.handlers.count)
}

let b = Bus()
b.handlers["a"] = [1, 2]
go(b, "a", b)
go(nil, "a", b)
print(b.handlers["a"]!)

final class Subscription {
    private let action: () -> Void
    init(_ action: @escaping () -> Void) { self.action = action }
    func cancel() { action() }
}

final class Center {
    private var handlers: [String: [(id: Int, call: (String) -> Void)]] = [:]
    private var next = 0

    func on(_ name: String, _ handler: @escaping (String) -> Void) -> Subscription {
        next += 1
        let id = next
        handlers[name, default: []].append((id, handler))
        return Subscription { [weak self] in self?.handlers[name]?.removeAll { $0.id == id } }
    }

    func post(_ name: String, _ text: String) {
        handlers[name]?.forEach { $0.call(text) }
        print(handlers[name]?.count ?? 0)
    }
}

let center = Center()
let first = center.on("news") { print("first:", $0) }
let second = center.on("news") { print("second:", $0) }
center.post("news", "hello")
first.cancel()
center.post("news", "again")
second.cancel()
center.post("news", "nobody")

// Closures in tuples.
let named: (id: Int, call: (Int) -> Int) = (1, { $0 + 1 })
print(named.call(3), named.1(4), [named].map { $0.call($0.id) })
struct Holder {
    var both: (id: Int, run: (String) -> Void)?
}
let holder = Holder(both: (1, { print($0) }))
holder.both?.run("x")
holder.both!.run("y")

// Arguments are worked out only if there is something to change.
func noted(_ x: Int) -> Int {
    print("noted", x)
    return x
}
var none: [Int]?
var some: [Int]? = []
print(none?.append(noted(1)) == nil, some?.append(noted(2)) == nil, some!)
