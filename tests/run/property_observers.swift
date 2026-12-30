// `willSet` and `didSet`.

struct Celsius {
    var value: Double {
        willSet { print("will be", newValue) }
        didSet { print("was", oldValue, "is", value) }
    }
}

struct Limited {
    var level = 0 {
        didSet {
            if level > 10 {
                level = 10
            }
        }
    }
    var changes: [Int] = [] {
        willSet(next) { print("\(changes.count) to \(next.count)") }
    }

    init() {
        level = 100
        changes = [1]
    }

    init(level: Int) {
        self.level = level
        bump()
    }

    mutating func bump() {
        level += 1
    }
}

class Account {
    let name: String
    var balance: Int = 0 {
        willSet {
            print(name, "goes to", newValue)
        }
        didSet(before) {
            total += balance - before
        }
    }
    private(set) var total = 0 { didSet { print("total", total) } }
    var friend: Account? {
        didSet { print("friend", friend?.name ?? "none") }
    }
    weak var owner: Account? { didSet { print("owner", owner?.name ?? "none", oldValue == nil) } }

    init(name: String) {
        self.name = name
        balance = 5
    }

    func close() {
        balance = 0
        total = 0
    }
}

final class Savings: Account {
    override init(name: String) {
        super.init(name: name)
        balance = 7
    }
}

func double(_ x: inout Int) {
    x *= 2
}

var c = Celsius(value: 1.5)
c.value = 20
c.value += 0.5
print(c)
var l = Limited()
print(l.level, l.changes)
l.level = 11
print(l.level)
l.level -= 3
print(l.level)
l.changes.append(4)
l.changes[0] = 9
l.changes.removeAll()
print(l.changes, Limited(level: 10).level)
let a = Account(name: "a")
print(a.balance, a.total)
a.balance = 8
a.balance += 2
double(&a.balance)
print(a.balance, a.total)
a.friend = Account(name: "b")
a.friend?.balance = 1
a.friend = nil
a.owner = a
a.owner = nil
a.close()
let s = Savings(name: "s")
s.balance -= 1
print(s.balance, s.total)

struct Point {
    var x = 0, y = 0
}

final class View {
    var origin = Point() {
        didSet { print("moved to", origin.x, origin.y, "from", oldValue.x) }
    }
    var action: (Int) -> Int = { $0 } {
        didSet { print("does", action(1)) }
    }
}

let view = View()
view.origin.x = 1
view.origin.y += 2
view.action = { $0 + 1 }
print(view.action(5))
let same: View? = view
same?.origin.x = 7

struct Box<T: Equatable> {
    var value: T {
        didSet {
            if value != oldValue {
                print("changed")
            }
        }
    }
    var list: [T] = [] {
        didSet { count += 1 }
    }
    var count = 0

    init(_ value: T) {
        self.value = value
    }
}

protocol Named {
    var name: String { get set }
}

final class Person: Named {
    var name = "a" {
        didSet { print("name", name, oldValue) }
    }

    init() {
        name = "init"
        let exclaim = { self.name += "!" }
        exclaim()
    }

    deinit {
        name = "gone"
        print("deinit", name)
    }
}

func rename<N: Named>(_ n: inout N) {
    n.name = "new"
}

func people() {
    var p = Person()
    rename(&p)
}

var box = Box(1)
box.value = 1
box.value = 2
box.list.append(3)
box.list += [4]
print(box)
people()

// The old value in a string.
struct Meter {
    var x = 1 { didSet { print("\(oldValue) -> \(x)") } }
}
var meter = Meter()
meter.x = 5
