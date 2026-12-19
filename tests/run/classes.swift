// Classes: reference semantics, ARC, deinit, weak and unowned references.

class Counter {
    var count = 0
    let name: String

    init(name: String) {
        self.name = name
    }

    func increment(by n: Int) {
        count += n
    }

    deinit {
        print("deinit \(name) at \(count)")
    }
}

var c: Counter? = Counter(name: "a")
let alias = c!
alias.increment(by: 2)
c!.increment(by: 3)
print(c!.count, alias.count, c! === alias)
c = nil
print("still alive:", alias.name)

final class Node {
    var value: Int
    var next: Node?
    weak var prev: Node?

    init(_ value: Int) {
        self.value = value
    }

    deinit {
        print("free node", value)
    }
}

func buildList() -> Node {
    let a = Node(1)
    let b = Node(2)
    let cc = Node(3)
    a.next = b
    b.prev = a
    b.next = cc
    cc.prev = b
    return a
}

var head: Node? = buildList()
var sum = 0
var cur = head
while let n = cur {
    sum += n.value
    cur = n.next
}
print("sum", sum, head?.next?.prev?.value ?? -1)
cur = nil
head = nil
print("list freed")

class Owner {
    let name: String
    var pets: [Pet] = []
    init(name: String) { self.name = name }
    deinit { print("owner \(name) gone") }
}
class Pet {
    unowned let owner: Owner
    let name: String
    init(name: String, owner: Owner) {
        self.name = name
        self.owner = owner
    }
    deinit { print("pet \(name) gone") }
}
do {
    let o = Owner(name: "Sam")
    o.pets.append(Pet(name: "Rex", owner: o))
    o.pets.append(Pet(name: "Tom", owner: o))
    for p in o.pets {
        print(p.name, "belongs to", p.owner.name)
    }
}
print("done")
class Box {
    var items: [Int] = []
    var label = "box"
}
let b = Box()
b.items.append(1)
b.items += [2, 3]
b.label += "!"
print(b.items, b.label, b)
let b2 = b
b2.items[0] = 100
print(b.items[0], b === b2, b !== Box())

class Target {
    let id: Int
    init(id: Int) { self.id = id }
    deinit { print("target \(id) deinit") }
}
class Watcher {
    weak var target: Target?
    var seen: [Int] = []
    func look() {
        if let t = target {
            seen.append(t.id)
        } else {
            seen.append(-1)
        }
    }
}
struct Point {
    var x = 0
    var y = 0
    mutating func move() { x += 1 }
}
class Sprite {
    var pos = Point()
    var tags: [String: Int] = [:]
    func me() -> Sprite { return self }
}
func run() {
    let w = Watcher()
    var t: Target? = Target(id: 7)
    w.target = t
    w.look()
    print(w.target?.id ?? 0, w.target == nil)
    t = nil
    w.look()
    print(w.seen, w.target == nil)
    let s = Sprite()
    s.pos.move()
    s.me().pos.move()
    s.tags["hp", default: 10] -= 3
    print(s.pos.x, s.tags["hp"] ?? 0)
    var sprites = [s, Sprite()]
    sprites[1].pos.y = 5
    sprites.append(sprites[0])
    print(sprites[0] === sprites[2], sprites[1].pos.y)
    let byName: [String: Target] = ["a": Target(id: 1)]
    print(byName["a"]?.id ?? 0)
}

run()
