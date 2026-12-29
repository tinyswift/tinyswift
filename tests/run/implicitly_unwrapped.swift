// Types `T!`: optionals that are unwrapped by force where needed.

struct Point {
    var x: Int
    var y: Int

    func sum() -> Int {
        return x + y
    }

    mutating func move(by n: Int) {
        x += n
    }

    subscript(i: Int) -> Int {
        return i == 0 ? x : y
    }
}

final class Node {
    var name: String!
    var point: Point!
    var next: Node!
    var handler: ((Int) -> Int)!
    var numbers: [Int]!

    var label: String! {
        return name
    }

    init() {}

    init!(name: String) {
        if name.isEmpty {
            return nil
        }
        self.name = name
    }

    func again() -> Node! {
        return next
    }
}

struct Even {
    let half: Int

    init!(_ n: Int) {
        if n % 2 != 0 {
            return nil
        }
        half = n / 2
    }

    init(twice n: Int) {
        self.init(n * 2)
    }
}

var global: Int!

func find(_ xs: [Int], _ x: Int) -> Int! {
    for (i, y) in xs.enumerated() where y == x {
        return i
    }
    return nil
}

func double(_ x: Int) -> Int {
    return x * 2
}

func describe(_ x: Int!) -> String {
    if x == nil {
        return "nothing"
    }
    return "\(x + 1)"
}

func pick(_ x: Int) -> String {
    return "plain"
}

func pick(_ x: String) -> String {
    return "text"
}

func increment(_ x: inout Int) {
    x += 1
}

func locals() {
    var a: Int!
    print(a == nil)
    a = 4
    let plain: Int = a
    let kept = a
    print(plain, kept == nil, kept ?? 0)
    print(double(a), a + 1, 2 * a, -a, a << 1)
    a += 5
    increment(&a)
    print(a! - 1, pick(a))
    let d: Double! = 1.5
    print(d * 2, d < 3)
    let flag: Bool! = true
    if flag {
        print("yes", !flag)
    }
    if let a {
        print("bound", a)
    }
    let pair: (Int, String)! = (1, "one")
    print(pair.0, pair.1)
    let f: ((Int) -> Int)! = { $0 * 10 }
    print(f(3))
    let deferred: String!
    deferred = "set"
    print(deferred.count)
    let c = { a * 2 }
    print(c())
}

func objects() {
    let n = Node()
    print(n.name == nil, n.next == nil)
    n.name = "first"
    n.point = Point(x: 1, y: 2)
    n.next = Node(name: "second")
    n.handler = { $0 + 1 }
    n.numbers = [3, 1, 2]
    print(n.name.count, n.name + "!", n.label.uppercased())
    print(n.point.x, n.point.sum(), n.point[1])
    n.point.x = 10
    n.point.move(by: 5)
    print(n.point.x)
    print(n.next.name.count, n.again().name + "?")
    print(n.handler(1))
    n.numbers.append(9)
    n.numbers[0] = 7
    print(n.numbers.count, n.numbers[0], n.numbers.sorted(), n.numbers.map { $0 + 1 })
    for x in n.numbers! {
        print(x, terminator: " ")
    }
    print()
    print(n.next?.name ?? "none", n.next.next?.name ?? "none")
    print(Node(name: "") == nil)
    let made: Node = Node(name: "made")
    print(made.name!)
}

locals()
objects()
print(find([1, 2, 3], 3) + 1, find([1], 2) == nil)
print(describe(nil), describe(4))
global = 3
print(global + 1, double(global))
let none = Even(3)
print(Even(4).half, none == nil, Even(twice: 5).half)
