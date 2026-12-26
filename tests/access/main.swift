import Lib

struct Mine: Named {
    var name = "mine"
    func greet(_ who: String) -> String {
        return "hi " + who
    }
}

extension Counter {
    var tripled: Int {
        return count * 3
    }
    func own() -> String {
        return label + " \(tripled) \(isEmpty)"
    }
}

class Square: Shape {
    var edge = 2
    override func draw() -> String {
        return "square, " + super.draw() + ", " + fixed()
    }
}

final class Triangle: Shape {
    init() {
        super.init(sides: 3)
    }
}

func generic<T: Named>(_ x: T) -> String {
    return x.name + " " + x.hello()
}

var c = Counter(label: "c")
c.add()
c.add(4)
c.label += "!"
print(c.count, c.steps, c.label, c[1], c.double, c.own())
print(c.describe(1), Counter.zero.label, c.fromPublicExtension())
// The overloads that cannot be seen do not count.
print(c.describe(2), Counter(quiet: true).label)
print(origin().x, origin().y)
let p = Pair("a", "b")
print(p.first, p.swapped().first)
let m: Counter.Mode = .up
switch m {
case .up: print("up")
case .down: print("down")
}
print(someone().greet("me"), "/", someone().name, "/", someone().hello())
print(anyone().greet("me"), "/", anyone().name)
print(generic(someone()), "/", generic(Mine()))
print(introduce(Mine()))
print(Square(sides: 4).draw(), Triangle().draw(), Square(sides: 4).edge)
print(makePlain().n)
addToTotal(3)
print(total)
print(Money(cents: 5) == Money(cents: 5), Money(cents: 7))

// Members called like ones of the library that this module cannot see.
extension Counter {
    mutating func reset() {
        add(1000)
    }
    var half: String {
        return "half of \(count)"
    }
    static let internalZero = "mine"
}
var again = Counter(label: "again")
again.reset()
print(again.count, again.half, again.clear(), again.half, Counter.internalZero)

class Room: Shape {
    var area = "large"
    func internalOnly() -> String {
        return "room"
    }
}
let room = Room(sides: 4)
print(room.internalOnly(), room.area, room.both())

struct Spy: Named {
    let name = "spy"
    func greet(_ who: String) -> String {
        return "hush, " + who
    }
    func secret() -> String {
        return "my secret"
    }
}
print(Spy().secret(), introduce(Spy()))
