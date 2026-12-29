// `convenience` initializers, which give an object its value through another
// initializer of its class.

class Note {
    let text: String
    init(_ text: String) { self.text = text }
    deinit { print("free note", text) }
}

class Shape {
    var name: String
    let sides: Int
    var tags = ["shape"]
    let note: Note

    init(name: String, sides: Int) {
        self.name = name
        self.sides = sides
        note = Note(name)
    }
    convenience init(sides: Int) {
        self.init(name: "polygon\(sides)", sides: sides)
        tags.append("made from sides")
    }
    convenience init() {
        self.init(sides: 3)
        name += "!"
    }
    convenience init(either: Bool) {
        if either {
            self.init(name: "yes", sides: 1)
        } else {
            self.init()
        }
    }
    func describe() -> String { "\(name) \(sides) \(tags)" }
    deinit { print("free", name) }
}

func show(_ s: Shape) { print(s.describe()) }

func shapes() {
    show(Shape(name: "a", sides: 4))
    show(Shape(sides: 5))
    show(Shape())
    show(Shape(either: true))
    show(Shape(either: false))
}
shapes()

// A subclass with all the designated initializers has the convenience ones,
// too; they call its own.
class Square: Shape {
    var side = 1
    override init(name: String, sides: Int) {
        super.init(name: "square " + name, sides: 4)
        side = sides
    }
    convenience init(side: Int) {
        self.init(sides: side)
        tags += ["square"]
    }
    override func describe() -> String { "\(super.describe()) side \(side)" }
}

// One without any inherits them all.
class Plain: Shape {
    var extra = [1, 2]
    override func describe() -> String { "\(super.describe()) \(extra)" }
}

// One with another has only that, and those it adds.
class Named: Shape {
    init(_ name: String) { super.init(name: name, sides: 0) }
    convenience init() { self.init("nameless") }
}

func subclasses() {
    show(Square(side: 7))
    show(Square())
    show(Plain(sides: 6))
    show(Plain(name: "p", sides: 2))
    show(Named())
    let all: [Shape] = [Square(sides: 2), Plain(), Named("n")]
    for s in all { show(s) }
}
subclasses()

// Failing before and after the other initializer.
enum Failure: Error {
    case bad(Int)
}

class Port {
    let number: Int
    let note: Note
    init(_ number: Int) throws {
        note = Note("port \(number)")
        if number > 100 { throw Failure.bad(number) }
        self.number = number
    }
    convenience init(text: String) throws {
        guard let n = Int(text) else { throw Failure.bad(-1) }
        try self.init(n)
        if n == 0 { throw Failure.bad(0) }
    }
    convenience init?(maybe text: String) {
        guard let n = Int(text) else { return nil }
        do {
            try self.init(n)
        } catch {
            return nil
        }
    }
    deinit { print("free port", number) }
}

func ports() {
    for text in ["80", "x", "0", "200"] {
        do {
            let p = try Port(text: text)
            print("port", p.number)
        } catch Failure.bad(let n) {
            print("bad", n)
        } catch {
            print("other")
        }
    }
}
ports()

class Even {
    let half: Int
    init?(_ n: Int) {
        if n % 2 != 0 { return nil }
        half = n / 2
    }
    convenience init?(text: String) {
        guard let n = Int(text) else { return nil }
        self.init(n)
        if n == 8 { return nil }
    }
    convenience init(double n: Int) { self.init(n * 2)! }
    deinit { print("free even", half) }
}
class SubEven: Even {
    var more = "more"
}

func show(_ e: Even?) {
    if let e { print("half", e.half) } else { print("none") }
}

func evens() {
    show(Even(text: "4"))
    show(Even(text: "5"))
    show(Even(text: "x"))
    show(Even(text: "8"))
    show(Even(double: 21))
    show(SubEven(text: "6"))
    show(SubEven(text: "7"))
}
evens()

// In an extension, and in a generic class.
extension Note {
    convenience init(number: Int) { self.init("number \(number)") }
}

final class Box<T> {
    var items: [T]
    init(_ items: [T]) { self.items = items }
    convenience init(one item: T) { self.init([item]) }
    convenience init() { self.init([]) }
}
func rest() {
    print(Box(one: "x").items, Box<Int>().items.count)
}

func numbered() {
    let note = Note(number: 3)
    print(note.text)
}
numbered()
rest()

// A convenience initializer for a requirement, and one that overrides a
// designated initializer.
protocol Made {
    init(seed: Int)
}

class Plant: Made {
    var height: Int
    init(height: Int) { self.height = height }
    required convenience init(seed: Int) { self.init(height: seed * 10) }
}

class Tree: Plant {
    var rings = 0
    init(height: Int, rings: Int) {
        self.rings = rings
        super.init(height: height)
    }
    override convenience init(height: Int) { self.init(height: height, rings: height / 5) }
}
print(Plant(seed: 2).height, Tree(seed: 3).height, Tree(seed: 3).rings)
