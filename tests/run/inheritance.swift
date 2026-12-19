var shapesFreed = 0

class Shape {
    let name: String
    var moves = 0

    init(name: String) {
        self.name = name
    }

    func area() -> Double {
        return 0
    }

    var sides: Int { 0 }

    func describe() -> String {
        return "\(name) with \(sides) sides and area \(area())"
    }

    func move() {
        moves += 1
    }

    deinit {
        shapesFreed += 1
    }
}

class Rect: Shape {
    var width: Double
    var height: Double

    init(width: Double, height: Double) {
        self.width = width
        self.height = height
        super.init(name: "rect")
    }

    override func area() -> Double {
        return width * height
    }

    override var sides: Int { 4 }
}

final class Square: Rect {
    init(side: Double) {
        super.init(width: side, height: side)
    }

    override func describe() -> String {
        return "square: " + super.describe()
    }
}

class Circle: Shape {
    var radius = 1.0

    override func area() -> Double {
        return 3.0 * radius * radius
    }
}

func total(_ shapes: [Shape]) -> Double {
    var sum = 0.0
    for s in shapes {
        sum += s.area()
    }
    return sum
}

func run() {
    let shapes: [Shape] = [Rect(width: 2, height: 3), Square(side: 2), Circle(name: "circle"), Shape(name: "blob")]
    for s in shapes {
        print(s.describe())
        s.move()
    }
    print(total(shapes))
    print(shapes[1].moves)

    var count = 0
    for s in shapes {
        if s is Rect {
            count += 1
        }
        if let r = s as? Rect {
            print("rect \(r.width) \(r.name)")
        }
        if let c = s as? Circle {
            c.radius = 2
        }
    }
    print(count)
    print(shapes[2].area())

    let sq: Shape = Square(side: 5)
    let r = sq as! Rect
    print(r.height, r === sq, r !== sq)
    print(sq)
    let up = r as Shape
    print(up.sides)
    var maybe: Shape? = nil
    print(maybe is Rect, maybe === nil)
    maybe = r
    print(maybe is Square, maybe === sq)
    let back = maybe as? Square
    print(back?.width ?? 0)
}

// Deinitializers run from the subclass up to the root class.
class Base {
    let id: Int
    init(id: Int) {
        self.id = id
    }
    deinit {
        print("deinit Base \(id)")
    }
}

class Derived: Base {
    var tag = "d"
    deinit {
        print("deinit Derived \(tag)")
    }
}

func lifetime() {
    let d = Derived(id: 7)
    print(d.id, d.tag)
}

// A subclass can call an inherited initializer and override a getter.
class Animal {
    var legs: Int { 4 }
    func speak() -> String {
        return "..."
    }
    func intro() -> String {
        return "I have \(legs) legs and say \(speak())"
    }
}

class Bird: Animal {
    override var legs: Int { 2 }
    override func speak() -> String {
        return "tweet"
    }
}

class Parrot: Bird {
    var word = "hello"
    override func speak() -> String {
        return super.speak() + " " + word
    }
}

run()
print(shapesFreed)
lifetime()
let animals: [Animal] = [Animal(), Bird(), Parrot()]
for a in animals {
    print(a.intro())
}
let p: Animal? = animals[2]
if let parrot = p as? Parrot {
    parrot.word = "bye"
}
print(animals[2].intro())
print(animals.count)

class Node {
    weak var parent: Node?
    var children: [Node] = []
    var value = 0
    var doubled: Int {
        get { value * 2 }
        set { value = newValue / 2 }
    }
    func add(_ n: Node) {
        children.append(n)
        n.parent = self
    }
}
class Leaf: Node {
    var label = "leaf"
    override var doubled: Int {
        get { value * 20 }
        set { value = newValue / 20 }
    }
}
func treeTest() {
    let root = Node()
    let leaf = Leaf()
    root.add(leaf)
    print(leaf.parent === root, root.children.count)
    let n: Node = leaf
    n.doubled = 200
    print(leaf.value, n.doubled, root.doubled)
    root.doubled = 8
    print(root.value)
    leaf.value += 1
    print(n.value)
}
treeTest()
