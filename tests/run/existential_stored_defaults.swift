// Stored properties whose default value is an `any P`: conformances are
// known before the values are checked, wherever the types are declared.
protocol Shape {
    var name: String { get }
    func area() -> Int
}

struct Scene {
    var main: any Shape = Square(side: 3)
    var others: [any Shape] = [Square(side: 1), Dot()]
    static let empty: any Shape = Dot()
}

class Holder {
    var shape: any Shape = Dot()
}

class Named: Holder {
    var label = "named"
    var second: any Shape = Holder2()
}

struct Square: Shape {
    var side: Int
    var name: String { "square" }
    func area() -> Int { side * side }
}

struct Dot: Shape {
    var name = "dot"
    func area() -> Int { 0 }
}

class Holder2: Shape {
    var size = 7
    let name = "holder"
    func area() -> Int { size }
}

let s = Scene()
print(s.main.name, s.main.area())
for o in s.others {
    print(o.name, o.area())
}
print(Scene.empty.name)
let n = Named()
print(n.shape.name, n.second.name, n.second.area(), n.label)
