protocol Shape {
    func area() -> Double
    var name: String { get }
    func scaled(by factor: Double) -> Double
}

struct Circle: Shape {
    let radius: Double
    func area() -> Double { 3.0 * radius * radius }
    var name: String { "circle" }
    func scaled(by factor: Double) -> Double { area() * factor * factor }
}

struct Square: Shape {
    let side: Double
    let name: String
    func area() -> Double { side * side }
    func scaled(by factor: Double) -> Double { area() * factor }
}

final class Blob: Shape {
    var size: Double
    init(size: Double) { self.size = size }
    func area() -> Double { size }
    var name: String { "blob of \(size)" }
    func scaled(by factor: Double) -> Double { size * factor }
}

enum Dot: Shape {
    case small, big
    func area() -> Double { self == .small ? 1.0 : 4.0 }
    var name: String { self == .small ? "small dot" : "big dot" }
    func scaled(by factor: Double) -> Double { area() }
}

func total(_ shapes: [any Shape]) -> Double {
    var sum = 0.0
    for s in shapes {
        sum += s.area()
    }
    return sum
}

func largest(_ shapes: [any Shape]) -> (any Shape)? {
    var best: (any Shape)? = nil
    for s in shapes {
        if let b = best, b.area() >= s.area() {
            continue
        }
        best = s
    }
    return best
}

func describe(_ s: Shape) -> String {
    "\(s.name): \(s.area())"
}

let blob = Blob(size: 7.0)
var shapes: [any Shape] = [Circle(radius: 1.0), Square(side: 2.0, name: "sq"), blob, Dot.big]
for s in shapes {
    print(describe(s), s.scaled(by: 2.0))
}
print(total(shapes))
blob.size = 20.0
print(total(shapes))
if let big = largest(shapes) {
    print("largest:", big.name)
}
var current: any Shape = Circle(radius: 2.0)
print(current.name, current.area())
current = Dot.small
print(current.name, current.area())
shapes.append(current)
print(shapes.count, total(shapes))
print(shapes[0])
print(shapes)
let maybe: (any Shape)? = shapes.first
print(maybe?.name ?? "none")

struct Scene {
    var items: [any Shape]
    var focus: any Shape
}
let scene = Scene(items: [Circle(radius: 0.5)], focus: Square(side: 3.0, name: "focus"))
print(scene.focus.name, scene.items.count, total(scene.items))

for s in shapes {
    if let c = s as? Circle {
        print("circle of radius", c.radius)
    } else if let b = s as? Blob {
        print("blob sized", b.size)
    } else if s is Square {
        print("a square")
    } else {
        print("something else:", s.name)
    }
}
let sq = shapes[1] as! Square
print(sq.side)
let up = Circle(radius: 9.0) as any Shape
print(up.area())
