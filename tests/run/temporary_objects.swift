// What the properties of an object that nothing else holds hold.
protocol Shape {
    func area() -> Int
}

struct Row: Shape {
    var cells: [Int]

    func area() -> Int {
        return cells.reduce(0, +)
    }
}

final class Box {
    let items: any Sequence<String>
    let shape: any Shape
    let names: [String]
    let make: () -> [Int]

    init(_ items: any Sequence<String>, _ cells: [Int]) {
        self.items = items
        shape = Row(cells: cells)
        names = items.map { $0 + "!" }
        make = { cells.map { $0 * 2 } }
    }
}

final class Holder {
    let box: Box

    init(_ box: Box) {
        self.box = box
    }
}

var kept: [[String]] = []
for i in 0..<3 {
    let words = ["x\(i)", "y\(i)"]
    print(Box(words, [i]).items.sorted().joined(separator: "-"))
    print(Box(words, [i, 1]).shape.area(), Box(words, [i]).names.sorted(), Box(words, [i, 7]).make())
    print(Holder(Box(words, [i])).box.items.map { $0.count }, Holder(Box(words, [3, i])).box.make())
    kept.append(Box(words, []).items.sorted { $0 > $1 })
}
print(kept)
