// Tuples whose parts have other, but fitting, types, and arrays of class types.
class Animal {
    let name: String
    required init(name: String) { self.name = name }
    class var kind: String { "animal" }
}

final class Dog: Animal {
    override class var kind: String { "dog" }
}

final class Cat: Animal {
    override class var kind: String { "cat" }
}

func grow(_ a: Animal) -> (Dog, Int) {
    (Dog(name: a.name + "!"), a.name.count)
}

let asAnimals: (Dog) -> (Animal, Int?) = grow
let grown = asAnimals(Dog(name: "Rex"))
print(grown.0.name, grown.1 ?? 0)

let pair = (Dog(name: "Ada"), 1)
var wider: (Animal, Int?) = pair
print(wider.0.name, wider.1 ?? -1)
wider.1 = nil
wider.0 = Cat(name: "Tom")
print(wider.0.name, wider.1 ?? -1, pair.0.name, pair.1)

let labeled: (first: Animal, second: Any) = pair
print(labeled.first.name, labeled.second)

func sum(_ t: (Animal, Int?)) -> Int {
    t.0.name.count + (t.1 ?? 0)
}

print(sum(pair), sum(grow(pair.0)))
let maybe: (Animal, Int?)? = pair
print(maybe?.0.name ?? "none")

func describe(_ make: (Int) -> Any) {
    print(make(1))
}

func text(_ i: Int) -> String { "text \(i)" }

describe(text)

let kinds = [Dog.self, Cat.self, Animal.self]
for kind in kinds {
    print(kind.kind, kind.init(name: "x").name)
}
print([Dog.self, Cat.self].map { $0.kind })
