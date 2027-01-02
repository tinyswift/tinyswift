// Classes that inherit from a typealias of a class and protocols, and `nil`
// next to a plain value in a generic call.

protocol Nameable {
    var name: String { get }
}

protocol Aged {
    var age: Int { get }
}

class Base {
    let id: Int
    init(id: Int) { self.id = id }
    func hello() -> String { "base \(id)" }
}

typealias Both = Base & Nameable
typealias Swapped = Nameable & Aged & Base

class First: Both {
    var name = "first"
    override func hello() -> String { "first, " + super.hello() }
}

final class Second: Swapped {
    var name: String { "second" }
    let age: Int
    init(age: Int) {
        self.age = age
        super.init(id: age * 2)
    }
}

final class Third: Aged & Base, CustomStringConvertible {
    var age: Int { id + 1 }
    var description: String { "third \(id) \(age)" }
}

let values: [any Both] = [First(id: 1), Second(age: 4)]
for v in values {
    print(v.hello(), v.name, v.id)
}
print(Third(id: 7))

func same<T: Equatable>(_ a: T, _ b: T) -> Bool {
    a == b
}

func pair<T>(_ a: T, _ b: T) -> [T] {
    [a, b]
}

let some: Int? = nil
print(same(1, nil), same("a", nil), same(nil, some))
print(pair(3, nil).count, pair(nil, "x").compactMap { $0 })
