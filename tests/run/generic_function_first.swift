// A generic function declared before classes that inherit.
func twice<T>(_ x: T) -> [T] {
    return [x, x]
}

class Base {
    let n: Int
    init(_ n: Int) {
        self.n = n
    }
}

class Derived: Base {
    var name = "d"
}

let d = Derived(3)
print(twice(d.n), d.name)
