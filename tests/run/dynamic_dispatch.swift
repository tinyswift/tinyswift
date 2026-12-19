// Overrides reached through existentials, weak references to subclass
// instances, and casts from `any P` to classes.
protocol Named {
    var name: String { get }
    func greet() -> String
}

class Animal: Named {
    var name: String { "animal" }
    func greet() -> String { "I am \(name)" }
}

class Dog: Animal {
    override var name: String { "dog" }
}

final class Puppy: Dog {
    override func greet() -> String { "yip! " + super.greet() }
}

struct Rock: Named {
    var name: String { "rock" }
    func greet() -> String { "..." }
}

func run() {
    let all: [any Named] = [Animal(), Dog(), Puppy(), Rock()]
    for a in all {
        print(a.greet())
    }
    var dogs = 0
    for a in all {
        if let d = a as? Dog {
            dogs += 1
            print("dog-like:", d.name)
        }
        if a is Rock {
            print("a rock")
        }
    }
    print(dogs)
    let holder = Holder()
    do {
        let p = Puppy()
        holder.pet = p
        let seen: String = holder.pet?.name ?? "gone"
        print(seen)
    }
    let after: String = holder.pet?.name ?? "gone"
    print(after)
}

final class Holder {
    weak var pet: Animal?
}

run()
