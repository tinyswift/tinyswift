// `_` among type arguments of what is made, key paths whose root the context
// says, and sequences shuffled.
struct Pair<A, B> {
    var a: A
    var b: B
}
let small = Pair<Int8, _>(a: 1, b: "x")
print(small, type(of: small.a))
let other: Pair<_, Float> = Pair(a: 1, b: 2)
print(other)
let ages = Dictionary<String, _>(uniqueKeysWithValues: [("Ann", 31), ("Bob", 5)])
print(ages["Ann"]!, ages.count)

struct Address {
    var city = "Rome"
    var zip: Int?
}
struct Person {
    var name = "Ann"
    var address = Address()
}
struct Lens<Whole, Part> {
    let get: (Whole) -> Part
    let set: (inout Whole, Part) -> Void
    init(_ path: WritableKeyPath<Whole, Part>) {
        get = { $0[keyPath: path] }
        set = { $0[keyPath: path] = $1 }
    }
    init(get: @escaping (Whole) -> Part, set: @escaping (inout Whole, Part) -> Void) {
        self.get = get
        self.set = set
    }
    func then<Inner>(_ other: Lens<Part, Inner>) -> Lens<Whole, Inner> {
        Lens<Whole, Inner>(
            get: { other.get(self.get($0)) },
            set: { whole, inner in
                var part = self.get(whole)
                other.set(&part, inner)
                self.set(&whole, part)
        })
    }
}
func read<Part>(_ lens: Lens<Person, Part>) -> Part { lens.get(Person()) }

var person = Person()
let city = Lens(\Person.address).then(Lens(\.city))
city.set(&person, "Oslo")
print(city.get(person), person.address.zip == nil, read(Lens(\.name)))
let zip = Lens<Person, _>(\.address.zip)
zip.set(&person, 5)
print(person.address.zip!)
print(\Person.name == \.name, \Person.address.city == \.name)
print((1...3).shuffled().sorted(), (0..<4).shuffled().count, ages.shuffled().count)

extension Sequence {
    func sorted<T: Comparable>(by path: KeyPath<Element, T>, _ order: (T, T) -> Bool = (<)) -> [Element] {
        sorted { order($0[keyPath: path], $1[keyPath: path]) }
    }
}
print(["ccc", "a", "bb"].sorted(by: \.count), ["ccc", "a", "bb"].sorted(by: \.count, >))
