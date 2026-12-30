// Generic parameters limited to a class and its subclasses.
class Animal {
    var name: String
    init(name: String) { self.name = name }
    required init() { name = "none" }
    func sound() -> String { "..." }
    static func kind() -> String { "animal" }
}
protocol Loud { var volume: Int { get }; func shout() -> String }
class Dog: Animal, Loud {
    var volume: Int { 11 }
    func shout() -> String { sound().uppercased() }
    override func sound() -> String { "woof" }
}
final class Puppy: Dog { override func sound() -> String { "yip" } }
func describe<T: Animal>(_ a: T) -> (T, String) { (a, a.name + " says " + a.sound()) }
func loud<T: Animal & Loud>(_ a: T) -> String { "\(a.name) \(a.shout()) \(a.volume)" }
func both<T: Animal>(_ a: T, _ b: T) -> Animal where T: Loud { a.volume > b.volume ? a : b }
func rename<T>(_ a: T, _ n: String) -> T where T: Animal { a.name = n; return a }
struct Cage<A: Animal> {
    var animals: [A] = []
    mutating func add(_ a: A) { animals.append(a) }
    func sounds() -> [String] { animals.map { $0.sound() } }
    var first: A? { animals.first }
}
class Keeper<A: Dog> { let a: A; init(_ a: A) { self.a = a }; func call() -> String { a.shout() } }
let p = describe(Puppy(name: "Rex"))
print(p.0.shout(), p.1)
print(loud(Dog(name: "Fido")), both(Dog(name: "a"), Dog(name: "b")).name)
print(rename(Dog(), "Max").shout())
var c = Cage<Dog>()
c.add(Dog(name: "x")); c.add(Puppy(name: "y"))
print(c.sounds(), c.first?.volume ?? 0)
print(Keeper(Puppy()).call())

// Making values of the type, and an associated type that is one.
func make<T: Animal>(_ t: T.Type) -> T { T() }
print(make(Puppy.self).sound(), make(Animal.self).sound())
protocol Holder { associatedtype Held: Animal; var held: Held? { get } }
class Base {}
class Pen<Held: Animal>: Base, Holder { var held: Held? }
func peek<H: Holder>(_ h: H) -> String { h.held?.sound() ?? "nobody" }
let pen = Pen<Dog>()
print(peek(pen))
pen.held = Puppy()
print(peek(pen))
