class Dog { let name: String; init(_ n: String) { name = n } }
final class Puppy: Dog {}
extension Dog: Comparable { static func < (l: Dog, r: Dog) -> Bool { l.name < r.name }; static func == (l: Dog, r: Dog) -> Bool { l.name == r.name } }
print([Puppy("b"), Dog("a")].min()!.name, Puppy("x") < Puppy("y"), [Puppy("b"), Puppy("a")].sorted().map(\.name))
