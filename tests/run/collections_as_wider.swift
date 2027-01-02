// Arrays and dictionaries where ones of other, but fitting, elements are
// expected, and tasks that cannot throw.
import _Concurrency

protocol Shape {
    var sides: Int { get }
}
struct Square: Shape {
    var sides = 4
}
class Animal {
    var name: String { "animal" }
}
final class Dog: Animal {
    override var name: String { "dog" }
}

func count(_ shapes: [any Shape]) -> Int {
    return shapes.reduce(0) { $0 + $1.sides }
}

let squares = [Square(), Square(sides: 5)]
let shapes: [any Shape] = squares
print(shapes.count, count(squares))
let dogs: [Dog] = [Dog()]
let animals: [Animal] = dogs
print(animals[0].name)
let ages: [String: Int] = ["Ann": 30]
let values: [String: Any] = ages
print(values["Ann"] as! Int)
let numbers: [Int] = [1, 2]
let maybe: [Int?] = numbers
print(maybe, maybe[0] == 1)
let some: [Square]? = squares
let others: [any Shape]? = some
print(others?.count ?? 0)

final class Loader {
    var running: Task<Void, Never>?
    var failing: Task<Void, any Error>?

    func start() {
        running = Task { print("running") }
    }

    func startFailing() {
        failing = Task { print("could fail") }
    }
}

func make() -> Task<Void, Never> {
    return Task { print("made") }
}

let loader = Loader()
loader.start()
await loader.running?.value
loader.startFailing()
try await loader.failing?.value
await make().value
var all: [Task<Void, Never>] = []
all.append(Task { print("in an array") })
for task in all {
    await task.value
}
