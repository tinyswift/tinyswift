// `weak` properties of structs.
protocol Listener: AnyObject {
    var name: String { get }
}
final class Ear: Listener {
    let name: String
    init(_ name: String) { self.name = name }
    deinit { print("bye", name) }
}
struct Entry {
    weak var listener: (any Listener)?
    weak private(set) var ear: Ear?
    var count = 1
    mutating func forget() { ear = nil }
}
struct Box<T: AnyObject> {
    weak var value: T?
}
final class Hub {
    private var entries: [ObjectIdentifier: Entry] = [:]
    func add(_ e: Ear) { entries[ObjectIdentifier(e)] = Entry(listener: e, ear: e) }
    func names() -> [String] {
        entries = entries.filter { $0.value.listener != nil }
        return entries.values.compactMap { $0.listener?.name }.sorted()
    }
}
final class Person {
    let name: String
    init(_ name: String) { self.name = name }
}
struct Owned {
    unowned let person: Person
    unowned var other: Person
    var both: String { person.name + other.name }
}
func run() {
    var a: Ear? = Ear("a")
    var entry = Entry(listener: a, ear: a)
    let copy = entry
    print(entry.listener?.name ?? "none", entry.ear?.name ?? "none", entry.count)
    entry.forget()
    print(copy.ear?.name ?? "none", entry.ear?.name ?? "none")
    let box = Box(value: a)
    print(box.value === a)
    a = nil
    print(copy.listener == nil, copy.ear == nil, box.value == nil)
    let none = Entry(count: 3)
    print(none.count, none.ear == nil)
    let hub = Hub()
    let b = Ear("b")
    hub.add(b)
    do {
        let c = Ear("c")
        hub.add(c)
        print(hub.names())
    }
    print(hub.names(), b.name)
    let first = Person("first")
    let second = Person("second")
    var owned = Owned(person: first, other: second)
    print(owned.both)
    owned.other = first
    print(owned.both)
    print(first.name, second.name)
}
run()
