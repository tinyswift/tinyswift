// Associated types that are types nested in the conforming type.

protocol Worker: CustomStringConvertible {
    associatedtype State: RawRepresentable<String>, CaseIterable
    var state: State { get set }
    static var kind: String { get }
}

extension Worker {
    var description: String { "\(Self.kind) is \(state.rawValue)" }

    mutating func advance() {
        let all = Array(State.allCases)
        if let i = all.firstIndex(where: { $0.rawValue == state.rawValue }), i + 1 < all.count {
            state = all[i + 1]
        }
    }
}

struct Printer: Worker {
    enum State: String, CaseIterable { case idle, printing, done }
    var state = State.idle
    static let kind = "printer"
}

struct Door: Worker {
    enum State: String, CaseIterable { case closed, open }
    var state = State.open
    static let kind = "door"
}

var workers: [any Worker] = [Printer(), Door()]
for i in workers.indices {
    workers[i].advance()
}
print(workers)

protocol Shelf {
    associatedtype Item: Identifiable
    var items: [Item] { get }
}

extension Shelf {
    func ids() -> [Item.ID] { items.map(\.id) }
}

struct Library: Shelf {
    struct Item: Identifiable {
        let id: Int
    }
    var items = [Item(id: 4), Item(id: 2)]
}

struct Box<T>: Shelf {
    struct Item: Identifiable {
        let id: String
        let value: T
    }
    var items = [Item]()
}

print(Library().ids())
print(Box<Int>(items: [Box<Int>.Item(id: "a", value: 1)]).ids())

func first(_ x: some Identifiable<Int>) -> Int { x.id + 1 }
func name<T: RawRepresentable<String>>(_ x: T) -> String { x.rawValue }
print(first(Library.Item(id: 6)), name(Door.State.open))

// Those that the value of a property says.
struct Row: Identifiable { let id = 5 }
struct Cell: Identifiable { let id = "x" + "y" }
func id<T: Identifiable>(_ t: T) -> T.ID { t.id }
print(id(Row()), id(Cell()))

protocol Holder {
    associatedtype Value
    var value: Value { get }
}
struct Numbers: Holder { var value = [1] }
struct Table: Holder { var value = ["a": [1.5]] }
struct Evens: Holder { let value = (1...3).map { $0 * 2 } }
print(Numbers().value, Table().value, Evens().value)

let rows = [["a", "b"], ["c"]]
print((rows.first ?? []).indices.map { $0 + 1 }, (rows.isEmpty ? [] : rows[1]).indices.map { $0 })
