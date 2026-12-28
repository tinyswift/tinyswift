// Type aliases inside generic types.
struct Pair<T> {
    typealias Both = (T, T)
    typealias List = [T]
    typealias Test = (T) -> Bool

    var both: Both

    func list() -> List {
        return [both.0, both.1]
    }

    func filtered(_ test: Test) -> List {
        var out: List = []
        for x in list() {
            if test(x) {
                out.append(x)
            }
        }
        return out
    }

    func swapped() -> Pair<T> {
        let other: Both = (both.1, both.0)
        return Pair(both: other)
    }
}

protocol Container {
    associatedtype Item
    var count: Int { get }
    func item(at i: Int) -> Item
}

struct Stack<Element>: Container {
    typealias Item = Element

    var items: [Element] = []

    var count: Int {
        return items.count
    }

    func item(at i: Int) -> Item {
        return items[i]
    }
}

final class Node<Key, Value> {
    typealias Entry = (key: Key, value: Value)
    typealias Next = Node<Key, Value>?

    let entry: Entry
    var next: Next = nil

    init(_ entry: Entry) {
        self.entry = entry
    }
}

func last<C: Container>(_ c: C) -> C.Item {
    return c.item(at: c.count - 1)
}

let p = Pair(both: (3, 8))
print(p.list(), p.swapped().list(), p.filtered { $0 > 5 })
print(Pair<String>(both: ("a", "b")).swapped().both.0)
print(last(Stack(items: [1.5, 2.5])))
let a = Node<String, Int>((key: "one", value: 1))
a.next = Node((key: "two", value: 2))
print(a.entry.key, a.next!.entry.value)
