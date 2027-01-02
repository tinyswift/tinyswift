// `some P<Output>` from an extension of the protocol.
protocol Source<Output> {
    associatedtype Output
    func each(_ body: @escaping (Output) -> Void)
}
struct Items<Output>: Source {
    let items: [Output]
    func each(_ body: @escaping (Output) -> Void) { items.forEach(body) }
}
struct Mapped<Up: Source, Output>: Source {
    let up: Up
    let change: (Up.Output) -> Output
    func each(_ body: @escaping (Output) -> Void) { up.each { body(change($0)) } }
}
struct Filtered<Up: Source>: Source {
    let up: Up
    let wanted: (Up.Output) -> Bool
    func each(_ body: @escaping (Up.Output) -> Void) { up.each { if wanted($0) { body($0) } } }
}
extension Source {
    func map<T>(_ change: @escaping (Output) -> T) -> some Source<T> { Mapped(up: self, change: change) }
    func scan<A>(_ first: A, _ add: @escaping (A, Output) -> A) -> some Source<A> {
        var sum = first
        return map {
            sum = add(sum, $0)
            return sum
        }
    }
}
extension Source where Output: Equatable {
    func withoutRepeats() -> some Source<Output> {
        var last: Output?
        return Filtered(up: self) { new in
            defer { last = new }
            return new != last
        }
    }
}
let numbers = Items(items: [1, 1, 2, 3, 3])
numbers.withoutRepeats().each { print($0, terminator: " ") }
numbers.scan(0, +).map { "sum \($0)" }.each { print($0, terminator: " ") }
print()

enum Counter {
    static nonisolated(unsafe) var count = 0
}
Counter.count += 2
print(Counter.count)
