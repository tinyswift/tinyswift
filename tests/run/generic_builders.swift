// A result builder whose type parameter the statements tell.
@resultBuilder enum ListBuilder<T> {
    static func buildExpression(_ e: T) -> [T] { [e] }
    static func buildExpression(_ e: [T]) -> [T] { e }
    static func buildBlock(_ parts: [T]...) -> [T] { parts.flatMap { $0 } }
    static func buildOptional(_ part: [T]?) -> [T] { part ?? [] }
    static func buildEither(first part: [T]) -> [T] { part }
    static func buildEither(second part: [T]) -> [T] { part }
    static func buildArray(_ parts: [[T]]) -> [T] { parts.flatMap { $0 } }
}
func list<T>(@ListBuilder<T> _ make: () -> [T]) -> [T] { make() }
func numbers(_ on: Bool) -> [Int] {
    list {
        1
        [2, 3]
        if on { 4 } else { 5 }
        if !on { [6] }
        for i in 7...8 { i * 10 }
    }
}
print(numbers(true), numbers(false))
let words: [String] = list { "a"; ["b", "c"] }
print(words)
// Of two functions of the type, the one that says more about what it takes.
enum Kind<T> {
    static func of(_ value: T) -> String { "one \(T.self)" }
    static func of(_ values: [T]) -> String { "many \(T.self)" }
}
print(Kind.of(2), Kind.of([1, 2]), Kind.of(words), Kind<Int>.of([1]))
