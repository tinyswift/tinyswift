@resultBuilder
struct Lines {
    static func buildBlock(_ parts: String...) -> String { return parts.joined(separator: "\n") }
    static func buildOptional(_ part: String?) -> String { return part ?? "-" }
    static func buildEither(first part: String) -> String { return "1:" + part }
    static func buildEither(second part: String) -> String { return "2:" + part }
    static func buildArray(_ parts: [String]) -> String { return "[" + parts.joined(separator: ",") + "]" }
    static func buildExpression(_ part: String) -> String { return part }
    static func buildExpression(_ part: Int) -> String { return "#" + String(part) }
}
@Lines func page(_ n: Int) -> String {
    "title"
    n
    let half = n / 2
    if n > 3 { "big"; half }
    if n == 1 { "one" } else if n == 2 { "two" } else { "many" }
    for i in 0..<n where i != 1 { i; "x" }
    switch n {
    case 1: "s1"
    case 2: "s2"
    default: "s3"
    }
}
print(page(2))
print(page(5))
func wrap(_ title: String, @Lines _ content: () -> String) -> String { return title + "{" + content() + "}" }
print(wrap("a") { "x"; 1; "y" })
print(wrap("b", { "only" }))
struct View {
    let text: String
    init(@Lines body: () -> String) { text = body() }
    @Lines var twice: String { text; text }
    @Lines var both: String { get { text; 2 } }
}
let v = View { "q"; do { "in"; 3 } }
print(v.text, v.twice, v.both)

// Generic methods.
@resultBuilder
struct Pairs {
    static func buildBlock() -> Int { return 0 }
    static func buildBlock<A>(_ a: A) -> A { return a }
    static func buildBlock<A, B>(_ a: A, _ b: B) -> (A, B) { return (a, b) }
    static func buildBlock<A, B, C>(_ a: A, _ b: B, _ c: C) -> (A, B, C) { return (a, b, c) }
    static func buildOptional<A>(_ a: A?) -> A? { return a }
    static func buildEither<A>(first a: A) -> A { return a }
    static func buildEither<A>(second a: A) -> A { return a }
    static func buildArray<A>(_ all: [A]) -> [A] { return all }
}
func pairs<T>(_ on: Bool, @Pairs _ make: (Bool) -> T) -> T { return make(on) }
let three = pairs(true) { on in
    1
    "two"
    if on { 3.5 }
}
print(three.0, three.1, three.2 ?? 0)
let either = pairs(false) { on in
    if on { 1 } else { 2 }
}
print(either)
print(pairs(true) { _ in for x in ["a", "bb"] { x.count } }, pairs(true) { _ in })

// One value after the other, with a type argument.
@resultBuilder
enum Sum<Number: Numeric> {
    static func buildPartialBlock(first: Number) -> Number { return first }
    static func buildPartialBlock(accumulated: Number, next: Number) -> Number { return accumulated * 10 + next }
    static func buildFinalResult(_ all: Number) -> [Number] { return [all] }
}
@Sum<Int> func digits() -> [Int] {
    1
    2
    3
}
print(digits())

// The builder comes from the protocol; `return` does without it.
protocol Page {
    @Lines var body: String { get }
    @Lines func foot(_ n: Int) -> String
}
struct Home: Page {
    var body: String {
        "home"
        1
    }
    func foot(_ n: Int) -> String { return "foot" + String(n) }
}
print(Home().body, Home().foot(2))

// What a struct keeps as a closure, statements that may fail, nested ones.
struct Item {
    var name: String
    @Lines var content: () -> String
}
print(Item(name: "i") { "c1"; "c2" }.content())
struct Bad: Error {}
@Lines func checked(_ n: Int) throws -> String {
    let (a, b) = (n, n + 1)
    if a > 2 { throw Bad() }
    if let c = [10, 20, 30].first(where: { $0 > b * 10 }) { c } else { "none" }
    wrap("w") { "inner"; if a == 1 { "one" } }
}
do {
    print(try checked(1))
    print(try checked(3))
} catch {
    print("failed")
}
