// Result builders of the values that are called like functions.

@resultBuilder enum Sum {
    static func buildBlock(_ parts: Int...) -> Int { parts.reduce(0, +) }
    static func buildEither(first part: Int) -> Int { part }
    static func buildEither(second part: Int) -> Int { part }
    static func buildArray(_ parts: [Int]) -> Int { parts.reduce(0, +) }
}

struct Times {
    var factor = 1
    func callAsFunction(@Sum _ content: () -> Int) -> Int { content() * factor }
    func twice() -> Times { Times(factor: factor * 2) }
}

let once = Times()
print(once { 1; 2 })
print((once.twice()) { 1; 2 })
let nested = (once.twice()) {
    for i in 0..<3 {
        if i == 1 {
            once { i }
        } else {
            (once.twice()) { i; 1 }
        }
    }
}
print(nested)

// Parentheses around a condition are still only that.
let on = true
if (on) { print("on") }
