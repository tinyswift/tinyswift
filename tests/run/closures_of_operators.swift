// The other operand of an operator says what a closure gives.
enum Value {
    case none, flag(Bool), number(Int)
}

struct Parser<Output> {
    let run: (inout Substring) -> Output?
    init(_ run: @escaping (inout Substring) -> Output?) { self.run = run }
    func map<T>(_ change: @escaping (Output) -> T) -> Parser<T> {
        Parser<T> { text in run(&text).map(change) }
    }
}

infix operator <|>: AdditionPrecedence
func <|> <A>(a: Parser<A>, b: @autoclosure @escaping () -> Parser<A>) -> Parser<A> {
    Parser { text in a.run(&text) ?? b().run(&text) }
}

func word(_ word: String) -> Parser<String> {
    Parser { text in
        guard text.hasPrefix(word) else { return nil }
        text.removeFirst(word.count)
        return word
    }
}
let number = Parser<Int> { text in
    let digits = text.prefix { $0.isNumber }
    text.removeFirst(digits.count)
    return Int(digits)
}
let value = number.map(Value.number) <|> word("none").map { _ in .none } <|> word("yes").map { .flag(!$0.isEmpty) }

var text: Substring = "12yesnone?"
while let found = value.run(&text) {
    print(found, text)
}
