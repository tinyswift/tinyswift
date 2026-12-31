// `Bool` can be an enum's raw type once it takes a literal that a raw value may be.
extension Bool: @retroactive ExpressibleByIntegerLiteral {
    public init(integerLiteral value: Int) {
        self = value != 0
    }
}

enum Answer: Bool {
    case yes = true
    case no = false
}

print(Bool(integerLiteral: 3), Bool(integerLiteral: 0))
print(Answer.yes.rawValue, Answer.no.rawValue)
if let a = Answer(rawValue: false) {
    print(a, a == .no)
}
