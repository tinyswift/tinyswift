// Property wrappers of parameters, and literals with keys that are no texts.
import Foundation

@propertyWrapper struct Clamped<Value: Comparable> {
    private var value: Value
    let range: ClosedRange<Value>
    init(wrappedValue: Value, _ range: ClosedRange<Value>) {
        self.range = range
        value = min(max(wrappedValue, range.lowerBound), range.upperBound)
    }
    var wrappedValue: Value {
        get { value }
        set { value = min(max(newValue, range.lowerBound), range.upperBound) }
    }
    var projectedValue: ClosedRange<Value> { range }
}

@propertyWrapper struct Trimmed {
    var wrappedValue: String
    init(wrappedValue: String) {
        self.wrappedValue = wrappedValue.trimmingCharacters(in: .whitespaces)
    }
}

func volume(@Clamped(0...10) _ level: Int, @Trimmed of name: String) -> String {
    return "\(name): \(level) of \($level.upperBound)"
}
print(volume(40, of: "  radio "))

struct Tag {
    let name: String
    init(@Trimmed name: String) { self.name = name }
    func joined(@Trimmed with other: String, count: Int = 1) -> String {
        return name + String(repeating: "+" + other, count: count)
    }
}
print(Tag(name: " a ").joined(with: " b "), Tag(name: "x").joined(with: "y ", count: 2))

func precedence(_ op: Character) -> Int? {
    return ["+": 1, "-": 1, "*": 2, "/": 2][op]
}
print(precedence("*") ?? 0, precedence("-") ?? 0, precedence("?") ?? 0)

var one = CollectionOfOne(3)
print(one.map { $0 + 1 }, one.count, one.first ?? 0, [1, 2] + CollectionOfOne(5))
one[0] = 7
print(Array(one))

"first\nsecond\n\nlast".enumerateLines { line, stop in
    print("<\(line)>")
    stop = line.isEmpty
}
