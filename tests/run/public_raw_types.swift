// Public types whose `init` fulfills an `init?` of a protocol.

public struct Name: Hashable, RawRepresentable, Sendable {
    public let rawValue: String

    public init(_ rawValue: String) {
        self.rawValue = rawValue
    }

    public init(rawValue: String) {
        self.rawValue = rawValue
    }
}

public protocol Parsed {
    init?(text: String)
}

public struct Word: Parsed {
    public let length: Int

    public init(text: String) {
        length = text.count
    }
}

func parse<T: Parsed>(_ type: T.Type, _ text: String) -> T? {
    T(text: text)
}

extension Name {
    public static let saved = Name("saved")
}

print(Name(rawValue: "x") == Name("x"), Name.saved.rawValue)
print(Word(text: "four").length, parse(Word.self, "three")?.length ?? 0)
