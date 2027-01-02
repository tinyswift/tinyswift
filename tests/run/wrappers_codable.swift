// Property wrappers in `Codable` types.
import Foundation

@propertyWrapper struct Fallback: Codable {
    var wrappedValue = 9
    init() {}
    init(from decoder: any Decoder) throws {
        wrappedValue = try decoder.singleValueContainer().decode(Int.self)
    }
    func encode(to encoder: any Encoder) throws {
        var container = encoder.singleValueContainer()
        try container.encode(wrappedValue)
    }
}

// A missing key gives the wrapper's own value.
extension KeyedDecodingContainer {
    func decode(_ type: Fallback.Type, forKey key: Key) throws -> Fallback {
        try decodeIfPresent(type, forKey: key) ?? Fallback()
    }
}

@propertyWrapper struct Kept<Value: Codable>: Codable {
    private var value: Value
    var wrappedValue: Value {
        get { value }
        set { value = newValue }
    }
    init(wrappedValue: Value) { value = wrappedValue }
    init(from decoder: any Decoder) throws { value = try Value(from: decoder) }
    func encode(to encoder: any Encoder) throws { try value.encode(to: encoder) }
}

struct Person: Codable {
    let firstName: String
    @Fallback var visits: Int
    @Kept var title: String = "none"
    var age: Int?
}

struct Short: Codable {
    @Kept var number: Int
    enum CodingKeys: String, CodingKey { case number = "n" }
}

let encoder = JSONEncoder()
encoder.outputFormatting = .sortedKeys
let decoder = JSONDecoder()

func text<T: Encodable>(_ value: T) throws -> String {
    String(decoding: try encoder.encode(value), as: UTF8.self)
}

var person = try decoder.decode(Person.self, from: Data(#"{"firstName":"Al","title":"x"}"#.utf8))
print(person.firstName, person.visits, person.title, person.age as Any)
person.visits = 4
person.title += "!"
person.age = 30
print(try text(person))
print(try text(Short(number: 3)))
print(try decoder.decode(Short.self, from: Data(#"{"n":8}"#.utf8)).number)
do {
    _ = try decoder.decode(Person.self, from: Data(#"{"firstName":"Al"}"#.utf8))
} catch DecodingError.keyNotFound(let key, _) {
    print("missing", key.stringValue)
}
