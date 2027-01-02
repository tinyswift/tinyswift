// Dictionaries whose keys are written as the names of an object.
import Foundation

enum Direction: String, Codable, CodingKeyRepresentable {
    case north, south
}

enum Floor: Int, Codable, CodingKeyRepresentable {
    case ground, first
}

// (Without the protocol: an array of keys and values.)
enum Plain: String, Codable {
    case a
}

struct Name: Hashable, Codable, CodingKeyRepresentable {
    struct Key: CodingKey {
        let stringValue: String
        var intValue: Int? { nil }
        init(text: String) { stringValue = text }
        init?(stringValue: String) { self.stringValue = stringValue }
        init?(intValue: Int) { return nil }
    }

    let text: String
    var codingKey: any CodingKey { Key(text: "#" + text) }

    init(_ text: String) { self.text = text }

    init?<T: CodingKey>(codingKey: T) {
        guard codingKey.stringValue.hasPrefix("#") else { return nil }
        text = String(codingKey.stringValue.dropFirst())
    }
}

struct Room: Codable, Equatable {
    var exits: [Direction: String]
    var floors: [Floor: [Int]] = [:]
    var names: [Name: Bool]?
    var plain: [Plain: Int] = [:]
}

let encoder = JSONEncoder()
encoder.outputFormatting = .sortedKeys
let room = Room(
    exits: [.north: "attic", .south: "hall"], floors: [.ground: [1], .first: []], names: [Name("x"): true],
    plain: [.a: 1])
let data = try encoder.encode(room)
print(String(decoding: data, as: UTF8.self))
let back = try JSONDecoder().decode(Room.self, from: data)
print(back == room, back.exits[.south] ?? "none", back.names?[Name("x")] ?? false)
for text in [#"{"exits":{"west":"x"}}"#, #"{"exits":{},"floors":{"1":[2]},"plain":["a",3]}"#] {
    do {
        let room = try JSONDecoder().decode(Room.self, from: Data(text.utf8))
        print(room.exits.count, room.floors[.first] ?? [], room.plain[.a] ?? 0)
    } catch {
        print("not a room")
    }
}
