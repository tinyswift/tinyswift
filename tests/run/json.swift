// Codable with Foundation's JSONEncoder and JSONDecoder.
import Foundation

enum Role: String, Codable {
    case admin, guest
}
struct Address: Codable {
    let city: String
    let zip: Int
}
struct User: Codable {
    let name: String
    let age: Int
    let score: Double
    let active: Bool
    let role: Role
    let tags: [String]
    let address: Address
    let nickname: String?
    var scores: [String: Int]
}

let user = User(
    name: "Ada", age: 36, score: 9.5, active: true, role: .admin, tags: ["math", "a/b"],
    address: Address(city: "London", zip: 1815), nickname: nil, scores: ["x": 1, "a": 2])
let encoder = JSONEncoder()
encoder.outputFormatting = .sortedKeys
let data = try encoder.encode(user)
let text = String(data: data, encoding: .utf8)!
print(text)
let decoded = try JSONDecoder().decode(User.self, from: data)
print(decoded.name, decoded.address.city, decoded.role, decoded.nickname == nil, decoded.scores["a"]!)
encoder.outputFormatting = [.prettyPrinted, .sortedKeys]
print(String(data: try encoder.encode([Address(city: "Paris", zip: 75)]), encoding: .utf8)!)
let list = try JSONDecoder().decode([Address].self, from: Data("[{\"city\": \"Oslo\", \"zip\": 1, \"extra\": [1, {\"a\": null}]}]".utf8))
print(list[0].city, list.count)
do {
    _ = try JSONDecoder().decode(Address.self, from: Data("{\"city\": \"Rome\"}".utf8))
} catch {
    print("missing key")
}
struct Empty: Codable {}
print(String(data: try JSONEncoder().encode(Empty()), encoding: .utf8)!)
print(try JSONDecoder().decode(Empty.self, from: Data("{\"a\": [1]}".utf8)))
