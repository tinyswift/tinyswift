// `Codable` through a protocol, in constraints, and with properties whose
// types come from their values.
import Foundation

protocol Record: Codable { var id: Int { get } }
struct User: Record {
    var id = 1
    var name = "unknown"
    var score = -2.5
    var active = true
}

func copy<T: Codable>(_ value: T) throws -> T {
    try JSONDecoder().decode(T.self, from: JSONEncoder().encode(value))
}

var u = User()
u.name = "Ada"
u.score = 9.5
let again = try copy(u)
print(again.id, again.name, again.score, again.active)
let part = try JSONDecoder().decode(User.self, from: Data("{\"id\":4,\"name\":\"x\",\"score\":3,\"active\":false}".utf8))
print(part.id, part.name, part.score, part.active)
