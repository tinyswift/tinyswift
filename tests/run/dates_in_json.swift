// Dates and UUIDs, and both in JSON.
import Foundation

let d = Date(timeIntervalSince1970: 1_700_000_000)
print(d + 60, d - 86_400, (d + 60).timeIntervalSince(d), d.timeIntervalSinceReferenceDate)
var later = d
later += 3600
print(later, later > d, Set([d, later, d]).count, d.distance(to: later), d.advanced(by: 1))
let gap: TimeInterval = 90
print(Date(timeInterval: gap, since: d), Date.distantPast < d, Date.now < Date.distantFuture)
let iso = ISO8601DateFormatter()
print(iso.string(from: d), d.ISO8601Format())
print(iso.date(from: "2024-02-29T12:30:00Z")!, iso.date(from: "2024-02-29T01:30:00+02:00")!)
print(iso.date(from: "yesterday") == nil, iso.date(from: "1969-12-31T23:59:58Z")!.timeIntervalSince1970)

struct Event: Codable, Equatable {
    var name: String
    var at: Date
    var id: UUID
}
let id = UUID(uuidString: "e621e1f8-c36c-495a-93fc-0c247a3e6e5f")!
print(id, id.uuidString == "\(id)", UUID(uuidString: "nope") == nil, id == UUID(uuidString: id.uuidString))
let event = Event(name: "start", at: d, id: id)
let encoder = JSONEncoder()
encoder.outputFormatting = [.sortedKeys]
let decoder = JSONDecoder()
print(String(data: try encoder.encode(event), encoding: .utf8)!)
print(try decoder.decode(Event.self, from: try encoder.encode(event)) == event)
encoder.dateEncodingStrategy = .iso8601
decoder.dateDecodingStrategy = .iso8601
print(String(data: try encoder.encode([event]), encoding: .utf8)!)
print(try decoder.decode([Event].self, from: try encoder.encode([event])) == [event])
encoder.dateEncodingStrategy = .millisecondsSince1970
decoder.dateDecodingStrategy = .millisecondsSince1970
print(String(data: try encoder.encode(["at": d]), encoding: .utf8)!)
print(try decoder.decode([String: Date].self, from: try encoder.encode(["at": d]))["at"]!)
let (a, b) = (UUID(), UUID())
print(a != b, a.uuidString.count, Array(a.uuidString)[14], "89AB".contains(Array(a.uuidString)[19]))
