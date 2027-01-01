import Foundation
// JSON of nested types with custom keys, dates and defaults.
struct Order: Codable, Equatable { enum Status: String, Codable, CaseIterable { case open, shipped = "sent", closed }
    struct Line: Codable, Equatable { let sku: String; var qty: Int = 1; let price: Double?; enum CodingKeys: String, CodingKey { case sku, qty = "quantity", price }
        init(sku: String, qty: Int, price: Double?) { self.sku = sku; self.qty = qty; self.price = price }
        init(from d: Decoder) throws { let c = try d.container(keyedBy: CodingKeys.self); sku = try c.decode(String.self, forKey: .sku); qty = try c.decodeIfPresent(Int.self, forKey: .qty) ?? 1; price = try c.decodeIfPresent(Double.self, forKey: .price) } }
    let id: Int; var status: Status; var lines: [Line]; var tags: Set<String>?; var meta: [String: String] = [:]
    var total: Double { lines.reduce(0) { $0 + Double($1.qty) * ($1.price ?? 0) } } }
let json = """
{"id": 7, "status": "sent", "lines": [{"sku": "A", "quantity": 2, "price": 1.5}, {"sku": "B"}], "meta": {"k": "v"}}
"""
var o = try JSONDecoder().decode(Order.self, from: Data(json.utf8)); print(o.id, o.status, o.total, o.lines.map(\.qty), o.tags as Any, o.meta)
let e = JSONEncoder(); e.outputFormatting = [.sortedKeys, .prettyPrinted]; o.lines.removeFirst(); print(String(decoding: try e.encode(o), as: UTF8.self))
print(try JSONDecoder().decode(Order.self, from: e.encode(o)) == o)
for bad in ["{\"id\": \"x\"}", "{\"id\": 1}", "{\"id\": 1, \"status\": \"lost\", \"lines\": [], \"meta\": {}}", "[1"] {
    do { _ = try JSONDecoder().decode(Order.self, from: Data(bad.utf8)) } catch DecodingError.typeMismatch(let t, let c) { print("type", t, c.codingPath.map(\.stringValue)) } catch DecodingError.keyNotFound(let k, _) { print("missing", k.stringValue) } catch DecodingError.dataCorrupted(let c) { print("corrupt", c.codingPath.map(\.stringValue)) } }
print(Order.Status.allCases.map(\.rawValue), Order.Status(rawValue: "sent") == .shipped)
