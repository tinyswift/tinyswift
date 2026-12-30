// `Codable` written by hand, and what goes wrong.
import Foundation
protocol Model: Codable { var id: Int { get } }
struct Point: Codable, Hashable { var x = 0.0, y = 0.0 }
struct Shape: Model {
    let id: Int
    var points: [Point]
    var tag: Tag?
    var meta: [String: Int?] = [:]
    var set: Set<Int> = []
    var byID: [Int: String] = [:]
    enum Tag: String, Codable { case big, small }
}
struct Custom: Codable {
    var first: String
    var last: String
    var age: Int
    private enum CodingKeys: String, CodingKey { case name, age, extra }
    enum NameKeys: String, CodingKey { case first, last }
    init(first: String, last: String, age: Int) { self.first = first; self.last = last; self.age = age }
    init(from decoder: Decoder) throws {
        let c = try decoder.container(keyedBy: CodingKeys.self)
        let n = try c.nestedContainer(keyedBy: NameKeys.self, forKey: .name)
        first = try n.decode(String.self, forKey: .first)
        last = try n.decode(String.self, forKey: .last)
        age = try c.decodeIfPresent(Int.self, forKey: .age) ?? 18
        if c.contains(.extra) {
            var list = try c.nestedUnkeyedContainer(forKey: .extra)
            while !list.isAtEnd { let i = try list.decode(Int.self); age += i }
        }
    }
    func encode(to encoder: Encoder) throws {
        var c = encoder.container(keyedBy: CodingKeys.self)
        var n = c.nestedContainer(keyedBy: NameKeys.self, forKey: .name)
        try n.encode(first, forKey: .first)
        try n.encode(last, forKey: .last)
        try c.encode(age, forKey: .age)
        var list = c.nestedUnkeyedContainer(forKey: .extra)
        try list.encode(1)
        try list.encode(contentsOf: [2, 3])
    }
}
class Animal: Codable {
    var name: String
    init(name: String) { self.name = name }
    enum CodingKeys: String, CodingKey { case name = "animal_name" }
}
class Dog: Animal {
    var breed: String
    init(name: String, breed: String) { self.breed = breed; super.init(name: name) }
    enum DogKeys: String, CodingKey { case breed }
    required init(from decoder: Decoder) throws {
        let c = try decoder.container(keyedBy: DogKeys.self)
        breed = try c.decode(String.self, forKey: .breed)
        try super.init(from: decoder)
    }
    override func encode(to encoder: Encoder) throws {
        try super.encode(to: encoder)
        var c = encoder.container(keyedBy: DogKeys.self)
        try c.encode(breed, forKey: .breed)
    }
}
struct Wrapper: Codable, Equatable, ExpressibleByIntegerLiteral {
    var value: Int
    init(integerLiteral v: Int) { value = v }
    init(from d: Decoder) throws { value = try d.singleValueContainer().decode(Int.self) }
    func encode(to e: Encoder) throws { var c = e.singleValueContainer(); try c.encode(value) }
}
struct DynamicKey: CodingKey {
    var stringValue: String
    var intValue: Int?
    init?(stringValue: String) { self.stringValue = stringValue }
    init?(intValue: Int) { stringValue = "\(intValue)"; self.intValue = intValue }
}
struct Bag: Codable {
    var items: [String: Int]
    init(from d: Decoder) throws {
        let c = try d.container(keyedBy: DynamicKey.self)
        items = [:]
        for k in c.allKeys { items[k.stringValue] = try c.decode(Int.self, forKey: k) }
    }
}
let enc = JSONEncoder(); enc.outputFormatting = [.sortedKeys, .prettyPrinted]
func text<T: Encodable>(_ v: T) throws -> String { return String(data: try enc.encode(v), encoding: .utf8)! }
func read<T: Decodable>(_ t: T.Type, _ s: String) throws -> T { return try JSONDecoder().decode(t, from: s.data(using: .utf8)!) }
let s = Shape(id: 1, points: [Point(), Point(x: 1.25, y: -2)], tag: .big, meta: ["a": nil, "b": 2], set: [3], byID: [5: "five"])
print(try text(s))
let back = try read(Shape.self, try text(s))
print(back.id, back.points == s.points, back.tag == .big, back.meta.count, back.set, back.byID)
print(try text(Custom(first: "A", last: "B", age: 3)))
print(try read(Custom.self, "{\"name\":{\"first\":\"x\",\"last\":\"y\"},\"extra\":[1,2]}"))
let dog = try read(Dog.self, "{\"animal_name\":\"Rex\",\"breed\":\"Lab\"}")
print(dog.name, dog.breed, try text(dog))
print(try text([1, 2] as [Wrapper]), try read([Wrapper].self, "[4]")[0])
let bag = try read(Bag.self, "{\"q\": 1, \"r\": 2}")
print(bag.items.sorted { $0.key < $1.key })
let e2 = JSONEncoder(); e2.keyEncodingStrategy = .convertToSnakeCase; e2.outputFormatting = .sortedKeys
struct Sn: Codable, Equatable { var firstName: String; var myURLValue: Int }
let sn = Sn(firstName: "a", myURLValue: 2)
print(String(data: try e2.encode(["k": sn]), encoding: .utf8)!)
let d2 = JSONDecoder(); d2.keyDecodingStrategy = .convertFromSnakeCase
print(try d2.decode(Sn.self, from: Data("{\"first_name\":\"z\",\"myURLValue\":1}".utf8)))
func fails<T: Decodable>(_ t: T.Type, _ s: String) {
    do { _ = try read(t, s); print("no error") }
    catch let DecodingError.keyNotFound(key, context) { print("missing", key.stringValue, context.codingPath.map { $0.stringValue }) }
    catch let DecodingError.typeMismatch(type, context) { print("mismatch", type, context.codingPath.map(\.stringValue), context.debugDescription) }
    catch let DecodingError.valueNotFound(type, context) { print("null", type, context.debugDescription) }
    catch DecodingError.dataCorrupted(let context) { print("corrupted", context.debugDescription) }
    catch { print("other", error) }
}
fails(Shape.self, "{\"id\": 1}")
fails(Shape.self, "{\"id\": \"1\"}")
fails([Shape].self, "[{\"id\": 1, \"points\": [{\"x\": 1, \"y\": true}]}]")
fails(Shape.self, "{\"id\": null}")
fails(Shape.self, "{\"id\": ")
fails(Shape.Tag.self, "\"huge\"")
fails(Shape.self, "[]")
print(try text("top"), try text(5), try text([Double]()), try text([1.0, 2.5, 1e100]))
do { print(try text(Double.nan)) } catch EncodingError.invalidValue(let v, let c) { print(v, c.debugDescription) }
let any: any Encodable = Point()
print(try text(any))
