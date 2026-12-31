// Enums whose raw values are other than `Int` and `String`.
import Foundation

enum Kind: UInt8, CaseIterable, Codable {
    case none, tcp = 6, udp = 17, other
    var name: String { "\(self):\(rawValue)" }
}
enum Level: Double, Comparable {
    case low = 0.5
    case high = 1.5, top = 3
    static func < (a: Level, b: Level) -> Bool { a.rawValue < b.rawValue }
}
enum Key: Character {
    case up = "k", down = "j"
    case `default` = "x"
}
enum Offset: Int32 { case back = -2, near, here, on }
enum Mask: UInt64 { case all = 0xFFFF_FFFF_FFFF_FFFF, one = 1 }
enum Answer: Bool { case yes = true, no = false }
struct Tag: ExpressibleByStringLiteral, Equatable {
    let text: String
    init(stringLiteral value: String) { text = "<\(value)>" }
}
enum Mark: Tag {
    case bold = "b"
    case italic
}
struct Packet {
    enum Flag: UInt16 { case syn = 2, ack = 16 }
    let flag: Flag
}
func raw<T: RawRepresentable>(_ x: T) -> T.RawValue { x.rawValue }

func run() throws {
    print(Kind.allCases.map { $0.name })
    print(Kind(rawValue: 6) == .tcp, Kind(rawValue: 7) == nil, Kind(rawValue: 18).map { "\($0)" } ?? "none")
    print(Level.low < .top, Level(rawValue: 3.0) == .top, Level.high.rawValue)
    for c in "jkxq" {
        switch Key(rawValue: c) {
        case .up?: print("up")
        case .down?: print("down")
        case .default?: print("default", Key.default.rawValue)
        case nil: print("no key", c)
        }
    }
    print(Offset.back.rawValue, Offset.near.rawValue, Offset.here.rawValue, Offset.on.rawValue)
    print(Mask.all.rawValue, Mask(rawValue: 1) == .one)
    print(Answer(rawValue: 2 > 1) == .yes, Answer.no.rawValue)
    print(Mark.bold.rawValue.text, Mark.italic.rawValue.text, Mark(rawValue: "italic") == .italic)
    print(raw(Packet(flag: .ack).flag), raw(Kind.udp), Set([Kind.udp, .tcp, .udp]).count)
    let data = try JSONEncoder().encode([Kind.udp, .none])
    print(String(decoding: data, as: UTF8.self), try JSONDecoder().decode([Kind].self, from: data))
    let sum = Kind.allCases.reduce(0) { $0 + Int($1.rawValue) }
    print(sum)
}
try run()
