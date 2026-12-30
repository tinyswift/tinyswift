struct Named: RawRepresentable, Hashable {
    var rawValue: Int
    var note = ""
    init(rawValue: Int) { self.rawValue = rawValue }
}
var a = Named(rawValue: 1)
a.note = "x"
print(a == Named(rawValue: 1), a.hashValue == Named(rawValue: 1).hashValue, Set([a, Named(rawValue: 1)]).count)
enum Level: RawRepresentable, Equatable {
    case low, other(Int)
    init(rawValue: Int) { self = rawValue == 0 ? .low : .other(rawValue) }
    var rawValue: Int {
        switch self {
        case .low: return 0
        case .other(let n): return n
        }
    }
}
print(Level.low == .other(0), Level.low == .other(1), [Level.low] == [.other(0)])
struct Parity: RawRepresentable, Hashable {
    let n: Int
    init(rawValue: Bool) { n = rawValue ? 1 : 0 }
    init(_ n: Int) { self.n = n }
    var rawValue: Bool { n % 2 == 1 }
}
print(Parity(3) == Parity(5), Parity(3) == Parity(4), Set([Parity(3), Parity(5), Parity(2)]).count)
var d = [Parity(3): "odd"]
print(d[Parity(7)] ?? "none")
struct Custom: RawRepresentable, Hashable {
    let rawValue: Int
    init(rawValue: Int) { self.rawValue = rawValue }
    func hash(into hasher: inout Hasher) { hasher.combine(23) }
}
print(Custom(rawValue: 4).hashValue == 23.hashValue)
