// Statics inherited by subclasses: reads, writes, calls, patterns, access from methods.
class Base { static let limit = 3; static var made = 0; static let make: (Int) -> String = { "made \($0)" }; class var kind: String { "base \(limit)" }
    init() { Base.made += 1 }; static func describe() -> String { "\(made)/\(limit)" }; func room() -> Int { type(of: self).limit - Derived.made } }
class Derived: Base { static let extra = limit + 1; override class var kind: String { "derived \(limit) \(made)" }; func more() -> Int { Derived.limit + Self.extra } }
final class Leaf: Derived {}
_ = Base(); let d = Derived(); Derived.made += 10; Leaf.made *= 2
print(Base.made, Leaf.limit, Derived.describe(), Derived.kind, Leaf.make(4), d.more(), d.room(), Leaf.extra)
func bump(_ n: inout Int) { n += 1 }; bump(&Leaf.made); print(Base.made)
switch 3 { case Leaf.limit: print("limit"); default: print("no") }
