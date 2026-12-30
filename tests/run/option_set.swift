struct Access: OptionSet {
    let rawValue: UInt8
    static let read = Access(rawValue: 1)
    static let write = Access(rawValue: 1 << 1)
    static let run = Access(rawValue: 1 << 2)
    static let all: Access = [.read, .write, .run]
}
var a: Access = [.read, .write]
print(a.contains(.read), a.contains(.run), a.rawValue, a.isEmpty)
a.insert(.run)
print(a == .all, a.isSuperset(of: [.run]))
a.remove(.read)
print(a.rawValue, a.union(.read) == .all, a.subtracting(.run).rawValue)
let none: Access = []
print(none.isEmpty, none.rawValue, a.isDisjoint(with: none))
let r = a.insert(.write)
print(r.inserted, r.memberAfterInsert.rawValue)
func f(_ x: Access = []) -> Int {
    Int(x.rawValue)
}
print(f(), f([.write]), f(.run))
if let gone = a.remove(.write) { print(gone.rawValue) }
print(a.update(with: .write) == nil)
a = []
print(a.isEmpty, a != [.read])
a = .write
switch a {
case .read: print("r")
case [.write]: print("w")
default: print("?") }
struct Bits: OptionSet, Hashable {
    let rawValue: Int
    static let a = Bits(rawValue: 1), b = Bits(rawValue: 2)
}
let s: Set<Bits> = [.a, [.a, .b]]
print(s.contains(.a), s.contains(.b), s.contains([.b, .a]))
print(Bits.a.union(.b).rawValue, Bits([.a]).rawValue, Bits.a.isStrictSubset(of: [.a, .b]))
func has<T: OptionSet>(_ x: T, _ y: T.Element) -> Bool {
    x.contains(y)
}
print(has(Bits.a, .a), has([.b] as Bits, .a))
let ds: [Bits] = [.a, [], [.a, .b]]
for d in ds { print(d.rawValue, d.isEmpty) }
var q: Bits = .a
q.formUnion(.b)
q.formSymmetricDifference(.a)
print(q.rawValue)
q.formIntersection([])
print(q == [])
