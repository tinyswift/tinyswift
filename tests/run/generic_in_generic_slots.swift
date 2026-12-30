// Extensions, aliases and static functions of generic types in generic types.
struct Cache<Key: Hashable, Value> {
    struct Slot<Extra> where Extra: Equatable {
        let key: Key; let value: Value; let extra: Extra
        static func make(_ k: Key, _ v: Value, _ e: Extra) -> Slot<Extra> { return Slot<Extra>(key: k, value: v, extra: e) }
        func same(_ o: Slot<Extra>) -> Bool { return extra == o.extra && key == o.key }
    }
    typealias IntSlot = Slot<Int>
    var slots: [Slot<Int>]
    init() { slots = [] }
    mutating func put(_ k: Key, _ v: Value) { slots.append(.make(k, v, slots.count)) }
    subscript(_ k: Key) -> IntSlot? { return slots.first { $0.key == k } }
}
extension Cache.Slot where Extra == Int { var next: Int { return extra + 1 } }
extension Cache.Slot: CustomStringConvertible { var description: String { return "<\(key):\(value):\(extra)>" } }
var c = Cache<String, Double>()
c.put("a", 1.5); c.put("b", 2)
print(c["b"]!, c["b"]!.next, c["z"] == nil, c.slots[0].same(c.slots[0]))
let one: Cache<Int, Int>.IntSlot = .make(1, 2, 3)
print(one, [one, one].map { $0.next })
enum Either<L> { enum Or<R> { case l(L), r(R) }
    static func pick<R>(_ b: Bool, _ l: L, _ r: R) -> Or<R> { return b ? .l(l) : .r(r) } }
switch Either<Int>.pick(false, 1, "r") { case .l(let l): print("l", l); case .r(let r): print("r", r) }
var dict: [String: Either<Int>.Or<String>] = [:]
dict["x"] = .l(4)
if case .l(let n)? = dict["x"] { print(n) }
struct Flat { struct Mid<A> { struct Leaf { var a: A }; struct Low<B> { var leaf: Leaf; var b: B } } }
let low = Flat.Mid<Int>.Low<Bool>(leaf: Flat.Mid<Int>.Leaf(a: 3), b: false)
print(low.leaf.a, low.b, type(of: low), type(of: low.leaf))
