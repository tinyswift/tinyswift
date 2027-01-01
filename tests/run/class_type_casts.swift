// Casts to `C.Type` of a class with subclasses.
class C { class var name: String { "C" } }
class D: C { override class var name: String { "D" } }
class E {}
let types: [Any.Type] = [D.self, C.self, E.self, Int.self]
print(types.map { ($0 as? C.Type)?.name ?? "-" }, types.map { $0 is C.Type }, types.map { $0 is D.Type })
let t: Any.Type = D.self
print((t as! C.Type).name, t as? C.Type == nil, t as? D.Type == nil)
