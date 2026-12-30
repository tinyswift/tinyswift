// expect-error: 5:12: casting to 'C.Type' is not supported yet, as 'C' has subclasses
class C {}
class D: C {}
let t: Any.Type = D.self
let made = t as? C.Type
print(made == nil)
