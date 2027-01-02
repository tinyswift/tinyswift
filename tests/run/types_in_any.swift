// Types in `Any`, and the types of those.
let values: [Any] = [1, "a", [2.5]]
for value in values {
    let kind = type(of: value)
    let held: Any = kind
    print(kind, held, held is Int.Type, kind == String.self)
}

func name(_ x: Any) -> String { "\(type(of: x))" }
print(values.map(name), name(Int.self))

let mirror = Mirror(reflecting: values)
print(mirror.children.map { Mirror(reflecting: $0.value).subjectType }, mirror.subjectType)
