// `A & B` with spaces around `&`, in types and generic constraints.
protocol Named {
    var name: String { get }
}

protocol Sized {
    func size() -> Int
}

struct Box: Named, Sized, CustomStringConvertible {
    var name: String
    var description: String { "Box(\(name))" }
    func size() -> Int { name.count }
}

let items: [any Named & Sized] = [Box(name: "a"), Box(name: "bcd")]
for item in items {
    print(item.name, item.size())
}

func describe<T: Named & CustomStringConvertible>(_ x: T) -> String {
    return "\(x.name): \(x)"
}

print(describe(Box(name: "z")))
let one: any Named & Sized = Box(name: "xy")
print(one.size())
