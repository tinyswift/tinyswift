let v: Any = [1, 2, 3]
let w: Any = ["a": 1, "b": 2]
let x: Any = [1, "a"] as [Any]
print((v as? [Any])?.count as Any, (x as? [Any])?.count as Any, (w as? [String: Any])?.count as Any, (w as? [Any]) == nil)
print((v as! [Any])[1], v is [Any], w is [String: Any])
func walk(_ a: Any) -> Int { if let l = a as? [Any] { return l.map(walk).reduce(0, +) }; if let d = a as? [String: Any] { return d.values.map(walk).reduce(0, +) }; return a as? Int ?? 0 }
print(walk(["x": [1, 2], "y": ["z": 4]] as [String: Any]))
let mixed: Any = [1, "a", 2.5] as [Any]
print((mixed as? [Int]) == nil, (x as? [Int])?.count as Any)
let nums: Any = [1, 2] as [Any]
print((nums as? [Int])!, (nums as! [Int]).reduce(0, +))
let none: Any = [Int]()
print((none as? [String])!.isEmpty, none is [String])
class Animal { let n: String; init(_ n: String) { self.n = n } }
final class Dog: Animal {}
let pets: Any = [Animal("a"), Dog("d")]
let dogs: Any = [Dog("x"), Dog("y")]
print((pets as? [Dog]) == nil, (dogs as? [Animal])!.map(\.n), dogs is [Dog])
let nested: Any = ["k": [1, 2], "l": [3]]
let m = nested as? [String: [Any]]
print(m!["k"]!.count, m!.values.reduce(0) { $0 + $1.count })
print((nested as? [String: [Int]])!["l"]!, (nested as? [Int: Any]) == nil)
switch nested {
case let a as [Any]: print("array", a.count)
case let d as [String: Any]: print("dictionary", d.count)
default: print("other")
}
func kind(_ v: Any) -> String {
    switch v {
    case let s as String: return "string \(s)"
    case let n as Int: return "int \(n)"
    case let l as [Any]: return "[" + l.map(kind).joined(separator: ", ") + "]"
    case is [String: Any]: return "object"
    default: return "?"
    }
}
print(kind([1, "b", ["c", "d"], ["e": 1]] as [Any]))
if case let l as [Any] = nums { print(l.count) }
