// The library's types are in the module Swift.
struct Mine<T> { var x: T }
struct Data { var n = 1 }
func name<T>(_ t: T.Type) -> String {
    let full = String(reflecting: t)
    return full.split(separator: ".").dropFirst().joined(separator: ".") + " " + String(full.hasPrefix("Swift."))
}
print(String(reflecting: Range<Int>.self))
print(String(reflecting: [ClosedRange<Double>].self))
print(String(reflecting: Set<String>.self))
print(String(reflecting: [String: Set<Int>?].self))
print(name(Mine<Range<Int>>.self))
print(name(Data.self))
print([Set<Int>()], [0..<3])
