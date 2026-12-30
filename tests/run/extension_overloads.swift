// Overloads that a protocol's extension gives.
protocol P { associatedtype Item; var it: Item { get } }
extension P {
    func f(_ x: Int) -> String { return "Int" }
    func f(_ x: String) -> String { return "String" }
    func f(_ x: Item) -> String { return "Item" }
    func g(_ x: [Int]) -> Int { return 1 }
}
struct S2: P { var it: Int { return 9 } }
print(S2().f("z"))
struct S: P { var it: Bool { return true }; func g(_ x: [String]) -> Int { return 2 } }
print(S().f(1), S().f("a"), S().f(true))
print(S().g([1]), S().g(["a"]))
func q<T: P>(_ t: T) -> String { return t.f(1) + t.f("b") + t.f(t.it) }
print(q(S()))
