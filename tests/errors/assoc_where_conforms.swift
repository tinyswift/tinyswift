// expect-error: 19:7: global function 'eq' requires that 'Plain' conform to 'Equatable'
protocol Box {
    associatedtype Item
    func get() -> Item
}
struct IntBox: Box {
    func get() -> Int { 1 }
}
struct StrBox: Box {
    func get() -> String { "s" }
}
struct Plain {}
struct PBox: Box {
    func get() -> Plain { Plain() }
}
func eq<A: Box>(_ a: A) -> Bool where A.Item: Equatable {
    return a.get() == a.get()
}
print(eq(PBox()))
