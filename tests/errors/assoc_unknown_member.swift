// expect-error: 12:27: 'Thing' is not a member type of type 'A'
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
func f<A: Box>(_ a: A) -> A.Thing {
    return a.get()
}
