// expect-error: 15:7: global function 'same' requires the types 'Int' and 'String' be equivalent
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
func same<A: Box, B: Box>(_ a: A, _ b: B) -> Bool where A.Item == B.Item {
    return true
}
print(same(IntBox(), StrBox()))
