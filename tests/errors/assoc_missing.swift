// expect-error: 12:8: type 'Empty' does not conform to protocol 'Box'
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
struct Empty: Box {
}
