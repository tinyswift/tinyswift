// expect-error: 12:12: 'any Box' is not supported yet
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
let b: any Box = IntBox()
