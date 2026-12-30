// expect-error: 13:3: member 'put' cannot be used on value of type 'any Box'; consider using a generic constraint instead
protocol Box {
    associatedtype Item
    func get() -> Item
    func put(_ x: Item)
}
struct IntBox: Box {
    func get() -> Int { 1 }
    func put(_ x: Int) {}
}
let b: any Box = IntBox()
print(b.get())
b.put(1)
