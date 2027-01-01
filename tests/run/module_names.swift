// Names with the module that they come from, where the program has the same
// names itself.
import Foundation
struct Reading {
    var values = [3, 1, 2]
    func max() -> Int { Swift.max(values[0], values[1]) }
    func min() -> Int { return Swift.min(values[0], values[1], values[2]) }
    func print(_ x: Int) { Swift.print("value", x, separator: ": ") }
}
extension Double {
    func sqrt() -> Double { Foundation.sqrt(self) }
    func floor() -> Double { Foundation.floor(self) }
}
let r = Reading()
print(r.max(), r.min(), 16.0.sqrt(), 2.5.floor())
r.print(4)
let when: Foundation.Date = Foundation.Date(timeIntervalSince1970: 60)
print("after \(Foundation.floor(when.timeIntervalSince1970 / 7)) at \(Swift.max(1, 2))")

// Protocols that only actors conform to.
protocol Store: Actor {
    associatedtype Item
    func put(_ item: Item, for key: String)
    func get(_ key: String) -> Item?
    var count: Int { get }
}
actor Memory: Store {
    private var items: [String: Int] = [:]
    func put(_ item: Int, for key: String) { items[key] = item }
    func get(_ key: String) -> Int? { items[key] }
    var count: Int { items.count }
}
func fill<S: Store>(_ s: S) async -> Int where S.Item == Int {
    await s.put(1, for: "a")
    await s.put(2, for: "b")
    return await s.count
}
let m = Memory()
print(await fill(m), await m.get("b") ?? 0)
let any: any Store = m
print(await any.count)
