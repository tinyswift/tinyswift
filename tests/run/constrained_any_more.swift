// Several associated types, protocols that say what one is, aliases, and
// loops over an `any Collection<Int>`.
protocol Source<Item, Failure> { associatedtype Item; associatedtype Failure: Error; func next() throws -> Item? }
enum Bad: Error { case x }
final class Counter: Source { typealias Failure = Bad; var n = 0; func next() -> Int? { n += 1; return n > 3 ? nil : n } }
protocol IntSource: Source where Item == Int {}
final class Two: IntSource { typealias Failure = Bad; func next() -> Int? { 2 } }
func drain(_ s: any Source<Int, Bad>) -> [Int] {
    var out: [Int] = []
    while let x = try? s.next(), out.count < 5 { out.append(x) }
    return out
}
print(drain(Counter()), drain(Two()))
let i: any IntSource = Two()
let j: any Source<Int, Bad> = Two()
print(drain(j), try! i.next()! + 1)
func make<T>(_ x: T) -> any Holder<T> { Held(value: x) }
protocol Holder<Value> { associatedtype Value; var value: Value { get set } }
struct Held<Value>: Holder { var value: Value }
var h = make("a")
h.value += "b"
print(h.value, h)
var o: (any Holder<Int>)? = nil
print(o?.value ?? 0)
o = Held(value: 4)
print(o?.value ?? 0)
let c: any Collection<Int> = [1, 2, 3][0...]
print(c.count, c.first ?? 0, c.isEmpty)
let fs: [String: any Holder<[Int]>] = ["k": Held(value: [1, 2])]
print(fs["k"]!.value.count)
typealias Ints = Holder<Int>
let z: any Ints = Held(value: 8)
print(z.value)
var t = 0.5
for v in c { t += Double(v) }
print(t, Array(c))
print(c.map { $0 * 2 }, c.reduce(0, +), c.contains(2), c.sorted().count)
