// Arrays keep their room when asked to.
func cleared<T>(_ xs: [T]) -> [T] {
    var copy = xs
    copy.removeAll(keepingCapacity: true)
    return copy
}
let xs = Array(0..<5000)
print(cleared(xs).capacity == xs.capacity, cleared(xs).isEmpty, xs.count)
var ys: [String] = []
ys.reserveCapacity(100)
print(ys.capacity >= 100, ys.count)
ys.append("a" + String(ys.count))
let shared = ys
ys.reserveCapacity(1000)
ys.append("b")
print(ys, shared, ys.capacity >= 1000)
ys.reserveCapacity(1)
ys.removeAll(keepingCapacity: true)
ys += ["c"]
print(ys, ys.capacity >= 1000)
ys.removeAll()
print(ys.isEmpty, [Int]().capacity)
