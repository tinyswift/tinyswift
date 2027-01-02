// Pointers are `Hashable` and `Comparable`.

func same<T: Equatable>(_ a: T, _ b: T) -> Bool {
    return a == b
}

let p = UnsafeMutablePointer<Int>.allocate(capacity: 4)
let reading: UnsafePointer<Int>? = UnsafePointer(p)
print(same(p, p), same(p, p + 1), same(reading, nil))
var seen: Set<UnsafeMutablePointer<Int>> = [p]
seen.insert(p)
seen.insert(p + 2)
print(seen.count, seen.contains(p + 2), seen.contains(p + 3))
var names: [UnsafeRawPointer: String] = [UnsafeRawPointer(p): "first"]
names[UnsafeRawPointer(p + 1)] = "second"
print(names[UnsafeRawPointer(p)] ?? "", names.count)
print(p < p + 1, [p + 2, p, p + 1].min()! == p, [p + 2, p, p + 1].sorted().map { $0 - p })
print(UInt(bitPattern: p + 1) - UInt(bitPattern: p))
p.deallocate()
