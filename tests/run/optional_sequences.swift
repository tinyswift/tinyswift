// Methods of sequences that an optional holds.
let s: Set<Int>? = [3, 1]
let d: [String: Int]? = ["a": 1]
let a: [Int]? = [3, 1]
let r: Range<Int>? = 0..<3
print(a?.sorted() ?? [], a?.map { $0 + 1 } ?? [])
print(r?.map { $0 + 1 } ?? [], r?.contains(2) ?? false)
print(d?.map { $0.key } ?? [], d?.count ?? 0, d?.keys.sorted() ?? [])
print(s?.contains(3) ?? false, s?.count ?? 0)
print(s?.sorted() ?? [])
print(s?.map { $0 + 1 }.sorted() ?? [], s?.filter { $0 > 1 }.count ?? 0, s?.min() ?? 0)
print(d?.sorted { $0.key < $1.key }.count ?? 0, d?.filter { $0.value > 0 } ?? [:], d?.mapValues { $0 * 2 } ?? [:])
