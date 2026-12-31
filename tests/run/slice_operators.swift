// `+` and `+=` with array slices.
let xs = [1, 2, 3]
let tail = xs[1...]
let a: ArraySlice<Int> = tail + [5]
let b: [Int] = tail + [5]
let c: [Int] = [5] + tail
let d = [5] + tail
let e = tail + tail
print(a, a.startIndex, b, c, d, e, e.startIndex)

var all = [1]
all += tail
print(all + xs[..<2], xs[..<1] + all)
var part = all[...]
for i in 1...3 {
    part += [i]
    part = part + [i]
}
part += tail
all += part
print(all, part.count)

func sorted(_ a: [Int]) -> [Int] {
    guard let p = a.first else { return [] }
    let rest = a.dropFirst()
    return sorted(rest.filter { $0 < p }) + [p] + sorted(rest.filter { $0 >= p })
}
print(sorted([3, 1, 2]), Array(xs[..<1] + xs[2...]))

struct Log {
    var recent: ArraySlice<Int> = []
    mutating func note(_ x: Int) {
        recent += [x]
        recent = recent.suffix(2)
    }
}
var log = Log()
for i in 1...4 { log.note(i) }
print(log.recent)

func rotated<T>(_ xs: [T], by n: Int) -> [T] {
    Array(xs[n...] + xs[..<n])
}
print(rotated(["a", "b", "c"], by: 1))

// Array literals of other types, as part of what `print` gets.
let ones: Set<Int> = [1]
print(ones == [1], ones == [2])
print(([1, 1] as Set<Int>).count, [ones == [1]], tail + [4])
print((tail + [4]).count)
