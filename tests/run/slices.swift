let a = [10, 20, 30, 40, 50]
print(Array(a[1..<3]), Array(a[1...3]), Array(a[2...]), Array(a[..<2]), Array(a[...1]))
print(a[1..<4].count, a[0..<0].isEmpty, a[3...].first ?? -1, a[..<3].last ?? -1)
var total = 0
for x in a[1...] {
    total += x
}
print(total, a[2...].reduce(0) { $0 + $1 }, a[1..<3].map { $0 * 2 }, a[1...].contains(50))
let chars: [Character] = Array("hello, world")
print(String(chars[7...]), String(chars[..<5]))
let words = ["a", "b", "c", "d"]
print(words[1...2].joined(separator: "-"))
for (i, w) in words[2...].enumerated() {
    print(i, w)
}
let i = 2
print(Array(a[i..<a.count]), a[(i - 1)...(i + 1)].max() ?? 0)
