import Foundation
struct Three: Sequence { let n: Int; func makeIterator() -> AnyIterator<Int> { var i = 0; let n = n; return AnyIterator { i += 1; return i <= 3 ? i * n : nil } } }
let xs = [Three(n: 1), Three(n: 5)]
print(xs.flatMap { $0 })
print(xs.map { $0.reduce(0, +) })
print([1, 2].flatMap { Three(n: $0) }, ["ab", "c"].flatMap { $0 }, [1, 2].flatMap { 0..<$0 }, [Set([4])].flatMap { $0 })
print(xs.joined().map { $0 })
print([0..<2, 5..<7].joined().map { $0 }, [["a"], ["b"]].joined().count, [["a"], ["b"]].joined(separator: ["-"]).map { $0 })
print([1, 2].flatMap { 0..<$0 }, ["ab", "c"].flatMap { $0 }, [Set([4])].flatMap { $0 })
print([1, 2].flatMap { n in stride(from: 0, to: n, by: 1) }, [[1: 2]].flatMap { $0 }.count)
print(["a b", "c"].flatMap { $0.split(separator: " ") }, [1, 2].flatMap { Array(repeating: $0, count: $0) })
let ages: KeyValuePairs = ["Ann": 30, "Bob": 25]
print(ages.map(\.key), ages[1].value, ages.count)
let n: IntegerLiteralType = 3
let s: StringLiteralType = "s"
print(n, s, FloatLiteralType(2), BooleanLiteralType(true), TimeInterval(5))
