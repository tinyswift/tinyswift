// The start value of `reduce`, `filter` that gives an array, and closures
// given to initializers of generic types.

import Foundation

struct Item {
    var price: Double
    var weight: Float
    var cost: Decimal
    var count: UInt8
    var worth: Money
}

struct Money: AdditiveArithmetic, CustomStringConvertible {
    var cents: Int
    static let zero = Money(cents: 0)
    var description: String { "\(cents)c" }
    static func + (a: Money, b: Money) -> Money { Money(cents: a.cents + b.cents) }
    static func - (a: Money, b: Money) -> Money { Money(cents: a.cents - b.cents) }
}

let items = [
    Item(price: 1.5, weight: 0.25, cost: 2, count: 200, worth: Money(cents: 5)),
    Item(price: 2.5, weight: 0.5, cost: 3, count: 50, worth: Money(cents: 7)),
]
print(items.reduce(0) { $0 + $1.price })
print(items.reduce(1) { $0 * $1.weight })
print(items.reduce(0) { $0 + $1.cost })
print(items.reduce(0) { $0 + $1.count })
print(items.reduce(.zero) { $0 + $1.worth })
print(items.reduce(0.5) { sum, item in sum + item.weight })
print(items.reduce(0) { max($0, $1.price) })
print(items.reduce(0) { $0 + Int($1.count) })
print(items.reduce(0) { sum, _ in sum + 1 })
let cost: Decimal = items.reduce(0) { $0 + $1.cost }
let price = items.map(\.price).reduce(0, +)
print(cost, price)

// Where an array is wanted, `filter` gives one.
let letters: [Character] = "abc".filter { $0 != "b" }
let rest: [Character] = "abcd".dropFirst().filter { $0 != "c" }
let numbers: [Int] = Set([1, 2]).filter { $0 > 1 }
let pairs: [(key: String, value: Int)] = ["a": 1, "b": 2].filter { $0.value > 1 }
print(letters, rest, numbers, pairs[0].key, pairs.count)
print("abc".filter { $0 != "b" }, Set([1, 2]).filter { $0 > 1 })

extension Sequence where Element: Hashable {
    var uniqued: [Element] {
        var seen = Set<Element>()
        return filter { seen.insert($0).inserted }
    }
}
print("banana".uniqued, "banana".dropFirst().uniqued, [3, 1, 3].uniqued, Set([4]).uniqued)

struct Matrix<Element: Numeric> {
    let columns: Int
    let cells: [Element]

    init(_ rows: Int, _ columns: Int, _ cell: (Int, Int) -> Element) {
        self.columns = columns
        cells = (0..<rows * columns).map { cell($0 / columns, $0 % columns) }
    }

    static func * (a: Matrix, b: Matrix) -> Matrix {
        let rows = a.cells.count / a.columns
        return Matrix(rows, b.columns) { row, column in
            (0..<a.columns).reduce(0) { $0 + a.cells[row * a.columns + $1] * b.cells[$1 * b.columns + column] }
        }
    }
}
let m = Matrix(2, 3) { $0 + $1 }
print(m.cells)
print((m * Matrix(3, 2) { $0 * $1 }).cells)
print((Matrix(1, 2) { row, column in Double(column) + 0.5 } * Matrix(2, 1) { row, column in 2.0 }).cells)

struct Lazy<Input, Output> {
    let input: Input
    let make: (Input) -> Output

    init(_ make: @escaping (Input) -> Output, on input: Input) {
        self.input = input
        self.make = make
    }

    var value: Output { make(input) }
}
print(Lazy({ "<\($0)>" }, on: 3).value, Lazy({ $0.count }, on: "four").value)
