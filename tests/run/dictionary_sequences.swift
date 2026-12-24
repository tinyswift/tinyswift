// A dictionary is a sequence of `(key:, value:)` pairs: `sorted(by:)`,
// `map`, `reduce` and the rest work on them (in no particular order, so
// these results are sorted or order-independent).

let stock = ["pears": 4, "apples": 10, "figs": 0]
for (name, count) in stock.sorted(by: { $0.key < $1.key }) {
    print(name, count)
}
let byCount = stock.sorted { $0.value > $1.value }
print(byCount.map { $0.key })
print(stock.map { $0.value }.sorted(), stock.reduce(0) { $0 + $1.value })
print(stock.contains { $0.value == 0 }, stock.allSatisfy { $0.value >= 0 })
print(stock.first { $0.key == "figs" }?.value ?? -1)
print(stock.min(by: { $0.value < $1.value })!.key, stock.max(by: { $0.value < $1.value })!.key)
print(stock.compactMap { $0.value > 0 ? $0.key.count : nil }.sorted())
var total = 0
stock.forEach { total += $0.value }
print(total)
print([3, 1, 2].min(by: { $0 < $1 })!, ["bb", "a", "cc"].max { $0.count < $1.count }!)
