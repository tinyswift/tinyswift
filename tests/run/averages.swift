// The result of a method in a conversion: its literals are not of the type
// converted to.
let marks = [1, 2, 4]
let words = ["ab", "c"]
print(Double(marks.reduce(0, +)) / Double(marks.count))
print(Double(words.reduce(0) { $0 + $1.count }), Double(marks.reduce(1, *) * 2 + 1))
let mean: Double = Double(marks.reduce(0) { $0 + $1 }) / 2
print(mean, Int([0.5, 2.75].reduce(0, +)), Double((marks.map { $0 * 2 }.max() ?? 0) - 1))
print(Double(7 / 2.0), Double(3), Float(marks.reduce(0, +)))
