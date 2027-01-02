import Foundation

// Ranges and slices in JSON.
struct Window: Codable {
    var half = 1..<4
    var full = 1...2
    var from = 2...
    var below = ..<5
    var upTo = ...6.5
    var items: ArraySlice<Int> = [1, 2]
    var spans: [ClosedRange<Double>] = [0.5...1, 2...3]
}

let encoder = JSONEncoder()
encoder.outputFormatting = .sortedKeys
let data = try encoder.encode(Window())
print(String(decoding: data, as: UTF8.self))
let window = try JSONDecoder().decode(Window.self, from: data)
print(window.half, window.full, window.from.lowerBound, window.below.upperBound, window.upTo.upperBound)
print(window.items, window.spans)

do {
    print(try JSONDecoder().decode(Range<Int>.self, from: Data("[3, 1]".utf8)))
} catch DecodingError.dataCorrupted(let context) {
    print(context.debugDescription)
}
let names = ["all": ["a", "b", "c"].dropFirst()]
print(String(decoding: try encoder.encode(names), as: UTF8.self))
