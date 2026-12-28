// Inside another value, some library values print with their type's name.
struct Page {
    var lines: Range<Int>
    var marks: Set<Int>
}
let words = ["a", "b", "c"]
let page = Page(lines: 1..<3, marks: [7])
print(page)
print([1..<2, 3..<5], [1...2], 1..<2, 1...2)
let marks: Set<String> = ["x"]
print([marks], marks, ["k": marks])
print([words[1...], words[..<1]], words[1...])
print((0.5..<1.5, 2), [0.5...1.0])
let scalar: Unicode.Scalar = "A"
print([scalar], scalar)
let maybe: Set<Int>? = page.marks
print("\([maybe!])", maybe!, [maybe])
print("\(page.lines) \([page.lines])", String(describing: [page.marks]))
