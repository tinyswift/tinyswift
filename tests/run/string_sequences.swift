let word = "tinyswift"
print(word.map { $0.uppercased() }, word.filter { $0 != "i" }, word.sorted().first!)
for (i, c) in "abc".enumerated() {
    print(i, c, terminator: " ")
}
print()
print(word.contains(where: { $0 == "w" }), word.allSatisfy { $0.isLetter }, word.contains("swift"))
print("a1b22c".compactMap { $0.wholeNumberValue }, word.max()!, word.reduce(0) { n, _ in n + 1 })
let adder = { (x: Int) in { (y: Int) in x + y } }
print(adder(2)(3))
func counter(from start: Int) -> () -> Int {
    { start * 10 }
}
print(counter(from: 4)())
