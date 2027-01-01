// Literals in arrays that are searched take the type of what is looked for.
let text = Array("x<y")
print(["<", ">"].contains(text[1]), text.count > 1 && ["a", "b"].contains(text[0]))
for c in "a+b-c" where !["+", "-"].contains(c) { print(c, terminator: " ") }
print()
let half: Double = 0.5
let small: UInt8 = 7
print([0, 1].contains(half), [0, 0.5].firstIndex(of: half)!, [5, 6, 7].lastIndex(of: small)!)
let name = "swift"
print(["rust", "go", "swift"].firstIndex(of: name)!, [1, 2, 3].contains(name.count))

// Numbers that are written take the type of the others.
struct Pair<T> {
    var a: T
    var b: T
}
print(Pair(a: 1, b: 2.5), Pair(a: half, b: 2), Pair(a: 3, b: small), Pair(a: 1, b: 2))

// Ranges of them, too.
let some: Set<UInt8> = Set(0..<5)
print(some.count, Set<UInt8>(1...2).contains(2), Set<Int32>(0..<3).count)
var bytes: [UInt8] = [9]
bytes += 1...2
bytes.append(contentsOf: 0..<2)
print(bytes)
