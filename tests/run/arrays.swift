// Arrays: literals, copy-on-write value semantics, subscripts, iteration.

var numbers = [3, 1, 4, 1, 5]
print(numbers, numbers.count, numbers.isEmpty)
numbers.append(9)
numbers += [2, 6]
print(numbers)
print(numbers.first ?? -1, numbers.last ?? -1, numbers[2])

// Copies are independent (the buffer is shared until one side changes).
var copy = numbers
copy[0] = 100
print(numbers[0], copy[0])

func bumped(_ xs: [Int]) -> [Int] {
    var ys = xs
    for i in ys.indices {
        ys[i] += 1
    }
    return ys
}
print(bumped(numbers), numbers)

// Empty arrays need a type.
var words: [String] = []
let none = [Int]()
print(words, none, words.first ?? "none", none.isEmpty)
words.append("swift")
words.insert("tiny", at: 0)
words.append(contentsOf: ["is", "small"])
print(words, words.joined(separator: " "), words.joined())
print(words.remove(at: 2), words)

// Sorting, searching, extremes.
let sorted = numbers.sorted()
let reversed: [Int] = sorted.reversed()
print(sorted, reversed)
print(numbers.contains(4), numbers.contains(42))
print(numbers.firstIndex(of: 5) ?? -1, numbers.firstIndex(of: 7) ?? -1)
print(numbers.min() ?? 0, numbers.max() ?? 0, none.max() ?? 0)
var names = ["Linus", "Ada", "Grace"]
names.sort()
print(names, names.sorted() == names)
names.swapAt(0, 2)
print(names)

// Removing.
var stack = [1, 2, 3]
print(stack.removeLast(), stack.removeFirst(), stack)
print(stack.popLast() ?? 0, stack.popLast() ?? 0, stack)
stack = [7, 8]
stack.removeAll()
print(stack, stack.count)

// Iteration.
for (i, name) in names.enumerated() {
    print(i, name)
}
for pair in ["x", "y"].enumerated() {
    print(pair.offset, pair.element, pair)
}
var total = 0
for n in numbers where n % 2 == 1 {
    total += n
}
print("odd total:", total)

// Mutating the array inside the loop changes the variable, not the iteration.
var growing = [1, 2, 3]
for x in growing {
    growing.append(x * 10)
}
print(growing)

// Nested arrays and in-place element updates.
var grid = [[Int]](repeating: [0, 0, 0], count: 3)
for r in 0..<3 {
    grid[r][r] = 1
}
grid[2].append(7)
print(grid, grid[2].count)
let matrix = [[1, 2], [3, 4]]
print(matrix == [[1, 2], [3, 4]], matrix != [[1, 2]])

// Arrays of other values.
let doubles = [1, 2.5, -3]
let maybe: [Int?] = [1, nil, 3]
let pairs = [(1, "one"), (2, "two")]
print(doubles, maybe, pairs)
print(Array(repeating: "ab", count: 2), [Bool](repeating: true, count: 0))
let combined = [1, 2] + [3]
print(combined, combined + [])

struct Inventory {
    var items: [String] = []
    var counts: [Int] = []

    mutating func add(_ item: String, _ count: Int) {
        if let i = items.firstIndex(of: item) {
            counts[i] += count
        } else {
            items.append(item)
            counts.append(count)
        }
    }

    func report() -> String {
        var lines: [String] = []
        for (i, item) in items.enumerated() {
            lines.append("\(item)=\(counts[i])")
        }
        return lines.joined(separator: ", ")
    }
}
var inv = Inventory()
inv.add("apple", 3)
inv.add("pear", 1)
inv.add("apple", 2)
print(inv.report())
print(inv)

// A struct can contain an array of itself.
struct Tree {
    var value: Int
    var children: [Tree] = []

    func sum() -> Int {
        var s = value
        for c in children {
            s += c.sum()
        }
        return s
    }
}
var tree = Tree(value: 1)
tree.children.append(Tree(value: 2))
tree.children.append(Tree(value: 3, children: [Tree(value: 4)]))
tree.children[0].value = 20
print(tree.sum(), tree.children.count, tree.children[1].children[0].value)

enum Suit {
    case hearts, spades
}
var hand: [Suit] = [.hearts, .spades]
hand.append(.hearts)
print(hand, hand.contains(.spades), hand.firstIndex(of: .hearts) ?? -1)

// Labeled loops over arrays.
let rows = [[1, 2, 3], [4, 5, 6], [7, 8, 9]]
outer: for row in rows {
    for x in row {
        if x == 2 { continue outer }
        if x == 8 { break outer }
        print(x, terminator: " ")
    }
}
print()

func firstNegative(_ xs: [Int]) -> Int? {
    for x in xs where x < 0 {
        return x
    }
    return nil
}
print(firstNegative([3, -2, -5]) ?? 0, firstNegative([]) ?? 0)
