// Variadic parameters: `xs: Int...` takes any number of arguments, as an array.

func sum(_ xs: Int...) -> Int {
    var t = 0
    for x in xs {
        t += x
    }
    return t
}

func log(_ parts: String..., separator: String = " ") -> String {
    return parts.joined(separator: separator)
}

func maxOf<T: Comparable>(_ first: T, _ rest: T...) -> T {
    var m = first
    for r in rest where r > m {
        m = r
    }
    return m
}

struct Bag {
    var items: [Int] = []
    mutating func add(_ xs: Int...) {
        items += xs
    }
}

print(sum(), sum(1), sum(1, 2, 3))
print(log("a", "b", "c"), log("x", separator: "-"), log("p", "q", separator: "+"))
print(maxOf(3, 9, 2), maxOf("b", "a"), maxOf(1.5))
var b = Bag()
b.add(1, 2)
b.add()
b.add(3)
print(b.items)
