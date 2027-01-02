// Sequences compared with the caller's own test of two elements.

struct Item {
    let name: String
    let price: Int
}

let items = [Item(name: "tea", price: 3), Item(name: "cake", price: 5)]
print(items.elementsEqual([3, 5]) { $0.price == $1 })
print(items.elementsEqual(["tea", "pie"], by: { $0.name == $1 }))
print(items.elementsEqual([3]) { $0.price == $1 })
print(items.starts(with: [3]) { $0.price == $1 })
print(items.starts(with: 3...9, by: { $0.price == $1 }))
print([3].lexicographicallyPrecedes([1], by: >))
print([1, 2].lexicographicallyPrecedes([1, 2, 3], by: <), [2].lexicographicallyPrecedes([2], by: <))

let caseless: (Character, Character) -> Bool = { $0.lowercased() == $1.lowercased() }
print("Hello".elementsEqual("hELLO", by: caseless), "Hello".starts(with: "HE", by: caseless))
print("Hello".starts(with: "he", by: ==), "abc".starts(with: ["a", "b"]))
print("ab".lexicographicallyPrecedes("b"), "ab".lexicographicallyPrecedes("b", by: >))
print((1...3).elementsEqual(2...4) { $0 + 1 == $1 }, (1...3).starts(with: [3]) { $0 * 3 == $1 })

struct Refused: Error {}

do {
    print(try [1, 2].elementsEqual([1, 2]) { a, _ in
        if a == 2 { throw Refused() }
        return true
    })
} catch {
    print("refused")
}
