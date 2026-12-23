// A for-in sequence can be any expression: `??`, a comparison-driven
// ternary, an operator.
let saved: [Int]? = nil
for x in saved ?? [1, 2] {
    print(x, terminator: " ")
}
print()
let extra = [3]
for x in extra + [4, 5] where x != 4 {
    print(x, terminator: " ")
}
print()
for word in extra.count > 1 ? ["many"] : ["one"] {
    print(word)
}
for i in 0..<2 {
    print(i, terminator: " ")
}
print()
