// expect-error: 6:13: referencing property 'total' on 'Array' requires the types 'String' and 'Int' be equivalent
extension [Int] {
    var total: Int { reduce(0, +) }
}
print([1, 2].total)
print(["a"].total)
