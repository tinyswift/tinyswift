// expect-trap: Unexpectedly found nil while unwrapping an Optional value
var groups: [String: [Int]] = ["a": [1]]
groups["a"]!.append(2)
print(groups["a"]!.count)
groups["b"]!.append(3)
