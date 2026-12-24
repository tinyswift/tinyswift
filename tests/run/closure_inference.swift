let doubledPlusOne = [1, 2, 3].map { x in
    let y = x * 2
    return y + 1
}
print(doubledPlusOne)
let sign = { (n: Int) in
    if n > 0 {
        return "positive"
    }
    return n == 0 ? "zero" : "negative"
}
print(sign(3), sign(0), sign(-2))
let total = { (n: Int) in
    var s = 0
    for i in 0...n {
        s += i
    }
    return s
}
print(total(4))
let labels = ["a", "bb", "ccc"].map { word in
    let n = word.count
    return "\(word):\(n)"
}
print(labels)
print([1.5, 2.25].reduce(0, +), [0.5, 4].reduce(1) { $0 * $1 })
let tens = [1, 2, 3].compactMap { x in
    if x == 2 {
        return nil
    }
    return x * 10
}
print(tens)
let length = { (s: String) in
    guard !s.isEmpty else {
        return nil
    }
    return s.count
}
print(length("") ?? -1, length("abc") ?? -1)
