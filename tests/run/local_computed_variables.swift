// Computed variables inside functions.
func f(_ k: Int) -> Int {
    var n = k
    var twice: Int { n * 2 }
    var both: Int {
        get { n + 1 }
        set { n = newValue - 1 }
    }
    n = 10
    both = twice
    both += 1
    return n + twice
}
print(f(1))

func shadow() {
    let x = 1
    do {
        var x: String { "inner" }
        print(x)
    }
    print(x)
    var parts: [String] {
        let one = "a"
        return [one, "b"]
    }
    for p in parts { print(p) }
    print(parts.count, parts[1])
    let later = { parts.joined(separator: "-") }
    print(later())
}
shadow()
