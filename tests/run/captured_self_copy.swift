// Closures in mutating methods that capture a copy of `self`.

struct Counter {
    var n = 0
    var name = "c"

    mutating func go() -> () -> String {
        let before = { [self] in "\(name) \(n)" }
        n += 1
        let after = { [self] in "\(name) \(n)" }
        n += 1
        print(before(), after(), n)
        return after
    }
}

var c = Counter()
let later = c.go()
c.n = 10
print(later(), c.n)
