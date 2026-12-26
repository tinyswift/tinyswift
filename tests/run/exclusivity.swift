// Accesses that look alike but do not overlap: none of these may stop.
final class Store {
    var x = 1
    var list = [3, 1, 2]
    var next: Store?

    func bump() -> Int {
        x = 50
        return 1
    }

    func bumpAll() throws {
        try change(&x) {
            if let n = self.next {
                try n.bumpAll()
            } else {
                throw Stop.here
            }
        }
    }
}

enum Stop: Error {
    case here
}

struct Point {
    var a = 0
    var b = 0

    mutating func shift(_ by: () -> Int) {
        a += by()
    }
}

func add(_ n: inout Int, _ m: Int) {
    n += m
}

func change(_ n: inout Int, _ then: () throws -> Void) rethrows {
    n += 1
    try then()
    n += 1
}

let s = Store()
let t = Store()

// The other arguments are evaluated before the access starts.
add(&s.x, s.bump())
print(s.x)
add(&s.x, s.x)
print(s.x)

// Another object, and another property.
change(&s.x) { t.x += 1 }
change(&t.x) { s.list.append(s.x) }
print(s.x, t.x, s.list)
s.list.sort { $0 + t.x < $1 + t.x }
print(s.list)

// An element of an array that an argument replaces.
var numbers = [1, 2, 3]
func grow() -> Int {
    for i in 0..<100 {
        numbers.append(i)
    }
    return 5
}

add(&numbers[1], grow())
print(numbers[1], numbers.count)

// An error ends the accesses that it passes.
s.next = t
do {
    try s.bumpAll()
} catch {
    print("stopped", s.x, t.x)
}
change(&s.x) { t.x = 0 }
change(&t.x) { s.x = 0 }
print(s.x, t.x)

func locals() {
    // Different stored properties of a local variable.
    var p = Point()
    change(&p.a) { p.b += 1 }
    p.shift { 10 }
    print(p.a, p.b)
    // A closure that is kept, but does not run during the access.
    var n = 1
    let up = { n += 1 }
    change(&n) { print("changing") }
    up()
    print(n)
}

locals()
