func greet(_ name: String, times: Int) {
    for _ in 0..<times {
        print("hi \(name)")
    }
}

func area(width w: Double, height h: Double) -> Double {
    return w * h
}

// Overloading by argument label.
func scale(_ x: Int, by k: Int) -> Int { return x * k }
func scale(_ x: Int, plus k: Int) -> Int { return x + k }

func isEven(_ n: Int) -> Bool {
    if n == 0 { return true }
    return isOdd(n - 1)
}
func isOdd(_ n: Int) -> Bool {
    if n == 0 { return false }
    return isEven(n - 1)
}

var calls = 0
func tick() -> Int {
    calls += 1
    return calls
}

func gcd(_ a: Int, _ b: Int) -> Int {
    var x = a
    var y = b
    while y != 0 {
        let t = y
        y = x % y
        x = t
    }
    return x
}

func sign(_ x: Int) -> Int {
    if x > 0 {
        return 1
    } else if x < 0 {
        return -1
    } else {
        return 0
    }
}

greet("swift", times: 2)
print(area(width: 2, height: 3.5))
print(scale(4, by: 3), scale(4, plus: 3))
print(isEven(10), isOdd(7))
print(tick() - tick() * 10)
print(gcd(1071, 462), sign(-4), sign(0))
// Short-circuiting must skip the call.
if false && tick() > 0 { print("no") }
print(calls)
