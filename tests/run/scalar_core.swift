// The scalar core of the language: everything here also runs through the
// tinyIR interpreter (see the ir_tests test), so it cross-checks tinyIR
// against the C backend and Swift itself.

var calls = 0

func fib(_ n: Int) -> Int {
    calls += 1
    if n < 2 {
        return n
    }
    return fib(n - 1) + fib(n - 2)
}

func gcd(_ a: Int, _ b: Int) -> Int {
    var x = a
    var y = b
    while y != 0 {
        let t = x % y
        x = y
        y = t
    }
    return x
}

func isPrime(_ n: Int) -> Bool {
    guard n >= 2 else { return false }
    var d = 2
    while d * d <= n {
        if n % d == 0 {
            return false
        }
        d += 1
    }
    return true
}

func collatz(_ start: Int) -> Int {
    var n = start
    var steps = 0
    repeat {
        n = n % 2 == 0 ? n / 2 : 3 * n + 1
        steps += 1
    } while n != 1
    return steps
}

func power(_ base: Double, _ exp: Int) -> Double {
    var r = 1.0
    for _ in 0..<exp {
        r *= base
    }
    return r
}

func ackermann(_ m: Int, _ n: Int) -> Int {
    if m == 0 {
        return n + 1
    }
    if n == 0 {
        return ackermann(m - 1, 1)
    }
    return ackermann(m - 1, ackermann(m, n - 1))
}

print(fib(20), calls)
print(gcd(1071, 462), gcd(17, 5))
var primes = 0
for i in 1...100 where isPrime(i) {
    primes += 1
}
print("primes up to 100:", primes)
print(collatz(27), ackermann(2, 3))
print(power(1.5, 3), power(2.0, 0), power(10.0, 20))

// Integer types: widths, wrapping and masking operators, smart shifts.
let a: UInt8 = 200
let b: UInt8 = 100
print(a &+ b, a &- b &- b &- b, a &* 2)
let s: Int8 = -128
print(s &- 1, ~s, s >> 3, s << 1, s >> 100, Int8(1) << 9)
let big = Int.max
print(big &+ 1 == Int.min, big >> 62, 1 &<< 65, -1 &>> 70)
let u: UInt32 = 0xFFFF_0000
print(u | 0xFF, u & 0x0F0F_0F0F, u ^ 0xFFFF_FFFF)
print(Int16(-300) / 7, Int16(-300) % 7, -17 / 5, -17 % 5)

// Conversions.
let d = 3.99
print(Int(d), Int(-d), UInt8(255.9), Double(7) / 2, Float(1) / 3)
print(Int8(truncatingIfNeeded: 300), UInt16(truncatingIfNeeded: -1))
print(abs(-42), abs(-2.5), min(3, 9), max(3.5, 1.25))

// Floating-point printing.
print(0.1 + 0.2, 1e-5, 123456789.0, 1e16, 1.0 / 3.0, -0.0)
let f: Float = 0.1
print(f, f * 3, Float(16777216) + 1)

// Labeled loops and short-circuit conditions.
var found = 0
outer: for i in 0..<10 {
    for j in 0..<10 {
        if j > i {
            continue outer
        }
        if i * j == 42 {
            found = i * 10 + j
            break outer
        }
    }
}
print("found", found)
var hits = 0
func touch(_ v: Bool) -> Bool {
    hits += 1
    return v
}
if touch(false) && touch(true) {
    print("no")
}
if touch(true) || touch(false) {
    print("short-circuit", hits)
}
var countdown = 3
while true {
    countdown -= 1
    if countdown == 0 {
        break
    }
}
print(countdown, Int.max, Int8.min, UInt64.max)
