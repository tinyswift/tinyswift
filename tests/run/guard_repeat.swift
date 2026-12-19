func safeDivide(_ a: Int, by b: Int) -> Int {
    guard b != 0 else {
        return 0
    }
    return a / b
}

print(safeDivide(10, by: 2), safeDivide(1, by: 0))

var n = 0
repeat {
    n += 1
    if n == 2 { continue }
} while n < 5
print(n)

var i = 10
repeat {
    i += 1
} while i < 5
print(i)

for k in 0..<10 {
    guard k % 3 == 0 else { continue }
    print(k, terminator: " ")
}
print("")
