var total = 0
for i in 1...100 {
    if i % 15 == 0 {
        continue
    } else if i % 7 == 0 {
        total += i
    }
    if i > 50 { break }
}
print(total)

var n = 27
var steps = 0
while n != 1 {
    if n % 2 == 0 { n /= 2 } else { n = 3 * n + 1 }
    steps += 1
}
print("collatz steps: \(steps)")

for _ in 5..<5 {
    print("never")
}

let x = 1
do {
    let x = 2
    print(x)
}
print(x)

// Closed range up to Int.max must not overflow.
var count = 0
for _ in 9223372036854775805...9223372036854775807 {
    count += 1
}
print(count)
