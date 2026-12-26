// Allocates 6 GB in all, more than a WebAssembly memory can hold, so
// large blocks have to be reused.
var total = 0
for i in 0..<600 {
    let a = [Int](repeating: i, count: 1_250_000 + 100 * i)
    total += a[a.count - 1] + a[0]
}
print(total)
