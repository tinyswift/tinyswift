// `let (a, b) = x, c = y`

func trace(_ a: [Int], _ b: [Int]) -> [Int] {
    var (i, j) = (a.count, b.count), out: [Int] = []
    while i > 0, j > 0 {
        i -= 1
        j -= 1
        out.append(a[i] * b[j])
    }
    let first = out[0], (last, n) = (out[out.count - 1], out.count)
    return [first, last, n]
}

print(trace([1, 2, 3], [4, 5]))
let (x, y) = (1, "y"), z = 2.5
let count = 3, (_, name): (Int, String) = (0, "n"), (p, q) = (true, false)
print(x, y, z, count, name, p, q)
