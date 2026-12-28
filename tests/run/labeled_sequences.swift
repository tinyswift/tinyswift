// Labels on loops over other sequences than ranges and arrays.
var n = 0
outer: for i in stride(from: 10, to: 0, by: -3) {
    for j in 0...i {
        if j == 5 { continue outer }
        if i == 4 { break outer }
        n += j
    }
}
print(n)
