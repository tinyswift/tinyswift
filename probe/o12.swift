func f() {
    var xs = [1, 2, 3]
    let add = { xs.append(4) }
    var s = xs.mutableSpan
    s[0] = 10
    add()
    s[1] = 3
    print(xs)
}
f()
