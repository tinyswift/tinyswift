func f(_ n: Int) -> Int {
    var base: Int
    var m = ""
    switch n {
    case 1:
        (base, m) = (2, "a")
    default:
        return 0
    }
    return base + m.count
}
print(f(1))
