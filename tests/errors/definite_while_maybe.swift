// expect-error: 9:12: variable 'x' used before being initialized
func f(_ n: Int) -> Int {
    var x: Int
    var i = 0
    while i < n {
        x = i
        i += 1
    }
    return x
}
print(f(3))
