// The value of `return` can start on the next line.
func side() { print("side") }
func f(_ b: Bool) {
    if b {
        return
        side()
    }
    print("no")
}
func g() -> Int {
    return
    4
}
f(true)
f(false)
print(g())
