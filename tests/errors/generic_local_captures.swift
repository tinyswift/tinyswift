// expect-error: 5:9: using 'n' in a generic function declared next to it is not supported yet
func f() {
    var n = 1
    func add<T>(_ x: T) {
        n += 1
        print(x)
    }
    add("a")
    print(n)
}
f()
