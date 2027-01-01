// expect-error: 5:9: using 'note' in a generic function declared next to it is not supported yet
func f() {
    func note(_ n: Int) { print(n) }
    func add<T>(_ x: T) {
        note(1)
        print(x)
    }
    add("a")
}
f()
