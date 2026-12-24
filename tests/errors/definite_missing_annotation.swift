// expect-error: 3:9: type annotation missing in pattern
func f() {
    let x
    x = 1
    print(x)
}
f()
