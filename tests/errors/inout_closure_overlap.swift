// expect-error: 9:12: overlapping accesses to 'x'
func change(_ n: inout Int, _ then: () -> Void) {
    n += 1
    then()
}

func f() {
    var x = 1
    change(&x) { x = 2 }
}
