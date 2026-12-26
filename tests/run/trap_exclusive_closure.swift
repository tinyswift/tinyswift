// expect-trap: Fatal error: overlapping accesses to 'total', but modification requires exclusive access
func change(_ n: inout Int, _ then: () -> Void) {
    n += 1
    then()
}

func run() {
    var total = 0
    let add = { total += 10 }
    add()
    print(total)
    change(&total, add)
    print("unreachable")
}

run()
