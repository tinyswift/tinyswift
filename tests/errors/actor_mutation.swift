// expect-error: 8:7: actor-isolated property 'count' can not be mutated from outside the actor
actor Counter {
    var count = 0
}
func reset(_ c: Counter) async {
    let unused = 0
    print(unused)
    c.count = 0
}
