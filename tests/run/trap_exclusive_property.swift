// expect-trap: Fatal error: overlapping accesses to 'Counter.hits', but modification requires exclusive access
final class Counter {
    var hits = 0
}

func twice(_ n: inout Int, _ then: () -> Void) {
    n += 1
    then()
    n += 1
}

let a = Counter()
let b = Counter()
// Another object's property is other storage.
twice(&a.hits) { b.hits += 5 }
print(a.hits, b.hits)
twice(&a.hits) { a.hits = 100 }
print("unreachable")
