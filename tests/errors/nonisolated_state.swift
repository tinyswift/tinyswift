// expect-error: 4:45: actor-isolated property 'hits' can not be referenced from a nonisolated context
actor Counter {
    var hits = 0
    nonisolated func peek() -> Int { return hits }
}
