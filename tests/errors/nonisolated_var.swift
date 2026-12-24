// expect-error: 3:17: 'nonisolated' cannot be applied to mutable stored properties
actor Counter {
    nonisolated var hits = 0
}
