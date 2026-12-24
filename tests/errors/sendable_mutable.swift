// expect-error: 2:13: stored property 'hits' of 'Sendable'-conforming class 'Cache' is mutable
final class Cache: Sendable {
    var hits = 0
}
