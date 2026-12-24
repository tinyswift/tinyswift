// expect-error: 2:7: non-final class 'Cache' cannot conform to 'Sendable'; use '@unchecked Sendable'
class Cache: Sendable {
    let size = 1
}
