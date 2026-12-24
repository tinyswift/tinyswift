// expect-error: 6:8: stored property 'buffer' of 'Sendable'-conforming struct 'Job' has non-Sendable type 'Buffer'
class Buffer {
    var bytes: [UInt8] = []
}

struct Job: Sendable {
    var buffer: Buffer
}
