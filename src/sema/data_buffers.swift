// The bytes of a `Data` as a buffer.
extension Data {
    init(buffer: UnsafeBufferPointer<UInt8>) {
        self.init(Array(buffer))
    }
    init(bytes: UnsafeRawPointer, count: Int) {
        self.init(Array(UnsafeRawBufferPointer(start: bytes, count: count)))
    }
    func withUnsafeBytes<R>(_ body: (UnsafeRawBufferPointer) throws -> R) rethrows -> R {
        return try __bytes.withUnsafeBytes(body)
    }
    mutating func withUnsafeMutableBytes<R>(_ body: (UnsafeMutableRawBufferPointer) throws -> R) rethrows -> R {
        return try __bytes.withUnsafeMutableBytes(body)
    }
}
