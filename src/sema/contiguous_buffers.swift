// Buffers of a `ContiguousArray`, for the programs that name both.
extension ContiguousArray {
    func withUnsafeBufferPointer<R>(_ body: (UnsafeBufferPointer<Element>) throws -> R) rethrows -> R {
        return try __Array_withUnsafeBufferPointer(__items, body)
    }
    mutating func withUnsafeMutableBufferPointer<R>(
        _ body: (inout UnsafeMutableBufferPointer<Element>) throws -> R
    ) rethrows -> R {
        return try __Array_withUnsafeMutableBufferPointer(&__items, body)
    }
}
