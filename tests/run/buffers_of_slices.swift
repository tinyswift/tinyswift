// Buffers of slices and contiguous arrays, text and arrays made in place, and
// durations from other integers.
let all = ContiguousArray([1, 2, 3])
print(all.withUnsafeBufferPointer { $0.count })
var changing = ContiguousArray([1, 2, 3])
changing.withUnsafeMutableBufferPointer { $0[0] = 9 }
print(Array(changing))
let numbers = [1, 2, 3, 4]
print(numbers[1...].withUnsafeBufferPointer { $0[0] + $0.count })
var part = numbers[1..<3]
part.withUnsafeMutableBufferPointer { buffer in
    for i in buffer.indices {
        buffer[i] *= 10
    }
}
print(Array(part), numbers)
let text = String(unsafeUninitializedCapacity: 4) { buffer in
    buffer[0] = 72
    buffer[1] = 105
    return 2
}
print(text, text.count)
let made = [Int](unsafeUninitializedCapacity: 3) { buffer, count in
    for i in 0..<3 {
        buffer.initializeElement(at: i, to: i * i)
    }
    count = 3
}
print(made)
let small: Int64 = 3
print(Duration.seconds(small) == .seconds(3), Duration.milliseconds(UInt8(3)) < .microseconds(Int32(3001)))
