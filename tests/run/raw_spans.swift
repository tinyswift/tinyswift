// `RawSpan` and `MutableRawSpan`: the bytes of an array's elements, and
// parts of spans (Swift 6.2).
struct Pixel {
    var red: UInt8
    var alpha: UInt32
}

func total(_ r: RawSpan) -> Int {
    var sum = 0
    for i in r.byteOffsets {
        sum += Int(r.unsafeLoad(fromByteOffset: i, as: UInt8.self))
    }
    return sum
}

// A number, whatever its alignment.
func number(_ r: RawSpan, at i: Int) -> UInt32 {
    return r.unsafeLoadUnaligned(fromByteOffset: i, as: UInt32.self)
}

func size<T: BitwiseCopyable>(_ s: Span<T>) -> Int {
    return s.bytes.byteCount
}

func read<T: BitwiseCopyable>(_ r: RawSpan, at i: Int, or other: T) -> T {
    return i < 0 ? other : r.unsafeLoadUnaligned(fromByteOffset: i, as: T.self)
}

func clear(_ r: inout MutableRawSpan) {
    for i in r.byteOffsets {
        r.storeBytes(of: 0, toByteOffset: i, as: UInt8.self)
    }
}

func sum(_ s: Span<Int>) -> Int {
    var t = 0
    for i in s.indices {
        t += s[i]
    }
    return t
}

func reading() {
    let words: [UInt32] = [1, 0x01020304, 7]
    let raw = words.span.bytes
    print(raw.byteCount, raw.isEmpty, raw.byteOffsets)
    print(raw.unsafeLoad(fromByteOffset: 4, as: UInt32.self), raw.unsafeLoad(as: UInt8.self))
    print(raw.unsafeLoad(fromByteOffset: 4, as: UInt8.self), raw.unsafeLoad(fromByteOffset: 6, as: UInt16.self))

    let packet: [UInt8] = [9, 0, 0, 1, 2, 5, 6]
    let bytes = packet.span.bytes
    print(number(bytes, at: 1), total(bytes))
    print(total(bytes.extracting(1..<5)), total(bytes.extracting(4...6)))
    print(total(bytes.extracting(first: 1)), total(bytes.extracting(last: 2)))
    print(total(bytes.extracting(droppingFirst: 1)), total(bytes.extracting(droppingLast: 1)))
    print(number(bytes.extracting(droppingFirst: 1), at: 0), bytes.extracting(first: 99).byteCount)

    let numbers = [1.5, -2.0]
    print(size(numbers.span), read(numbers.span.bytes, at: 8, or: 0.5))
    let flags = [true, false]
    print(size(flags.span), flags.span.bytes.unsafeLoad(fromByteOffset: 1, as: Bool.self))
    let none: [Int] = []
    print(none.span.bytes.isEmpty, RawSpan().byteCount, Span<Int>().count)

    let pixels = [Pixel(red: 1, alpha: 2), Pixel(red: 3, alpha: 4)]
    let p = pixels.span.bytes
    print(p.byteCount, p.unsafeLoad(fromByteOffset: 12, as: UInt32.self), p.unsafeLoad(fromByteOffset: 8, as: UInt8.self))
    print(p.unsafeLoad(fromByteOffset: 8, as: Pixel.self))
    print(pixels.span.extracting(1..<2).bytes.unsafeLoad(as: UInt8.self))
}

func writing() {
    var words: [UInt32] = [1, 2, 3]
    let before = words
    var span = words.mutableSpan
    do {
        var raw = span.mutableBytes
        raw.storeBytes(of: 0x01020304, toByteOffset: 4, as: UInt32.self)
        raw.storeBytes(of: 5, toByteOffset: 9, as: UInt16.self)
        print(raw.byteCount, raw.isEmpty, raw.byteOffsets, raw.unsafeLoad(fromByteOffset: 4, as: UInt8.self))
        var first = raw.extracting(0..<4)
        clear(&first)
        print(raw.bytes.byteCount, total(raw.bytes))
    }
    print(span[1], span.bytes.byteCount)
    print(words, before)

    var bytes = [UInt8](repeating: 1, count: 16)
    var view = bytes.mutableSpan
    var out = view.mutableBytes
    out.storeBytes(of: 1.5, as: Double.self)
    out.storeBytes(of: Pixel(red: 7, alpha: 8), toByteOffset: 8, as: Pixel.self)
    print(bytes[6], bytes[7], bytes[8], bytes[12], bytes[13])

    var fixed: InlineArray<3, UInt16> = [1, 2, 3]
    var f = fixed.mutableSpan
    var fb = f.mutableBytes
    fb.storeBytes(of: 1, toByteOffset: 1, as: UInt8.self)
    print(fixed[0], fixed.span.bytes.byteCount)
}

func parts() {
    let xs = [1, 2, 3, 4, 5]
    let s = xs.span
    let middle = s.extracting(1..<4)
    print(middle.count, middle[0], sum(middle), sum(middle.extracting(1...2)))
    print(sum(s.extracting(first: 2)), sum(s.extracting(last: 2)), s.extracting(first: 99).count)
    print(sum(s.extracting(droppingFirst: 1)), sum(s.extracting(droppingLast: 1)))

    let words = ["a" + "b", "c" + "d", "e" + "f"]
    let tail = words.span.extracting(droppingFirst: 1)
    print(tail[0], tail[1], tail.isEmpty)

    var ys = [1, 2, 3, 4]
    var all = ys.mutableSpan
    var half = all.extracting(2..<4)
    half[0] = 30
    half.swapAt(0, 1)
    var one = half.extracting(first: 1)
    one.update(repeating: 9)
    print(ys)
}

reading()
writing()
parts()
