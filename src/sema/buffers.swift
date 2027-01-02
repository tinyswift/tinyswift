// Buffer pointers and the functions that give one, for programs that name
// them. A buffer that `withUnsafe...` hands out is a copy of the elements,
// which the mutable ones write back: arrays have their own layout.
struct UnsafeBufferPointer<Element>: RandomAccessCollection, CustomDebugStringConvertible {
    typealias Index = Int
    let baseAddress: UnsafePointer<Element>?
    let count: Int
    init(start: UnsafePointer<Element>?, count: Int) {
        __tsCheckBuffer("UnsafeBufferPointer", start == nil, count)
        baseAddress = start
        self.count = count
    }
    init(_ other: UnsafeMutableBufferPointer<Element>) {
        if let p = other.baseAddress {
            baseAddress = UnsafePointer(p)
        } else {
            baseAddress = nil
        }
        count = other.count
    }
    init(rebasing slice: Slice<UnsafeBufferPointer<Element>>) {
        if let p = slice.base.baseAddress {
            baseAddress = p + slice.startIndex
        } else {
            baseAddress = nil
        }
        count = slice.endIndex - slice.startIndex
    }
    init(rebasing slice: Slice<UnsafeMutableBufferPointer<Element>>) {
        self.init(UnsafeMutableBufferPointer(rebasing: slice))
    }
    var startIndex: Int { 0 }
    var endIndex: Int { count }
    subscript(i: Int) -> Element {
        precondition(i >= 0 && i < count, "Index out of range")
        return baseAddress![i]
    }
    func deallocate() {
        if let p = baseAddress {
            UnsafeMutablePointer(mutating: p).deallocate()
        }
    }
    var debugDescription: String {
        "UnsafeBufferPointer(start: \(__tsStart(baseAddress)), count: \(count))"
    }
}
struct UnsafeMutableBufferPointer<Element>: RandomAccessCollection, MutableCollection, CustomDebugStringConvertible {
    typealias Index = Int
    let baseAddress: UnsafeMutablePointer<Element>?
    let count: Int
    init(start: UnsafeMutablePointer<Element>?, count: Int) {
        __tsCheckBuffer("UnsafeMutableBufferPointer", start == nil, count)
        baseAddress = start
        self.count = count
    }
    init(mutating other: UnsafeBufferPointer<Element>) {
        if let p = other.baseAddress {
            baseAddress = UnsafeMutablePointer(mutating: p)
        } else {
            baseAddress = nil
        }
        count = other.count
    }
    init(rebasing slice: Slice<UnsafeMutableBufferPointer<Element>>) {
        if let p = slice.base.baseAddress {
            baseAddress = p + slice.startIndex
        } else {
            baseAddress = nil
        }
        count = slice.endIndex - slice.startIndex
    }
    static func allocate(capacity count: Int) -> UnsafeMutableBufferPointer<Element> {
        let p = UnsafeMutablePointer<Element>.allocate(capacity: count)
        return UnsafeMutableBufferPointer(start: p, count: count)
    }
    var startIndex: Int { 0 }
    var endIndex: Int { count }
    subscript(i: Int) -> Element {
        get {
            precondition(i >= 0 && i < count, "Index out of range")
            return baseAddress![i]
        }
        nonmutating set {
            precondition(i >= 0 && i < count, "Index out of range")
            baseAddress![i] = newValue
        }
    }
    func swapAt(_ i: Int, _ j: Int) {
        let x = self[i]
        self[i] = self[j]
        self[j] = x
    }
    func initialize(repeating repeatedValue: Element) {
        for i in 0..<count {
            baseAddress![i] = repeatedValue
        }
    }
    func update(repeating repeatedValue: Element) {
        initialize(repeating: repeatedValue)
    }
    func initialize<S: Sequence>(from source: S) -> (S.Iterator, Int) where S.Element == Element {
        var elements = source.makeIterator()
        var n = 0
        while n < count, let x = elements.next() {
            baseAddress![n] = x
            n += 1
        }
        return (elements, n)
    }
    func initialize<C: Collection>(fromContentsOf source: C) -> Int where C.Element == Element {
        precondition(source.count <= count, "buffer cannot contain every element from source.")
        var n = 0
        for x in source {
            baseAddress![n] = x
            n += 1
        }
        return n
    }
    func update<C: Collection>(fromContentsOf source: C) -> Int where C.Element == Element {
        return initialize(fromContentsOf: source)
    }
    func initializeElement(at i: Int, to value: Element) {
        self[i] = value
    }
    func deinitialize() -> UnsafeMutableRawBufferPointer {
        return __tsRawBytes(self)
    }
    func deallocate() {
        baseAddress?.deallocate()
    }
    var debugDescription: String {
        "UnsafeMutableBufferPointer(start: \(__tsStart(baseAddress.map { UnsafePointer($0) })), count: \(count))"
    }
}
struct UnsafeRawBufferPointer: RandomAccessCollection, CustomDebugStringConvertible {
    typealias Element = UInt8
    typealias Index = Int
    let __start: UnsafePointer<UInt8>?
    let count: Int
    init(start: UnsafeRawPointer?, count: Int) {
        __tsCheckBuffer("UnsafeRawBufferPointer", start == nil, count)
        __start = start.map { $0.assumingMemoryBound(to: UInt8.self) }
        self.count = count
    }
    init(_ other: UnsafeRawBufferPointer) {
        self = other
    }
    init(_ other: UnsafeMutableRawBufferPointer) {
        __start = other.__start.map { UnsafePointer($0) }
        count = other.count
    }
    init<T>(_ other: UnsafeBufferPointer<T>) {
        self.init(start: other.baseAddress.map { UnsafeRawPointer($0) }, count: other.count * __tsRawStride())
    }
    init<T>(_ other: UnsafeMutableBufferPointer<T>) {
        self.init(start: other.baseAddress.map { UnsafeRawPointer($0) }, count: other.count * __tsRawStride())
    }
    init(rebasing slice: Slice<UnsafeRawBufferPointer>) {
        __start = slice.base.__start.map { $0 + slice.startIndex }
        count = slice.endIndex - slice.startIndex
    }
    init(rebasing slice: Slice<UnsafeMutableRawBufferPointer>) {
        self.init(UnsafeMutableRawBufferPointer(rebasing: slice))
    }
    var baseAddress: UnsafeRawPointer? { __start.map { UnsafeRawPointer($0) } }
    var startIndex: Int { 0 }
    var endIndex: Int { count }
    subscript(i: Int) -> UInt8 {
        precondition(i >= 0 && i < count, "Index out of range")
        return __start![i]
    }
    func load<T>(fromByteOffset offset: Int = 0, as type: T.Type) -> T {
        __tsCheckLoad("UnsafeRawBufferPointer.load", offset, __tsRawSize(), count)
        let p = UnsafeRawPointer(__start! + offset)
        precondition(__tsBits(p) % __tsRawAlignment() == 0, "load from misaligned raw pointer")
        return p.assumingMemoryBound(to: T.self).pointee
    }
    func loadUnaligned<T>(fromByteOffset offset: Int = 0, as type: T.Type) -> T {
        __tsCheckLoad("UnsafeRawBufferPointer.load", offset, __tsRawSize(), count)
        return __tsLoadBytes(__start! + offset, T.self)
    }
    func bindMemory<T>(to type: T.Type) -> UnsafeBufferPointer<T> {
        return UnsafeBufferPointer(
            start: baseAddress.map { $0.assumingMemoryBound(to: T.self) }, count: count / __tsRawStride())
    }
    func assumingMemoryBound<T>(to type: T.Type) -> UnsafeBufferPointer<T> {
        return bindMemory(to: type)
    }
    func deallocate() {
        if let p = __start {
            UnsafeMutablePointer(mutating: p).deallocate()
        }
    }
    var debugDescription: String {
        "UnsafeRawBufferPointer(start: \(__tsAddress(baseAddress)), count: \(count))"
    }
}
struct UnsafeMutableRawBufferPointer: RandomAccessCollection, MutableCollection, CustomDebugStringConvertible {
    typealias Element = UInt8
    typealias Index = Int
    let __start: UnsafeMutablePointer<UInt8>?
    let count: Int
    init(start: UnsafeMutableRawPointer?, count: Int) {
        __tsCheckBuffer("UnsafeMutableRawBufferPointer", start == nil, count)
        __start = start.map { $0.assumingMemoryBound(to: UInt8.self) }
        self.count = count
    }
    init(_ other: UnsafeMutableRawBufferPointer) {
        self = other
    }
    init(mutating other: UnsafeRawBufferPointer) {
        __start = other.__start.map { UnsafeMutablePointer(mutating: $0) }
        count = other.count
    }
    init<T>(_ other: UnsafeMutableBufferPointer<T>) {
        self.init(
            start: other.baseAddress.map { UnsafeMutableRawPointer($0) }, count: other.count * __tsRawStride())
    }
    init(rebasing slice: Slice<UnsafeMutableRawBufferPointer>) {
        __start = slice.base.__start.map { $0 + slice.startIndex }
        count = slice.endIndex - slice.startIndex
    }
    static func allocate(byteCount: Int, alignment: Int) -> UnsafeMutableRawBufferPointer {
        return UnsafeMutableRawBufferPointer(
            start: __tsRawAllocate(byteCount: byteCount, alignment: alignment), count: byteCount)
    }
    var baseAddress: UnsafeMutableRawPointer? { __start.map { UnsafeMutableRawPointer($0) } }
    var startIndex: Int { 0 }
    var endIndex: Int { count }
    subscript(i: Int) -> UInt8 {
        get {
            precondition(i >= 0 && i < count, "Index out of range")
            return __start![i]
        }
        nonmutating set {
            precondition(i >= 0 && i < count, "Index out of range")
            __start![i] = newValue
        }
    }
    func swapAt(_ i: Int, _ j: Int) {
        let x = self[i]
        self[i] = self[j]
        self[j] = x
    }
    func load<T>(fromByteOffset offset: Int = 0, as type: T.Type) -> T {
        return UnsafeRawBufferPointer(self).load(fromByteOffset: offset, as: type)
    }
    func loadUnaligned<T>(fromByteOffset offset: Int = 0, as type: T.Type) -> T {
        return UnsafeRawBufferPointer(self).loadUnaligned(fromByteOffset: offset, as: type)
    }
    func storeBytes<T>(of value: T, toByteOffset offset: Int = 0, as type: T.Type) {
        __tsCheckLoad("UnsafeMutableRawBufferPointer.storeBytes", offset, __tsRawSize(), count)
        __tsStoreBytes(value, __start! + offset)
    }
    func copyMemory(from source: UnsafeRawBufferPointer) {
        precondition(source.count <= count, "UnsafeMutableRawBufferPointer.copyMemory source has too many elements")
        let bytes = Array(source)
        for i in 0..<bytes.count {
            __start![i] = bytes[i]
        }
    }
    func copyBytes<C: Collection>(from source: C) where C.Element == UInt8 {
        precondition(
            source.count <= count, "UnsafeMutableRawBufferPointer.copyBytes source has too many elements")
        var i = 0
        for x in source {
            __start![i] = x
            i += 1
        }
    }
    func initializeMemory<T>(as type: T.Type, repeating repeatedValue: T) -> UnsafeMutableBufferPointer<T> {
        let typed = bindMemory(to: type)
        typed.initialize(repeating: repeatedValue)
        return typed
    }
    func initializeMemory<S: Sequence>(
        as type: S.Element.Type, from source: S
    ) -> (unwritten: S.Iterator, initialized: UnsafeMutableBufferPointer<S.Element>) {
        let typed = bindMemory(to: type)
        if __start == nil {
            var all = source.makeIterator()
            precondition(all.next() == nil, "no memory available to initialize from source")
        }
        let (rest, n) = typed.initialize(from: source)
        return (rest, UnsafeMutableBufferPointer(start: typed.baseAddress, count: n))
    }
    func bindMemory<T>(to type: T.Type) -> UnsafeMutableBufferPointer<T> {
        return UnsafeMutableBufferPointer(
            start: baseAddress.map { $0.assumingMemoryBound(to: T.self) }, count: count / __tsRawStride())
    }
    func assumingMemoryBound<T>(to type: T.Type) -> UnsafeMutableBufferPointer<T> {
        return bindMemory(to: type)
    }
    func deallocate() {
        __start?.deallocate()
    }
    var debugDescription: String {
        "UnsafeMutableRawBufferPointer(start: \(__tsAddress(baseAddress.map { UnsafeRawPointer($0) })), count: \(count))"
    }
}
func __tsCheckBuffer(_ type: String, _ none: Bool, _ count: Int) {
    precondition(count >= 0, type + " with negative count")
    precondition(count == 0 || !none, type + " has a nil start and nonzero count")
}
func __tsCheckLoad(_ what: String, _ offset: Int, _ size: Int, _ count: Int) {
    precondition(offset >= 0, what + " with negative offset")
    precondition(offset + size <= count, what + " out of bounds")
}
// The layout of the `T` where they are called (`memory_layout.rs`).
func __tsRawSize() -> Int { 0 }
func __tsRawStride() -> Int { 1 }
func __tsRawStrideOrZero() -> Int { 0 }
func __tsRawAlignment() -> Int { 1 }
func __tsAddress(_ p: UnsafeRawPointer?) -> String {
    guard let p else {
        return "nil"
    }
    let digits = String(__tsBits(p), radix: 16)
    return "0x" + String(repeating: "0", count: 16 - digits.count) + digits
}
func __tsRawBytes<T>(_ b: UnsafeMutableBufferPointer<T>) -> UnsafeMutableRawBufferPointer {
    let stride = __tsRawStrideOrZero()
    if stride == 0 {
        // (Its elements are in `__SlotMemory`.)
        return UnsafeMutableRawBufferPointer(start: nil, count: 0)
    }
    return UnsafeMutableRawBufferPointer(
        start: b.baseAddress.map { UnsafeMutableRawPointer($0) }, count: b.count * stride)
}
func __tsStart<T>(_ p: UnsafePointer<T>?) -> String {
    return __tsAddress(p.map { UnsafeRawPointer($0) })
}
func __tsBits(_ p: UnsafeRawPointer) -> Int {
    return Int(bitPattern: p)
}
func __tsLoadBytes<T>(_ from: UnsafePointer<UInt8>, _ type: T.Type) -> T {
    let p = UnsafeMutablePointer<T>.allocate(capacity: 1)
    let bytes = UnsafeMutableRawPointer(p).assumingMemoryBound(to: UInt8.self)
    for i in 0..<__tsRawSize() {
        bytes[i] = from[i]
    }
    let value = p[0]
    p.deallocate()
    return value
}
func __tsStoreBytes<T>(_ value: T, _ to: UnsafeMutablePointer<UInt8>) {
    let p = UnsafeMutablePointer<T>.allocate(capacity: 1)
    p[0] = value
    let bytes = UnsafeMutableRawPointer(p).assumingMemoryBound(to: UInt8.self)
    for i in 0..<__tsRawSize() {
        to[i] = bytes[i]
    }
    p.deallocate()
}
func __tsBufferOf<T>(_ xs: [T]) -> UnsafeMutableBufferPointer<T> {
    let p = UnsafeMutablePointer<T>.allocate(capacity: xs.count)
    for i in 0..<xs.count {
        p[i] = xs[i]
    }
    return UnsafeMutableBufferPointer(start: p, count: xs.count)
}
func __tsTakeBuffer<T>(_ b: UnsafeMutableBufferPointer<T>, _ xs: inout [T]) {
    for i in 0..<xs.count {
        xs[i] = b.baseAddress![i]
    }
    b.deallocate()
}
func __Array_withUnsafeBufferPointer<T, R>(_ xs: [T], _ body: (UnsafeBufferPointer<T>) throws -> R) rethrows -> R {
    let b = __tsBufferOf(xs)
    defer { b.deallocate() }
    return try body(UnsafeBufferPointer(b))
}
func __Array_withUnsafeMutableBufferPointer<T, R>(
    _ xs: inout [T], _ body: (inout UnsafeMutableBufferPointer<T>) throws -> R
) rethrows -> R {
    let b = __tsBufferOf(xs)
    defer { __tsTakeBuffer(b, &xs) }
    var given = b
    return try body(&given)
}
func __Array_withUnsafeBytes<T, R>(_ xs: [T], _ body: (UnsafeRawBufferPointer) throws -> R) rethrows -> R {
    let b = __tsBufferOf(xs)
    defer { b.deallocate() }
    return try body(UnsafeRawBufferPointer(b))
}
func __Array_withUnsafeMutableBytes<T, R>(
    _ xs: inout [T], _ body: (UnsafeMutableRawBufferPointer) throws -> R
) rethrows -> R {
    let b = __tsBufferOf(xs)
    defer { __tsTakeBuffer(b, &xs) }
    return try body(UnsafeMutableRawBufferPointer(b))
}
func withUnsafeBytes<T, R>(of value: T, _ body: (UnsafeRawBufferPointer) throws -> R) rethrows -> R {
    let p = UnsafeMutablePointer<T>.allocate(capacity: 1)
    defer { p.deallocate() }
    p[0] = value
    return try body(UnsafeRawBufferPointer(start: UnsafeRawPointer(p), count: __tsRawSize()))
}
func withUnsafeBytes<T, R>(of value: inout T, _ body: (UnsafeRawBufferPointer) throws -> R) rethrows -> R {
    let copy = value
    return try withUnsafeBytes(of: copy, body)
}
func withUnsafePointer<T, R>(to value: T, _ body: (UnsafePointer<T>) throws -> R) rethrows -> R {
    let p = UnsafeMutablePointer<T>.allocate(capacity: 1)
    defer { p.deallocate() }
    p[0] = value
    return try body(UnsafePointer(p))
}
func withUnsafePointer<T, R>(to value: inout T, _ body: (UnsafePointer<T>) throws -> R) rethrows -> R {
    let copy = value
    return try withUnsafePointer(to: copy, body)
}
func withUnsafeMutablePointer<T, R>(
    to value: inout T, _ body: (UnsafeMutablePointer<T>) throws -> R
) rethrows -> R {
    let p = UnsafeMutablePointer<T>.allocate(capacity: 1)
    p[0] = value
    defer {
        value = p[0]
        p.deallocate()
    }
    return try body(p)
}
func withUnsafeMutableBytes<T, R>(
    of value: inout T, _ body: (UnsafeMutableRawBufferPointer) throws -> R
) rethrows -> R {
    let p = UnsafeMutablePointer<T>.allocate(capacity: 1)
    p[0] = value
    defer {
        value = p[0]
        p.deallocate()
    }
    return try body(UnsafeMutableRawBufferPointer(start: UnsafeMutableRawPointer(p), count: __tsRawSize()))
}
func withUnsafeTemporaryAllocation<T, R>(
    of type: T.Type, capacity: Int, _ body: (UnsafeMutableBufferPointer<T>) throws -> R
) rethrows -> R {
    let b = UnsafeMutableBufferPointer<T>.allocate(capacity: capacity)
    defer { b.deallocate() }
    return try body(b)
}
func withUnsafeTemporaryAllocation<R>(
    byteCount: Int, alignment: Int, _ body: (UnsafeMutableRawBufferPointer) throws -> R
) rethrows -> R {
    let b = UnsafeMutableRawBufferPointer.allocate(byteCount: byteCount, alignment: alignment)
    defer { b.deallocate() }
    return try body(b)
}
func __String_withUTF8<R>(_ s: inout String, _ body: (UnsafeBufferPointer<UInt8>) throws -> R) rethrows -> R {
    return try __Array_withUnsafeBufferPointer(s.utf8, body)
}
func __String_init(
    unsafeUninitializedCapacity capacity: Int,
    initializingUTF8With initializer: (UnsafeMutableBufferPointer<UInt8>) throws -> Int
) rethrows -> String {
    let b = UnsafeMutableBufferPointer<UInt8>.allocate(capacity: capacity)
    defer { b.deallocate() }
    let count = try initializer(b)
    return String(decoding: (0..<count).map { b[$0] }, as: UTF8.self)
}
extension ArraySlice {
    func withUnsafeBufferPointer<R>(_ body: (UnsafeBufferPointer<Element>) throws -> R) rethrows -> R {
        return try __Array_withUnsafeBufferPointer(Array(self), body)
    }
    mutating func withUnsafeMutableBufferPointer<R>(
        _ body: (inout UnsafeMutableBufferPointer<Element>) throws -> R
    ) rethrows -> R {
        var all = Array(self)
        defer {
            for (k, x) in all.enumerated() {
                self[startIndex + k] = x
            }
        }
        return try __Array_withUnsafeMutableBufferPointer(&all, body)
    }
}
func __Array_init<T>(
    unsafeUninitializedCapacity capacity: Int,
    initializingWith initializer: (inout UnsafeMutableBufferPointer<T>, inout Int) throws -> Void
) rethrows -> [T] {
    var b = UnsafeMutableBufferPointer<T>.allocate(capacity: capacity)
    defer { b.deallocate() }
    var count = 0
    try initializer(&b, &count)
    return (0..<count).map { b[$0] }
}
