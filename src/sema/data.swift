// Foundation's `Data`. A part of one keeps the indices it had there.
struct Data: Hashable, CustomStringConvertible, CustomDebugStringConvertible, Sendable {
    struct Base64EncodingOptions: OptionSet {
        let rawValue: Int
    }
    struct Base64DecodingOptions: OptionSet {
        let rawValue: Int
        static let ignoreUnknownCharacters = Data.Base64DecodingOptions(rawValue: 1)
    }
    var __bytes: [UInt8]
    private(set) var startIndex = 0
    init() {
        __bytes = []
    }
    init(_ elements: [UInt8]) {
        __bytes = elements
    }
    init(repeating repeatedValue: UInt8, count: Int) {
        __bytes = [UInt8](repeating: repeatedValue, count: count)
    }
    init(count: Int) {
        __bytes = [UInt8](repeating: 0, count: count)
    }
    init(capacity: Int) {
        __bytes = []
        __bytes.reserveCapacity(capacity)
    }
    init(__bytes: [UInt8], __from: Int) {
        self.__bytes = __bytes
        startIndex = __from
    }
    init?(base64Encoded text: String, options: Data.Base64DecodingOptions = []) {
        guard let bytes = __tsFromBase64(Array(text.utf8), options.rawValue == 1) else {
            return nil
        }
        __bytes = bytes
    }
    init?(base64Encoded data: Data, options: Data.Base64DecodingOptions = []) {
        guard let bytes = __tsFromBase64(data.__bytes, options.rawValue == 1) else {
            return nil
        }
        __bytes = bytes
    }
    var endIndex: Int {
        return startIndex + __bytes.count
    }
    var count: Int {
        return __bytes.count
    }
    var isEmpty: Bool {
        return __bytes.isEmpty
    }
    var description: String {
        return __bytes.count == 1 ? "1 byte" : "\(__bytes.count) bytes"
    }
    var debugDescription: String {
        return description
    }
    subscript(index: Int) -> UInt8 {
        get {
            return __bytes[index - startIndex]
        }
        set {
            __bytes[index - startIndex] = newValue
        }
    }
    subscript(bounds: Range<Int>) -> Data {
        get {
            let part = __bytes[(bounds.lowerBound - startIndex)..<(bounds.upperBound - startIndex)]
            return Data(__bytes: Array(part), __from: bounds.lowerBound)
        }
        set {
            replaceSubrange(bounds, with: newValue)
        }
    }
    mutating func append(_ byte: UInt8) {
        __bytes.append(byte)
    }
    mutating func append(_ other: Data) {
        __bytes.append(contentsOf: other.__bytes)
    }
    mutating func append(contentsOf bytes: [UInt8]) {
        __bytes.append(contentsOf: bytes)
    }
    mutating func reserveCapacity(_ n: Int) {
        __bytes.reserveCapacity(n)
    }
    mutating func replaceSubrange(_ bounds: Range<Int>, with data: Data) {
        let (from, to) = (bounds.lowerBound - startIndex, bounds.upperBound - startIndex)
        __bytes.replaceSubrange(from..<to, with: data.__bytes)
    }
    // (What is left is a slice, which keeps its indices.)
    @discardableResult
    mutating func removeFirst() -> UInt8 {
        precondition(!__bytes.isEmpty, "Can't remove items from an empty collection")
        startIndex += 1
        return __bytes.removeFirst()
    }
    mutating func removeFirst(_ k: Int) {
        precondition(k >= 0 && k <= __bytes.count, "Can't remove more items from a collection than it contains")
        startIndex += k
        __bytes.removeFirst(k)
    }
    mutating func removeAll(where shouldBeRemoved: (UInt8) throws -> Bool) rethrows {
        try __bytes.removeAll(where: shouldBeRemoved)
    }
    mutating func resetBytes(in range: Range<Int>) {
        for i in range {
            self[i] = 0
        }
    }
    func subdata(in range: Range<Int>) -> Data {
        return Data(Array(__bytes[(range.lowerBound - startIndex)..<(range.upperBound - startIndex)]))
    }
    func base64EncodedString(options: Data.Base64EncodingOptions = []) -> String {
        return __tsBase64(__bytes)
    }
    func base64EncodedData(options: Data.Base64EncodingOptions = []) -> Data {
        return Data(Array(__tsBase64(__bytes).utf8))
    }
    static func == (a: Data, b: Data) -> Bool {
        return a.__bytes == b.__bytes
    }
    func hash(into hasher: inout Hasher) {
        hasher.combine(__bytes)
    }
}
func __tsBase64(_ bytes: [UInt8]) -> String {
    let digits = Array("ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/".utf8)
    var out: [UInt8] = []
    out.reserveCapacity((bytes.count + 2) / 3 * 4)
    var i = 0
    while i < bytes.count {
        let left = bytes.count - i
        let a = Int(bytes[i]) << 16
        let b = left > 1 ? Int(bytes[i + 1]) << 8 : 0
        let c = left > 2 ? Int(bytes[i + 2]) : 0
        let n = a | b | c
        out.append(digits[n >> 18])
        out.append(digits[(n >> 12) & 63])
        out.append(left > 1 ? digits[(n >> 6) & 63] : 61)
        out.append(left > 2 ? digits[n & 63] : 61)
        i += 3
    }
    return String(decoding: out, as: UTF8.self)
}
func __tsFromBase64(_ text: [UInt8], _ lenient: Bool) -> [UInt8]? {
    var out: [UInt8] = []
    out.reserveCapacity(text.count / 4 * 3)
    var bits = 0
    var held = 0
    var ends = 0
    for c in text {
        var digit = -1
        if c >= 65 && c <= 90 {
            digit = Int(c) - 65
        } else if c >= 97 && c <= 122 {
            digit = Int(c) - 71
        } else if c >= 48 && c <= 57 {
            digit = Int(c) + 4
        } else if c == 43 {
            digit = 62
        } else if c == 47 {
            digit = 63
        } else if c == 61 && held >= 2 {
            ends += 1
            continue
        } else if lenient {
            continue
        } else {
            return nil
        }
        if ends > 0 {
            return nil
        }
        bits = bits << 6 | digit
        held += 1
        if held == 4 {
            out.append(UInt8(bits >> 16))
            out.append(UInt8((bits >> 8) & 255))
            out.append(UInt8(bits & 255))
            (bits, held) = (0, 0)
        }
    }
    if held == 0 {
        return ends == 0 ? out : nil
    }
    guard held + ends == 4 else {
        return nil
    }
    if held == 2 {
        out.append(UInt8(bits >> 4))
    } else {
        out.append(UInt8(bits >> 10))
        out.append(UInt8((bits >> 2) & 255))
    }
    return out
}
// Text that is not UTF-8 is none.
func __tsStringFromData(_ d: Data) -> String? {
    let text = String(decoding: d.__bytes, as: UTF8.self)
    return Array(text.utf8) == d.__bytes ? text : nil
}
func __tsDataOfString(_ s: String) -> Data? {
    return Data(Array(s.utf8))
}
func __tsStringDecoding(_ d: Data) -> String {
    return String(decoding: d.__bytes, as: UTF8.self)
}
