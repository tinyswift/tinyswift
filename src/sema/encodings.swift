// Foundation's `String.Encoding`, for the programs that name others than
// UTF-8.
struct __StringEncoding: RawRepresentable, Hashable, Sendable {
    let rawValue: UInt
    init(rawValue: UInt) { self.rawValue = rawValue }
    static let ascii = __StringEncoding(rawValue: 1)
    static let utf8 = __StringEncoding(rawValue: 4)
    static let isoLatin1 = __StringEncoding(rawValue: 5)
    static let windowsCP1252 = __StringEncoding(rawValue: 12)
    static let utf16 = __StringEncoding(rawValue: 10)
    static let unicode = __StringEncoding(rawValue: 10)
    static let utf16BigEndian = __StringEncoding(rawValue: 0x9000_0100)
    static let utf16LittleEndian = __StringEncoding(rawValue: 0x9400_0100)
    static let utf32 = __StringEncoding(rawValue: 0x8c00_0100)
    static let utf32BigEndian = __StringEncoding(rawValue: 0x9800_0100)
    static let utf32LittleEndian = __StringEncoding(rawValue: 0x9c00_0100)

    // How many bytes a unit of UTF-16 or UTF-32 takes, or 1.
    var __width: Int {
        switch self {
        case .utf16, .utf16BigEndian, .utf16LittleEndian: return 2
        case .utf32, .utf32BigEndian, .utf32LittleEndian: return 4
        default: return 1
        }
    }
}
// What the bytes from 128 to 159 are in Windows' code page, 0 for none.
func __Windows_scalars() -> [UInt32] {
    return [
        0x20AC, 0, 0x201A, 0x0192, 0x201E, 0x2026, 0x2020, 0x2021, 0x02C6, 0x2030, 0x0160, 0x2039, 0x0152, 0, 0x017D, 0,
        0, 0x2018, 0x2019, 0x201C, 0x201D, 0x2022, 0x2013, 0x2014, 0x02DC, 0x2122, 0x0161, 0x203A, 0x0153, 0, 0x017E,
        0x0178,
    ]
}
func __String_data(
    _ s: String, using encoding: __StringEncoding, allowLossyConversion: Bool = false
) -> Data? {
    if encoding == .utf8 {
        return Data(Array(s.utf8))
    }
    var out: [UInt8] = []
    let width = encoding.__width
    if width > 1 {
        let big = encoding == .utf16BigEndian || encoding == .utf32BigEndian
        var units = width == 2 ? s.utf16.map { UInt32($0) } : s.unicodeScalars.map { $0.value }
        if encoding == .utf16 || encoding == .utf32 {
            units.insert(0xFEFF, at: 0)
        }
        for u in units {
            for k in 0..<width {
                out.append(UInt8(u >> UInt32((big ? width - 1 - k : k) * 8) & 255))
            }
        }
        return Data(out)
    }
    for c in s.unicodeScalars {
        let v = c.value
        if v < 128 || v < 256 && (encoding == .isoLatin1 || encoding == .windowsCP1252 && v >= 160) {
            out.append(UInt8(v))
        } else if encoding == .windowsCP1252, let i = __Windows_scalars().firstIndex(of: v) {
            out.append(UInt8(i + 128))
        } else if allowLossyConversion {
            out.append(63)
        } else {
            return nil
        }
    }
    return Data(out)
}
func __String_lengthOfBytes(_ s: String, using encoding: __StringEncoding) -> Int {
    guard let d = __String_data(s, using: encoding) else {
        return 0
    }
    return d.count - (encoding == .utf16 ? 2 : encoding == .utf32 ? 4 : 0)
}
func __String_canBeConverted(_ s: String, to encoding: __StringEncoding) -> Bool {
    return __String_data(s, using: encoding) != nil
}
func __tsDecoded(_ bytes: [UInt8], _ encoding: __StringEncoding) -> String? {
    let width = encoding.__width
    if width > 1 {
        if bytes.count % width != 0 {
            return nil
        }
        var big = encoding == .utf16BigEndian || encoding == .utf32BigEndian
        var units: [UInt32] = []
        for at in stride(from: 0, to: bytes.count, by: width) {
            var u: UInt32 = 0
            for k in 0..<width {
                u = u << 8 | UInt32(bytes[at + (big ? k : width - 1 - k)])
            }
            if at == 0 && (encoding == .utf16 || encoding == .utf32) {
                if u == 0xFEFF {
                    continue
                }
                if u == (width == 2 ? 0xFFFE : 0xFFFE_0000) {
                    big = true
                    continue
                }
            }
            units.append(u)
        }
        if width == 2 {
            return String(validating: units.map { UInt16($0) }, as: UTF16.self)
        }
        return String(validating: units, as: UTF32.self)
    }
    if encoding == .utf8 {
        return String(validating: bytes, as: UTF8.self)
    }
    var out = ""
    for b in bytes {
        var v = UInt32(b)
        if b >= 128 && b < 160 && encoding == .windowsCP1252 {
            v = __Windows_scalars()[Int(b) - 128]
        }
        if v == 0 && b != 0 || b > 127 && encoding == .ascii {
            return nil
        }
        out.append(Character(Unicode.Scalar(v)!))
    }
    return out
}
func __String_init<S: Sequence>(bytes: S, encoding: __StringEncoding) -> String? where S.Element == UInt8 {
    return __tsDecoded(Array(bytes), encoding)
}
func __String_init(data: Data, encoding: __StringEncoding) -> String? { return __tsDecoded(data.__bytes, encoding) }
func __tsContentsOfFileIn(_ path: String, _ encoding: __StringEncoding) throws -> String {
    return try __tsContentsOfURLIn(URL(fileURLWithPath: path), encoding)
}
func __tsContentsOfURLIn(_ url: URL, _ encoding: __StringEncoding) throws -> String {
    guard let text = __tsDecoded(try Data(contentsOf: url).__bytes, encoding) else {
        throw __FoundationError(path: url.path)
    }
    return text
}
func __tsWriteStringIn(_ s: String, _ path: String, _ encoding: __StringEncoding) throws {
    try __tsWriteStringToIn(s, URL(fileURLWithPath: path), encoding)
}
func __tsWriteStringToIn(_ s: String, _ url: URL, _ encoding: __StringEncoding) throws {
    guard let data = __String_data(s, using: encoding) else {
        throw __FoundationError(path: url.path)
    }
    try data.write(to: url)
}
