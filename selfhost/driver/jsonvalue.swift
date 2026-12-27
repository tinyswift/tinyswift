// JSON values of any shape, for the messages of the language server and the
// tool server. Ported from src/json.rs.

indirect enum JSONValue {
    case null
    case bool(Bool)
    case number(Double)
    case string(String)
    case array([JSONValue])
    // Its keys are in order.
    case object([JSONField])

    static func int(_ n: Int) -> JSONValue {
        return .number(Double(n))
    }

    // The value of `key` in an object.
    func get(_ key: String) -> JSONValue? {
        if case .object(let fields) = self {
            for f in fields where f.key == key {
                return f.value
            }
        }
        return nil
    }

    // Follows a path of keys.
    func at(_ path: [String]) -> JSONValue? {
        var value = self
        for key in path {
            guard let next = value.get(key) else {
                return nil
            }
            value = next
        }
        return value
    }

    var text: String? {
        if case .string(let s) = self {
            return s
        }
        return nil
    }

    // A whole number, no further from 0 than `Int` can tell exactly.
    var integer: Int? {
        if case .number(let n) = self, n == n.rounded(.towardZero) {
            return Int(max(min(n, 9e15), -9e15))
        }
        return nil
    }

    var elements: [JSONValue]? {
        if case .array(let a) = self {
            return a
        }
        return nil
    }

    // The value as JSON text.
    var encoded: String {
        var parts: [String] = []
        write(&parts)
        return parts.joined(separator: "")
    }

    func write(_ out: inout [String]) {
        switch self {
        case .null:
            out.append("null")
        case .bool(let b):
            out.append(b ? "true" : "false")
        case .number(let n):
            out.append(n == n.rounded(.towardZero) && abs(n) < 9.2e18 ? String(Int(n)) : "\(n)")
        case .string(let s):
            out.append(messageString(s))
        case .array(let items):
            out.append("[")
            for i in 0..<items.count {
                if i > 0 {
                    out.append(",")
                }
                items[i].write(&out)
            }
            out.append("]")
        case .object(let fields):
            out.append("{")
            for i in 0..<fields.count {
                out.append((i > 0 ? "," : "") + messageString(fields[i].key) + ":")
                fields[i].value.write(&out)
            }
            out.append("}")
        }
    }
}

struct JSONField {
    let key: String
    let value: JSONValue

    init(_ key: String, _ value: JSONValue) {
        self.key = key
        self.value = value
    }
}

func messageString(_ s: String) -> String {
    return jsonString(s, carriageReturn: "\\r")
}

// A mistake in JSON text, and where it is.
struct JSONError: Error {
    let message: String
}

// The value that `bytes` hold.
func readJSON(_ bytes: [UInt8]) throws -> JSONValue {
    var reader = JSONReader(bytes: bytes)
    guard let value = reader.value() else {
        throw JSONError(message: reader.mistake)
    }
    reader.skipSpace()
    if reader.pos != bytes.count {
        throw JSONError(message: "trailing characters at \(reader.pos)")
    }
    return value
}

// The value that `bytes` hold, or nil if they are not JSON.
func parseJSON(_ bytes: [UInt8]) -> JSONValue? {
    return try? readJSON(bytes)
}

// Reads JSON text. Its functions return nil at a mistake, which `mistake`
// then tells.
struct JSONReader {
    let bytes: [UInt8]
    var pos = 0
    var mistake = ""

    init(bytes: [UInt8]) {
        self.bytes = bytes
    }

    // The next byte, or 0 at the end.
    var next: UInt8 {
        return pos < bytes.count ? bytes[pos] : 0
    }

    mutating func skipSpace() {
        while next == 32 || next == 9 || next == 10 || next == 13 {
            pos += 1
        }
    }

    // Skips `byte` if it comes next.
    mutating func eat(_ byte: UInt8) -> Bool {
        if next != byte {
            return false
        }
        pos += 1
        return true
    }

    // Notes that `what` is wrong at `pos`.
    mutating func wrong(_ what: String) {
        mistake = "\(what) at \(pos)"
    }

    mutating func word(_ text: String, _ value: JSONValue) -> JSONValue? {
        let start = pos
        for b in text.utf8 where !eat(b) {
            pos = start
            wrong("invalid literal")
            return nil
        }
        return value
    }

    mutating func value() -> JSONValue? {
        skipSpace()
        if pos == bytes.count {
            wrong("unexpected end")
            return nil
        }
        switch next {
        case 110:
            return word("null", .null)
        case 116:
            return word("true", .bool(true))
        case 102:
            return word("false", .bool(false))
        case 34:
            guard let s = string() else {
                return nil
            }
            return .string(s)
        case 91:
            return array()
        case 123:
            return object()
        default:
            return number()
        }
    }

    mutating func number() -> JSONValue? {
        let start = pos
        // Digits, `+`, `-`, `.`, `e` and `E`.
        while (next >= 48 && next <= 57) || next == 43 || next == 45 || next == 46 || next == 101 || next == 69 {
            pos += 1
        }
        guard start < pos, let n = Double(String(decoding: Array(bytes[start..<pos]), as: UTF8.self)) else {
            wrong("invalid number")
            return nil
        }
        return .number(n)
    }

    mutating func array() -> JSONValue? {
        pos += 1
        var items: [JSONValue] = []
        skipSpace()
        if eat(93) {
            return .array(items)
        }
        while true {
            guard let v = value() else {
                return nil
            }
            items.append(v)
            skipSpace()
            if eat(93) {
                return .array(items)
            }
            if !eat(44) {
                wrong("expected ',' or ']'")
                return nil
            }
        }
    }

    mutating func object() -> JSONValue? {
        pos += 1
        var fields: [JSONField] = []
        skipSpace()
        if eat(125) {
            return .object(fields)
        }
        while true {
            skipSpace()
            if next != 34 {
                wrong("expected a key")
                return nil
            }
            guard let key = string() else {
                return nil
            }
            skipSpace()
            if !eat(58) {
                wrong("expected ':'")
                return nil
            }
            guard let v = value() else {
                return nil
            }
            fields.append(JSONField(key, v))
            skipSpace()
            if eat(125) {
                return .object(fields)
            }
            if !eat(44) {
                wrong("expected ',' or '}'")
                return nil
            }
        }
    }

    // Four hexadecimal digits.
    mutating func hex4() -> Int? {
        var v = 0
        let start = pos
        pos += 4
        for i in start..<pos {
            guard i < bytes.count, let d = hexDigit(bytes[i]) else {
                wrong("invalid \\u escape")
                return nil
            }
            v = v * 16 + d
        }
        return v
    }

    mutating func string() -> String? {
        pos += 1
        var out: [UInt8] = []
        while pos < bytes.count {
            let c = bytes[pos]
            pos += 1
            if c == 34 {
                return String(decoding: out, as: UTF8.self)
            }
            if c != 92 {
                out.append(c)
                continue
            }
            if pos == bytes.count {
                break
            }
            let e = bytes[pos]
            pos += 1
            switch e {
            case 110:
                out.append(10)
            case 116:
                out.append(9)
            case 114:
                out.append(13)
            case 98:
                out.append(8)
            case 102:
                out.append(12)
            case 117:
                guard var u = hex4() else {
                    return nil
                }
                if u >= 0xD800 && u < 0xDC00 && next == 92 && pos + 1 < bytes.count && bytes[pos + 1] == 117 {
                    // The second half of a surrogate pair.
                    pos += 2
                    guard let low = hex4() else {
                        return nil
                    }
                    u = 0x10000 + ((u - 0xD800) << 10) + ((low - 0xDC00) & 0x3FF)
                }
                let scalar = Unicode.Scalar(UInt32(u)) ?? Unicode.Scalar(0xFFFD)!
                out += Array(String(Character(scalar)).utf8)
            default:
                out.append(e)
            }
        }
        wrong("unterminated string")
        return nil
    }
}

// The value of a hexadecimal digit, or nil.
func hexDigit(_ b: UInt8) -> Int? {
    if b >= 48 && b <= 57 {
        return Int(b) - 48
    }
    let lower = b | 32
    return lower >= 97 && lower <= 102 ? Int(lower) - 87 : nil
}
