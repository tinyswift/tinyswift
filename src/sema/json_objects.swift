// Foundation's `JSONSerialization`: JSON as dictionaries, arrays, texts,
// `NSNull` and numbers, which are of the type that a cast asks for.
final class NSNull: Equatable, CustomStringConvertible, @unchecked Sendable {
    var description: String { return "<null>" }
    static func == (a: NSNull, b: NSNull) -> Bool { return true }
}
struct __JSONNumber: Equatable, CustomStringConvertible {
    let text: String
    let double: Double
    init(_ text: String) {
        self.text = text
        double = Double(text) ?? 0
    }
    var int: Int? { return Int(text) ?? Int(exactly: double) }
    var description: String {
        if let n = int {
            return String(n)
        }
        return "\(double)"
    }
    static func == (a: __JSONNumber, b: __JSONNumber) -> Bool { return a.double == b.double }
}
// `x as? T` for such a number.
func __tsJSONNumber<T: BinaryInteger>(_ x: __JSONNumber, _ type: T.Type) -> T? {
    guard let n = x.int else { return nil }
    return T(exactly: n)
}
func __tsJSONNumber(_ x: __JSONNumber, _ type: Double.Type) -> Double? { return x.double }
func __tsJSONNumber(_ x: __JSONNumber, _ type: Float.Type) -> Float? { return Float(x.double) }
func __tsJSONObject(_ v: __JSONValue) -> Any {
    switch v {
    case .null: return NSNull()
    case .bool(let b): return b
    case .number(let n): return __JSONNumber(n)
    case .string(let s): return s
    case .array(let all):
        var out: [Any] = []
        for x in all {
            out.append(__tsJSONObject(x))
        }
        return out
    case .object(let all):
        var out: [String: Any] = [:]
        for (k, x) in all {
            out[k] = __tsJSONObject(x)
        }
        return out
    }
}
// Adds `x` as JSON to `out`. Whether it is something that JSON has.
func __tsWriteJSON(_ x: Any, _ out: inout String, _ options: JSONSerialization.WritingOptions, _ depth: Int) -> Bool {
    let pretty = options.contains(.prettyPrinted)
    if let s = x as? String {
        __jsonString(&out, s, !options.contains(.withoutEscapingSlashes))
    } else if let b = x as? Bool {
        out += b ? "true" : "false"
    } else if let n = x as? __JSONNumber {
        out += n.description
    } else if let n = x as? Int {
        out += String(n)
    } else if let d = x as? Double {
        guard d.isFinite else { return false }
        out += d == d.rounded() && abs(d) < 1e15 ? String(Int(d)) : "\(d)"
    } else if x is NSNull {
        out += "null"
    } else if let all = x as? [String: Any] {
        out += "{"
        var first = true
        for (k, v) in options.contains(.sortedKeys) ? all.sorted(by: { $0.key < $1.key }) : Array(all) {
            if !first {
                out += ","
            }
            first = false
            if pretty {
                __jsonLine(&out, depth + 1)
            }
            __jsonString(&out, k, !options.contains(.withoutEscapingSlashes))
            out += pretty ? " : " : ":"
            if !__tsWriteJSON(v, &out, options, depth + 1) {
                return false
            }
        }
        if pretty {
            __jsonLine(&out, depth)
        }
        out += "}"
    } else if let all = x as? [Any] {
        out += "["
        var first = true
        for v in all {
            if !first {
                out += ","
            }
            first = false
            if pretty {
                __jsonLine(&out, depth + 1)
            }
            if !__tsWriteJSON(v, &out, options, depth + 1) {
                return false
            }
        }
        if pretty {
            __jsonLine(&out, depth)
        }
        out += "]"
    } else {
        return false
    }
    return true
}
enum JSONSerialization {
    struct ReadingOptions: OptionSet, Sendable {
        let rawValue: UInt
        static let mutableContainers = ReadingOptions(rawValue: 1)
        static let mutableLeaves = ReadingOptions(rawValue: 2)
        static let fragmentsAllowed = ReadingOptions(rawValue: 4)
        static let allowFragments = ReadingOptions(rawValue: 4)
    }
    struct WritingOptions: OptionSet, Sendable {
        let rawValue: UInt
        static let prettyPrinted = WritingOptions(rawValue: 1)
        static let sortedKeys = WritingOptions(rawValue: 2)
        static let fragmentsAllowed = WritingOptions(rawValue: 4)
        static let withoutEscapingSlashes = WritingOptions(rawValue: 8)
    }
    static func jsonObject(with data: Data, options: ReadingOptions = []) throws -> Any {
        let value = try __jsonParse(String(decoding: data, as: UTF8.self))
        switch value {
        case .array, .object: break
        default:
            if !options.contains(.fragmentsAllowed) {
                throw __JSONSyntaxError(message: "JSON text did not start with array or object and option to allow fragments not set.")
            }
        }
        return __tsJSONObject(value)
    }
    static func isValidJSONObject(_ object: Any) -> Bool {
        var out = ""
        return (object is [Any] || object is [String: Any]) && __tsWriteJSON(object, &out, [], 0)
    }
    static func data(withJSONObject object: Any, options: WritingOptions = []) throws -> Data {
        var out = ""
        guard __tsWriteJSON(object, &out, options, 0) else {
            fatalError("Invalid type in JSON write")
        }
        return Data(out.utf8)
    }
}
