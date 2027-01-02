// `Codable` and what `encode(to:)` and `init(from:)` work with. The library's
// one encoder and decoder are those of JSON: `__JSONNode` and `__JSONReader`.
protocol CodingKey: CustomStringConvertible {
    var stringValue: String { get }
    var intValue: Int? { get }
    init?(stringValue: String)
    init?(intValue: Int)
}
extension CodingKey {
    var description: String {
        let n = intValue == nil ? "nil" : "\(intValue!)"
        return "\(Self.self)(stringValue: \"\(stringValue)\", intValue: \(n))"
    }
}
// A type whose values are the names of an object's values when they are the
// keys of a dictionary. (A type that conforms has an `init?(codingKey:)`.)
protocol CodingKeyRepresentable {
    var codingKey: any CodingKey { get }
}
extension CodingKeyRepresentable where Self: RawRepresentable, Self.RawValue == String {
    var codingKey: any CodingKey { __CodingIndex(name: rawValue) }
    init?<T: CodingKey>(codingKey: T) { self.init(rawValue: codingKey.stringValue) }
}
extension CodingKeyRepresentable where Self: RawRepresentable, Self.RawValue == Int {
    var codingKey: any CodingKey { __CodingIndex(index: rawValue) }
    init?<T: CodingKey>(codingKey: T) {
        guard let n = codingKey.intValue ?? Int(codingKey.stringValue) else { return nil }
        self.init(rawValue: n)
    }
}
protocol Encodable {
    func encode(to encoder: any Encoder) throws
}
protocol Decodable {
    init(from decoder: any Decoder) throws
}
protocol Codable: Encodable, Decodable {}

enum EncodingError: Error {
    struct Context {
        let codingPath: [any CodingKey]
        let debugDescription: String
        let underlyingError: (any Error)?
        init(codingPath: [any CodingKey], debugDescription: String, underlyingError: (any Error)? = nil) {
            self.codingPath = codingPath
            self.debugDescription = debugDescription
            self.underlyingError = underlyingError
        }
    }
    case invalidValue(Any, EncodingError.Context)
}
enum DecodingError: Error {
    struct Context {
        let codingPath: [any CodingKey]
        let debugDescription: String
        let underlyingError: (any Error)?
        init(codingPath: [any CodingKey], debugDescription: String, underlyingError: (any Error)? = nil) {
            self.codingPath = codingPath
            self.debugDescription = debugDescription
            self.underlyingError = underlyingError
        }
    }
    case typeMismatch(Any.Type, DecodingError.Context)
    case valueNotFound(Any.Type, DecodingError.Context)
    case keyNotFound(any CodingKey, DecodingError.Context)
    case dataCorrupted(DecodingError.Context)

    static func dataCorruptedError<K: CodingKey>(
        forKey key: K, in container: KeyedDecodingContainer<K>, debugDescription: String
    ) -> DecodingError {
        let path: [any CodingKey] = container.codingPath + [key]
        return .dataCorrupted(DecodingError.Context(codingPath: path, debugDescription: debugDescription))
    }
    static func dataCorruptedError(
        in container: any UnkeyedDecodingContainer, debugDescription: String
    ) -> DecodingError {
        return .dataCorrupted(
            DecodingError.Context(codingPath: container.codingPath, debugDescription: debugDescription))
    }
    static func dataCorruptedError(
        in container: any SingleValueDecodingContainer, debugDescription: String
    ) -> DecodingError {
        return .dataCorrupted(
            DecodingError.Context(codingPath: container.codingPath, debugDescription: debugDescription))
    }
}

protocol Encoder {
    var codingPath: [any CodingKey] { get }
    func container<Key: CodingKey>(keyedBy type: Key.Type) -> KeyedEncodingContainer<Key>
    func unkeyedContainer() -> any UnkeyedEncodingContainer
    func singleValueContainer() -> any SingleValueEncodingContainer
}
protocol SingleValueEncodingContainer {
    var codingPath: [any CodingKey] { get }
    mutating func encodeNil() throws
    mutating func encode<T: Encodable>(_ value: T) throws
}
protocol UnkeyedEncodingContainer {
    var codingPath: [any CodingKey] { get }
    var count: Int { get }
    mutating func encodeNil() throws
    mutating func encode<T: Encodable>(_ value: T) throws
    mutating func nestedContainer<NestedKey: CodingKey>(
        keyedBy keyType: NestedKey.Type
    ) -> KeyedEncodingContainer<NestedKey>
    mutating func nestedUnkeyedContainer() -> any UnkeyedEncodingContainer
    mutating func superEncoder() -> any Encoder
}
extension UnkeyedEncodingContainer {
    mutating func encode<T: Sequence>(contentsOf sequence: T) throws where T.Element: Encodable {
        for x in sequence {
            try encode(x)
        }
    }
}
protocol Decoder {
    var codingPath: [any CodingKey] { get }
    func container<Key: CodingKey>(keyedBy type: Key.Type) throws -> KeyedDecodingContainer<Key>
    func unkeyedContainer() throws -> any UnkeyedDecodingContainer
    func singleValueContainer() throws -> any SingleValueDecodingContainer
}
protocol SingleValueDecodingContainer {
    var codingPath: [any CodingKey] { get }
    func decodeNil() -> Bool
    func decode<T: Decodable>(_ type: T.Type) throws -> T
}
protocol UnkeyedDecodingContainer {
    var codingPath: [any CodingKey] { get }
    var count: Int? { get }
    var isAtEnd: Bool { get }
    var currentIndex: Int { get }
    mutating func decodeNil() throws -> Bool
    mutating func decode<T: Decodable>(_ type: T.Type) throws -> T
    mutating func decodeIfPresent<T: Decodable>(_ type: T.Type) throws -> T?
    mutating func nestedContainer<NestedKey: CodingKey>(
        keyedBy type: NestedKey.Type
    ) throws -> KeyedDecodingContainer<NestedKey>
    mutating func nestedUnkeyedContainer() throws -> any UnkeyedDecodingContainer
    mutating func superDecoder() throws -> any Decoder
}

// The key of an element of an array, or of a dictionary's value.
struct __CodingIndex: CodingKey {
    // (Only made into text when something asks.)
    let _name: String?
    let intValue: Int?
    var stringValue: String { _name ?? "Index \(intValue!)" }
    init(index: Int) {
        _name = nil
        intValue = index
    }
    init(name: String) {
        _name = name
        intValue = nil
    }
    init?(stringValue: String) {
        _name = stringValue
        intValue = nil
    }
    init?(intValue: Int) {
        _name = "\(intValue)"
        self.intValue = intValue
    }
    var description: String {
        let n = intValue == nil ? "nil" : "\(intValue!)"
        return "_CodingKey(stringValue: \"\(stringValue)\", intValue: \(n))"
    }
}

// Where a value is: its key, and where what it is in is. (Not the node of
// that, which owns the ones in it.)
final class __CodingPlace {
    let outer: __CodingPlace?
    let key: any CodingKey
    init(_ outer: __CodingPlace?, _ key: any CodingKey) {
        self.outer = outer
        self.key = key
    }
}

// A JSON value that is being made, and the encoder that makes it.
final class __JSONNode: Encoder {
    let outer: __CodingPlace?
    let key: (any CodingKey)?
    // Its own place, once something in it needs that.
    var place: __CodingPlace? = nil
    let snakeCase: Bool
    // How dates are written: 0 as `Date` does, 1 in seconds since 1970, 2
    // in milliseconds, 3 as text.
    let dates: Int
    // 0: nothing yet, 1: `text`, 2: an object, 3: an array, 4: the string
    // `text`.
    var kind = 0
    var text = ""
    var keys: [String] = []
    var kids: [__JSONNode] = []

    init(_ outer: __CodingPlace?, _ key: (any CodingKey)?, snakeCase: Bool, dates: Int) {
        self.outer = outer
        self.key = key
        self.snakeCase = snakeCase
        self.dates = dates
    }
    var codingPath: [any CodingKey] {
        var path: [any CodingKey] = []
        if let k = key {
            path.append(k)
        }
        var next = outer
        while let p = next {
            path.append(p.key)
            next = p.outer
        }
        path.reverse()
        return path
    }
    // The value of `key` in this one.
    func inside(_ key: any CodingKey) -> __JSONNode {
        if place == nil, let own = self.key {
            place = __CodingPlace(outer, own)
        }
        return __JSONNode(place, key, snakeCase: snakeCase, dates: dates)
    }
    func set(_ text: String) {
        kind = 1
        self.text = text
    }
    func open(_ kind: Int) {
        if self.kind == 0 {
            self.kind = kind
        }
        precondition(self.kind == kind, "Attempt to push new container when already previously encoded at this path.")
    }
    // The value for `key`, which replaces another.
    func child(_ key: any CodingKey) -> __JSONNode {
        let node = inside(key)
        let name = snakeCase ? __jsonSnakeCase(key.stringValue) : key.stringValue
        for i in 0..<keys.count {
            if keys[i] == name {
                kids[i] = node
                return node
            }
        }
        keys.append(name)
        kids.append(node)
        return node
    }
    // One more value of a dictionary, whose keys differ.
    func entry(_ name: String) -> __JSONNode {
        let node = inside(__CodingIndex(name: name))
        keys.append(name)
        kids.append(node)
        return node
    }
    func element() -> __JSONNode {
        let node = inside(__CodingIndex(index: kids.count))
        kids.append(node)
        return node
    }
    func container<Key: CodingKey>(keyedBy type: Key.Type) -> KeyedEncodingContainer<Key> {
        open(2)
        return KeyedEncodingContainer<Key>(_node: self)
    }
    func unkeyedContainer() -> any UnkeyedEncodingContainer {
        open(3)
        return __JSONUnkeyed(node: self)
    }
    func singleValueContainer() -> any SingleValueEncodingContainer {
        return __JSONSingle(node: self)
    }
    func write(_ out: inout String, _ format: Int, _ depth: Int) {
        if kind == 1 {
            out += text
            return
        }
        if kind == 4 {
            __jsonString(&out, text, format & 8 == 0)
            return
        }
        let pretty = format & 1 != 0
        out += kind == 3 ? "[" : "{"
        var order: [Int] = []
        if format & 2 != 0 && kind == 2 {
            for i in 0..<kids.count {
                order.append(i)
            }
            let names = keys
            order.sort { names[$0] < names[$1] }
        }
        for k in 0..<kids.count {
            if k > 0 {
                out += ","
            }
            if pretty {
                __jsonLine(&out, depth + 1)
            }
            let i = order.isEmpty ? k : order[k]
            if kind != 3 {
                __jsonString(&out, keys[i], format & 8 == 0)
                out += pretty ? " : " : ":"
            }
            kids[i].write(&out, format, depth + 1)
        }
        if pretty {
            if kids.isEmpty {
                // (As Foundation: `[`, an empty line and `]`.)
                out += "\n"
            }
            __jsonLine(&out, depth)
        }
        out += kind == 3 ? "]" : "}"
    }
}
// The whole text of the JSON for `value`.
func __jsonText<T>(_ top: __JSONNode, _ value: T, _ format: Int) throws -> String {
    if top.kind == 0 {
        let text = "Top-level \(T.self) did not encode any values."
        throw EncodingError.invalidValue(value, EncodingError.Context(codingPath: [], debugDescription: text))
    }
    var out = ""
    top.write(&out, format, 0)
    return out
}
func __jsonParse(_ text: String) throws -> __JSONValue {
    var reader = __JSONText(text)
    do {
        return try reader.all()
    } catch {
        let what = "The given data was not valid JSON."
        throw DecodingError.dataCorrupted(
            DecodingError.Context(codingPath: [], debugDescription: what, underlyingError: error))
    }
}
func __jsonLine(_ out: inout String, _ depth: Int) {
    out += "\n"
    for _ in 0..<depth {
        out += "  "
    }
}
func __jsonString(_ out: inout String, _ s: String, _ slashes: Bool) {
    out += "\""
    var plain = true
    for b in s.utf8 {
        if b < 32 || b == 34 || b == 92 || (b == 47 && slashes) {
            plain = false
            break
        }
    }
    if plain {
        out += s
    } else {
        // The characters between the ones that change are added at once.
        let bytes = Array(s.utf8)
        var from = 0
        for i in 0..<bytes.count {
            let v = Int(bytes[i])
            if v == 32 || v == 33 || v > 34 && v != 92 && (v != 47 || !slashes) {
                continue
            }
            if from < i {
                out += String(decoding: Array(bytes[from..<i]), as: UTF8.self)
            }
            from = i + 1
            if v == 34 {
                out += "\\\""
            } else if v == 92 {
                out += "\\\\"
            } else if v == 47 && slashes {
                out += "\\/"
            } else if v == 10 {
                out += "\\n"
            } else if v == 13 {
                out += "\\r"
            } else if v == 9 {
                out += "\\t"
            } else if v == 8 {
                out += "\\b"
            } else if v == 12 {
                out += "\\f"
            } else {
                out += v < 16 ? "\\u000" : "\\u001"
                out += String(v % 16, radix: 16)
            }
        }
        out += String(decoding: Array(bytes[from..<bytes.count]), as: UTF8.self)
    }
    out += "\""
}
// `someName` as `some_name`.
func __jsonSnakeCase(_ s: String) -> String {
    let cs = Array(s)
    var out = ""
    for i in 0..<cs.count {
        let c = cs[i]
        if c.isUppercase {
            let after = i + 1 < cs.count && cs[i + 1].isLowercase
            if i > 0 && cs[i - 1] != "_" && (!cs[i - 1].isUppercase || after) {
                out += "_"
            }
            out += __Text_lowercased(String(c))
        } else {
            out.append(c)
        }
    }
    return out
}
// `some_name` as `someName`; underscores at the ends stay.
func __jsonCamelCase(_ s: String) -> String {
    let cs = Array(s)
    var from = 0
    while from < cs.count && cs[from] == "_" {
        from += 1
    }
    var to = cs.count
    while to > from && cs[to - 1] == "_" {
        to -= 1
    }
    var out = ""
    var parts = 0
    var start = true
    for i in 0..<cs.count {
        if i < from || i >= to {
            out.append(cs[i])
        } else if cs[i] == "_" {
            start = true
            parts += 1
        } else if parts == 0 {
            out.append(cs[i])
        } else {
            out += start ? __Text_uppercased(String(cs[i])) : __Text_lowercased(String(cs[i]))
            start = false
        }
    }
    return out
}

struct KeyedEncodingContainer<Key: CodingKey> {
    let _node: __JSONNode
    var codingPath: [any CodingKey] { return _node.codingPath }
    mutating func encodeNil(forKey key: Key) throws {
        _node.child(key).set("null")
    }
    mutating func encode<T: Encodable>(_ value: T, forKey key: Key) throws {
        try value.encode(to: _node.child(key))
    }
    mutating func encodeIfPresent<T: Encodable>(_ value: T?, forKey key: Key) throws {
        if let value {
            try value.encode(to: _node.child(key))
        }
    }
    mutating func nestedContainer<NestedKey: CodingKey>(
        keyedBy keyType: NestedKey.Type, forKey key: Key
    ) -> KeyedEncodingContainer<NestedKey> {
        let node = _node.child(key)
        node.kind = 2
        return KeyedEncodingContainer<NestedKey>(_node: node)
    }
    mutating func nestedUnkeyedContainer(forKey key: Key) -> any UnkeyedEncodingContainer {
        let node = _node.child(key)
        node.kind = 3
        return __JSONUnkeyed(node: node)
    }
    mutating func superEncoder() -> any Encoder {
        return _node.child(__CodingIndex(name: "super"))
    }
    mutating func superEncoder(forKey key: Key) -> any Encoder {
        return _node.child(key)
    }
}
struct __JSONUnkeyed: UnkeyedEncodingContainer {
    let node: __JSONNode
    var codingPath: [any CodingKey] { return node.codingPath }
    var count: Int { return node.kids.count }
    mutating func encodeNil() throws {
        node.element().set("null")
    }
    mutating func encode<T: Encodable>(_ value: T) throws {
        try value.encode(to: node.element())
    }
    mutating func nestedContainer<NestedKey: CodingKey>(
        keyedBy keyType: NestedKey.Type
    ) -> KeyedEncodingContainer<NestedKey> {
        let inner = node.element()
        inner.kind = 2
        return KeyedEncodingContainer<NestedKey>(_node: inner)
    }
    mutating func nestedUnkeyedContainer() -> any UnkeyedEncodingContainer {
        let inner = node.element()
        inner.kind = 3
        return __JSONUnkeyed(node: inner)
    }
    mutating func superEncoder() -> any Encoder {
        return node.element()
    }
}
struct __JSONSingle: SingleValueEncodingContainer {
    let node: __JSONNode
    var codingPath: [any CodingKey] { return node.codingPath }
    mutating func encodeNil() throws {
        node.set("null")
    }
    mutating func encode<T: Encodable>(_ value: T) throws {
        try value.encode(to: node)
    }
}

// A JSON value that has been read.
indirect enum __JSONValue {
    case null
    case bool(Bool)
    case number(String)
    case string(String)
    case array([__JSONValue])
    case object([String: __JSONValue])
    var what: String {
        switch self {
        case .null: return "null value"
        case .bool: return "bool"
        case .number: return "number"
        case .string: return "a string"
        case .array: return "an array"
        case .object: return "a dictionary"
        }
    }
}
final class __JSONReader: Decoder {
    let parent: __JSONReader?
    let key: (any CodingKey)?
    let camelCase: Bool
    let dates: Int
    let value: __JSONValue
    init(_ value: __JSONValue, _ parent: __JSONReader?, _ key: (any CodingKey)?, camelCase: Bool, dates: Int) {
        self.value = value
        self.parent = parent
        self.key = key
        self.camelCase = camelCase
        self.dates = dates
    }
    var codingPath: [any CodingKey] {
        var path: [any CodingKey] = []
        var node = self
        while let p = node.parent {
            path.append(node.key!)
            node = p
        }
        path.reverse()
        return path
    }
    var isNull: Bool {
        if case .null = value {
            return true
        }
        return false
    }
    func child(_ value: __JSONValue, _ key: any CodingKey) -> __JSONReader {
        return __JSONReader(value, self, key, camelCase: camelCase, dates: dates)
    }
    func mismatch(_ type: Any.Type, _ expected: String) -> DecodingError {
        if isNull {
            let text = "Cannot get value of type \(expected) -- found null value instead"
            return .valueNotFound(type, DecodingError.Context(codingPath: codingPath, debugDescription: text))
        }
        let text = "Expected to decode \(expected) but found \(value.what) instead."
        return .typeMismatch(type, DecodingError.Context(codingPath: codingPath, debugDescription: text))
    }
    func corrupted(_ text: String) -> DecodingError {
        return .dataCorrupted(DecodingError.Context(codingPath: codingPath, debugDescription: text))
    }
    func entries() throws -> [String: __JSONValue] {
        guard case .object(let all) = value else {
            throw mismatch([String: Any].self, "Dictionary<String, Any>")
        }
        return all
    }
    func elements() throws -> [__JSONValue] {
        guard case .array(let all) = value else {
            throw mismatch([Any].self, "Array<Any>")
        }
        return all
    }
    func number(_ type: Any.Type, _ name: String) throws -> String {
        guard case .number(let text) = value else {
            throw mismatch(type, name)
        }
        return text
    }
    func container<Key: CodingKey>(keyedBy type: Key.Type) throws -> KeyedDecodingContainer<Key> {
        var all = try entries()
        if camelCase {
            var named: [String: __JSONValue] = [:]
            for (k, v) in all {
                named[__jsonCamelCase(k)] = v
            }
            all = named
        }
        return KeyedDecodingContainer<Key>(_node: self, _all: all)
    }
    func unkeyedContainer() throws -> any UnkeyedDecodingContainer {
        return __JSONElements(node: self, all: try elements(), currentIndex: 0)
    }
    func singleValueContainer() throws -> any SingleValueDecodingContainer {
        return __JSONScalar(node: self)
    }
}
struct KeyedDecodingContainer<Key: CodingKey> {
    let _node: __JSONReader
    let _all: [String: __JSONValue]
    var codingPath: [any CodingKey] { return _node.codingPath }
    var allKeys: [Key] {
        var out: [Key] = []
        for name in _all.keys {
            if let k = Key(stringValue: name) {
                out.append(k)
            }
        }
        return out
    }
    func contains(_ key: Key) -> Bool {
        return _all[key.stringValue] != nil
    }
    func _reader(_ key: Key) throws -> __JSONReader {
        guard let v = _all[key.stringValue] else {
            let text = "No value associated with key \(key) (\"\(key.stringValue)\")."
            throw DecodingError.keyNotFound(
                key, DecodingError.Context(codingPath: _node.codingPath, debugDescription: text))
        }
        return _node.child(v, key)
    }
    func decodeNil(forKey key: Key) throws -> Bool {
        return try _reader(key).isNull
    }
    func decode<T: Decodable>(_ type: T.Type, forKey key: Key) throws -> T {
        return try T(from: _reader(key))
    }
    func decodeIfPresent<T: Decodable>(_ type: T.Type, forKey key: Key) throws -> T? {
        guard let v = _all[key.stringValue] else {
            return nil
        }
        if case .null = v {
            return nil
        }
        return try T(from: _node.child(v, key))
    }
    // The same for the members that the compiler writes, which know the type
    // from what they set.
    func __get<T: Decodable>(_ key: Key) throws -> T {
        return try T(from: _reader(key))
    }
    func __getIfPresent<T: Decodable>(_ key: Key) throws -> T? {
        guard let v = _all[key.stringValue] else {
            return nil
        }
        if case .null = v {
            return nil
        }
        return try T(from: _node.child(v, key))
    }
    func nestedContainer<NestedKey: CodingKey>(
        keyedBy type: NestedKey.Type, forKey key: Key
    ) throws -> KeyedDecodingContainer<NestedKey> {
        return try _reader(key).container(keyedBy: type)
    }
    func nestedUnkeyedContainer(forKey key: Key) throws -> any UnkeyedDecodingContainer {
        return try _reader(key).unkeyedContainer()
    }
    func superDecoder() throws -> any Decoder {
        return _node.child(_all["super"] ?? .null, __CodingIndex(name: "super"))
    }
    func superDecoder(forKey key: Key) throws -> any Decoder {
        return _node.child(_all[key.stringValue] ?? .null, key)
    }
}
struct __JSONElements: UnkeyedDecodingContainer {
    let node: __JSONReader
    let all: [__JSONValue]
    var currentIndex: Int
    var codingPath: [any CodingKey] { return node.codingPath }
    var count: Int? { return all.count }
    var isAtEnd: Bool { return currentIndex >= all.count }
    mutating func next(_ type: Any.Type) throws -> __JSONReader {
        let key = __CodingIndex(index: currentIndex)
        if currentIndex >= all.count {
            let path: [any CodingKey] = node.codingPath + [key]
            throw DecodingError.valueNotFound(
                type, DecodingError.Context(codingPath: path, debugDescription: "Unkeyed container is at end."))
        }
        currentIndex += 1
        return node.child(all[currentIndex - 1], key)
    }
    mutating func decodeNil() throws -> Bool {
        let node = try next(Any.self)
        if !node.isNull {
            currentIndex -= 1
        }
        return node.isNull
    }
    mutating func decode<T: Decodable>(_ type: T.Type) throws -> T {
        return try T(from: next(type))
    }
    mutating func decodeIfPresent<T: Decodable>(_ type: T.Type) throws -> T? {
        if isAtEnd {
            return nil
        }
        let node = try next(type)
        return node.isNull ? nil : try T(from: node)
    }
    mutating func nestedContainer<NestedKey: CodingKey>(
        keyedBy type: NestedKey.Type
    ) throws -> KeyedDecodingContainer<NestedKey> {
        return try next(type).container(keyedBy: type)
    }
    mutating func nestedUnkeyedContainer() throws -> any UnkeyedDecodingContainer {
        return try next([Any].self).unkeyedContainer()
    }
    mutating func superDecoder() throws -> any Decoder {
        return try next([Any].self)
    }
}
struct __JSONScalar: SingleValueDecodingContainer {
    let node: __JSONReader
    var codingPath: [any CodingKey] { return node.codingPath }
    func decodeNil() -> Bool {
        return node.isNull
    }
    func decode<T: Decodable>(_ type: T.Type) throws -> T {
        return try T(from: node)
    }
}

// What the types of the library are in JSON.
extension Bool: Encodable, Decodable {
    func encode(to encoder: any Encoder) throws {
        __jsonNode(encoder).set(self ? "true" : "false")
    }
    init(from decoder: any Decoder) throws {
        let node = __jsonReader(decoder)
        guard case .bool(let b) = node.value else {
            throw node.mismatch(Bool.self, "Bool")
        }
        self = b
    }
}
extension String: Encodable, Decodable {
    func encode(to encoder: any Encoder) throws {
        let node = __jsonNode(encoder)
        node.kind = 4
        node.text = self
    }
    init(from decoder: any Decoder) throws {
        let node = __jsonReader(decoder)
        guard case .string(let s) = node.value else {
            throw node.mismatch(String.self, "String")
        }
        self = s
    }
}
extension Int: Encodable, Decodable {
    func encode(to encoder: any Encoder) throws {
        __jsonNode(encoder).set("\(self)")
    }
    init(from decoder: any Decoder) throws {
        let node = __jsonReader(decoder)
        let text = try node.number(Int.self, "Int")
        if let n = Int(text) {
            self = n
        } else if let d = Double(text), d == d.rounded(), let n = Int(exactly: d) {
            self = n
        } else {
            throw node.corrupted("Number \(text) is not representable in Swift.")
        }
    }
}
extension Int8: Encodable, Decodable {
    func encode(to encoder: any Encoder) throws {
        __jsonNode(encoder).set("\(self)")
    }
    init(from decoder: any Decoder) throws {
        let node = __jsonReader(decoder)
        let text = try node.number(Int8.self, "Int8")
        if let n = Int8(text) {
            self = n
        } else if let d = Double(text), d == d.rounded(), let n = Int8(exactly: d) {
            self = n
        } else {
            throw node.corrupted("Number \(text) is not representable in Swift.")
        }
    }
}
extension Int16: Encodable, Decodable {
    func encode(to encoder: any Encoder) throws {
        __jsonNode(encoder).set("\(self)")
    }
    init(from decoder: any Decoder) throws {
        let node = __jsonReader(decoder)
        let text = try node.number(Int16.self, "Int16")
        if let n = Int16(text) {
            self = n
        } else if let d = Double(text), d == d.rounded(), let n = Int16(exactly: d) {
            self = n
        } else {
            throw node.corrupted("Number \(text) is not representable in Swift.")
        }
    }
}
extension Int32: Encodable, Decodable {
    func encode(to encoder: any Encoder) throws {
        __jsonNode(encoder).set("\(self)")
    }
    init(from decoder: any Decoder) throws {
        let node = __jsonReader(decoder)
        let text = try node.number(Int32.self, "Int32")
        if let n = Int32(text) {
            self = n
        } else if let d = Double(text), d == d.rounded(), let n = Int32(exactly: d) {
            self = n
        } else {
            throw node.corrupted("Number \(text) is not representable in Swift.")
        }
    }
}
extension Int64: Encodable, Decodable {
    func encode(to encoder: any Encoder) throws {
        __jsonNode(encoder).set("\(self)")
    }
    init(from decoder: any Decoder) throws {
        let node = __jsonReader(decoder)
        let text = try node.number(Int64.self, "Int64")
        if let n = Int64(text) {
            self = n
        } else if let d = Double(text), d == d.rounded(), let n = Int64(exactly: d) {
            self = n
        } else {
            throw node.corrupted("Number \(text) is not representable in Swift.")
        }
    }
}
extension UInt: Encodable, Decodable {
    func encode(to encoder: any Encoder) throws {
        __jsonNode(encoder).set("\(self)")
    }
    init(from decoder: any Decoder) throws {
        let node = __jsonReader(decoder)
        let text = try node.number(UInt.self, "UInt")
        if let n = UInt(text) {
            self = n
        } else if let d = Double(text), d == d.rounded(), let n = UInt(exactly: d) {
            self = n
        } else {
            throw node.corrupted("Number \(text) is not representable in Swift.")
        }
    }
}
extension UInt8: Encodable, Decodable {
    func encode(to encoder: any Encoder) throws {
        __jsonNode(encoder).set("\(self)")
    }
    init(from decoder: any Decoder) throws {
        let node = __jsonReader(decoder)
        let text = try node.number(UInt8.self, "UInt8")
        if let n = UInt8(text) {
            self = n
        } else if let d = Double(text), d == d.rounded(), let n = UInt8(exactly: d) {
            self = n
        } else {
            throw node.corrupted("Number \(text) is not representable in Swift.")
        }
    }
}
extension UInt16: Encodable, Decodable {
    func encode(to encoder: any Encoder) throws {
        __jsonNode(encoder).set("\(self)")
    }
    init(from decoder: any Decoder) throws {
        let node = __jsonReader(decoder)
        let text = try node.number(UInt16.self, "UInt16")
        if let n = UInt16(text) {
            self = n
        } else if let d = Double(text), d == d.rounded(), let n = UInt16(exactly: d) {
            self = n
        } else {
            throw node.corrupted("Number \(text) is not representable in Swift.")
        }
    }
}
extension UInt32: Encodable, Decodable {
    func encode(to encoder: any Encoder) throws {
        __jsonNode(encoder).set("\(self)")
    }
    init(from decoder: any Decoder) throws {
        let node = __jsonReader(decoder)
        let text = try node.number(UInt32.self, "UInt32")
        if let n = UInt32(text) {
            self = n
        } else if let d = Double(text), d == d.rounded(), let n = UInt32(exactly: d) {
            self = n
        } else {
            throw node.corrupted("Number \(text) is not representable in Swift.")
        }
    }
}
extension UInt64: Encodable, Decodable {
    func encode(to encoder: any Encoder) throws {
        __jsonNode(encoder).set("\(self)")
    }
    init(from decoder: any Decoder) throws {
        let node = __jsonReader(decoder)
        let text = try node.number(UInt64.self, "UInt64")
        if let n = UInt64(text) {
            self = n
        } else if let d = Double(text), d == d.rounded(), let n = UInt64(exactly: d) {
            self = n
        } else {
            throw node.corrupted("Number \(text) is not representable in Swift.")
        }
    }
}
extension Double: Encodable, Decodable {
    func encode(to encoder: any Encoder) throws {
        let node = __jsonNode(encoder)
        if isNaN || isInfinite {
            let text = "Unable to encode Double.\(isNaN ? "nan" : self < 0 ? "-infinity" : "infinity") directly in JSON."
            throw EncodingError.invalidValue(
                self, EncodingError.Context(codingPath: node.codingPath, debugDescription: text))
        }
        let text = "\(self)"
        node.set(text.hasSuffix(".0") ? __jsonWhole(text) : text)
    }
    init(from decoder: any Decoder) throws {
        let node = __jsonReader(decoder)
        let text = try node.number(Double.self, "Double")
        guard let d = Double(text) else {
            throw node.corrupted("Number \(text) is not representable in Swift.")
        }
        self = d
    }
}
extension Float: Encodable, Decodable {
    func encode(to encoder: any Encoder) throws {
        let node = __jsonNode(encoder)
        if isNaN || isInfinite {
            let text = "Unable to encode Float.\(isNaN ? "nan" : self < 0 ? "-infinity" : "infinity") directly in JSON."
            throw EncodingError.invalidValue(
                self, EncodingError.Context(codingPath: node.codingPath, debugDescription: text))
        }
        let text = "\(self)"
        node.set(text.hasSuffix(".0") ? __jsonWhole(text) : text)
    }
    init(from decoder: any Decoder) throws {
        let node = __jsonReader(decoder)
        let text = try node.number(Float.self, "Float")
        guard let d = Float(text) else {
            throw node.corrupted("Number \(text) is not representable in Swift.")
        }
        self = d
    }
}
extension Optional: Encodable where Wrapped: Encodable {
    func encode(to encoder: any Encoder) throws {
        if let value = self {
            try value.encode(to: encoder)
        } else {
            __jsonNode(encoder).set("null")
        }
    }
}
extension Optional: Decodable where Wrapped: Decodable {
    init(from decoder: any Decoder) throws {
        self = __jsonReader(decoder).isNull ? nil : .some(try Wrapped(from: decoder))
    }
}
extension Array: Encodable where Element: Encodable {
    func encode(to encoder: any Encoder) throws {
        let node = __jsonNode(encoder)
        node.open(3)
        for x in self {
            try x.encode(to: node.element())
        }
    }
}
extension Array: Decodable where Element: Decodable {
    init(from decoder: any Decoder) throws {
        let node = __jsonReader(decoder)
        let all = try node.elements()
        var out: [Element] = []
        for i in 0..<all.count {
            out.append(try Element(from: node.child(all[i], __CodingIndex(index: i))))
        }
        self = out
    }
}
extension Set: Encodable where Element: Encodable {
    func encode(to encoder: any Encoder) throws {
        let node = __jsonNode(encoder)
        node.open(3)
        for x in self {
            try x.encode(to: node.element())
        }
    }
}
extension Set: Decodable where Element: Decodable {
    init(from decoder: any Decoder) throws {
        self = Set(try [Element](from: decoder))
    }
}
extension Dictionary: Encodable where Key: Encodable, Value: Encodable {
    func encode(to encoder: any Encoder) throws {
        let node = __jsonNode(encoder)
        var named = false
        for (k, v) in self {
            if let name = __jsonName(k) {
                named = true
                node.open(2)
                try v.encode(to: node.entry(name))
            } else {
                node.open(3)
                try k.encode(to: node.element())
                try v.encode(to: node.element())
            }
        }
        if isEmpty {
            named = __jsonNames(Key.self)
            node.open(named ? 2 : 3)
        }
    }
}
extension Dictionary: Decodable where Key: Decodable, Value: Decodable {
    init(from decoder: any Decoder) throws {
        let node = __jsonReader(decoder)
        var out: [Key: Value] = [:]
        if __jsonNames(Key.self) {
            for (name, v) in try node.entries() {
                if let k = __jsonKey(name, Key.self) {
                    out[k] = try Value(from: node.child(v, __CodingIndex(name: name)))
                }
            }
        } else {
            let all = try node.elements()
            if all.count % 2 != 0 {
                throw node.corrupted("Expected collection of key-value pairs; encountered odd-length array instead.")
            }
            var i = 0
            while i < all.count {
                let k = try Key(from: node.child(all[i], __CodingIndex(index: i)))
                out[k] = try Value(from: node.child(all[i + 1], __CodingIndex(index: i + 1)))
                i += 2
            }
        }
        self = out
    }
}
func __jsonNode(_ encoder: any Encoder) -> __JSONNode {
    return encoder as! __JSONNode
}
func __jsonReader(_ decoder: any Decoder) -> __JSONReader {
    return decoder as! __JSONReader
}
// `12.0` as `12`.
func __jsonWhole(_ text: String) -> String {
    return String(text.dropLast(2))
}
// Keys that are the names of an object's values.
func __jsonName(_ k: String) -> String? {
    return k
}
func __jsonName(_ k: Int) -> String? {
    return "\(k)"
}
func __jsonName<K: CodingKeyRepresentable>(_ k: K) -> String? {
    let key = k.codingKey
    return key.intValue == nil ? key.stringValue : "\(key.intValue!)"
}
func __jsonName<K>(_ k: K) -> String? {
    return nil
}
func __jsonNames(_ k: String.Type) -> Bool {
    return true
}
func __jsonNames(_ k: Int.Type) -> Bool {
    return true
}
func __jsonNames<K: CodingKeyRepresentable>(_ k: K.Type) -> Bool {
    return true
}
func __jsonNames<K>(_ k: K.Type) -> Bool {
    return false
}
func __jsonKey(_ name: String, _ k: String.Type) -> String? {
    return name
}
func __jsonKey(_ name: String, _ k: Int.Type) -> Int? {
    return Int(name)
}
func __jsonKey<K: CodingKeyRepresentable>(_ name: String, _ k: K.Type) -> K? {
    return K(codingKey: __CodingIndex(name: name))
}
func __jsonKey<K>(_ name: String, _ k: K.Type) -> K? {
    return nil
}

struct __JSONSyntaxError: Error {
    let message: String
}
// Reads JSON from the bytes of a text.
struct __JSONText {
    let bytes: [UInt8]
    var i = 0
    init(_ s: String) {
        bytes = Array(s.utf8)
    }
    func bad(_ what: String) -> __JSONSyntaxError {
        return __JSONSyntaxError(message: what)
    }
    mutating func skipSpace() {
        while i < bytes.count && (bytes[i] == 32 || bytes[i] == 10 || bytes[i] == 13 || bytes[i] == 9) {
            i += 1
        }
    }
    mutating func eat(_ b: UInt8) -> Bool {
        skipSpace()
        if i < bytes.count && bytes[i] == b {
            i += 1
            return true
        }
        return false
    }
    mutating func word(_ w: String) throws {
        for b in w.utf8 {
            if i >= bytes.count || bytes[i] != b {
                throw bad("Invalid value around offset \(i).")
            }
            i += 1
        }
    }
    mutating func all() throws -> __JSONValue {
        let v = try value(0)
        skipSpace()
        if i < bytes.count {
            throw bad("Garbage at end around offset \(i).")
        }
        return v
    }
    mutating func value(_ depth: Int) throws -> __JSONValue {
        skipSpace()
        if i >= bytes.count {
            throw bad("Unexpected end of file")
        }
        if depth > 512 {
            throw bad("Too many nested arrays or dictionaries around offset \(i).")
        }
        let b = bytes[i]
        if b == 34 {
            return .string(try string())
        }
        if b == 123 {
            i += 1
            var out: [String: __JSONValue] = [:]
            if eat(125) {
                return .object(out)
            }
            while true {
                skipSpace()
                if i >= bytes.count || bytes[i] != 34 {
                    throw bad("No string key for value in object around offset \(i).")
                }
                let key = try string()
                if !eat(58) {
                    throw bad("Invalid value around offset \(i).")
                }
                out[key] = try value(depth + 1)
                if eat(125) {
                    return .object(out)
                }
                if !eat(44) {
                    throw bad("Badly formed object around offset \(i).")
                }
            }
        }
        if b == 91 {
            i += 1
            var out: [__JSONValue] = []
            if eat(93) {
                return .array(out)
            }
            while true {
                out.append(try value(depth + 1))
                if eat(93) {
                    return .array(out)
                }
                if !eat(44) {
                    throw bad("Badly formed array around offset \(i).")
                }
            }
        }
        if b == 116 {
            try word("true")
            return .bool(true)
        }
        if b == 102 {
            try word("false")
            return .bool(false)
        }
        if b == 110 {
            try word("null")
            return .null
        }
        return .number(try number())
    }
    func isDigit(_ k: Int) -> Bool {
        return k < bytes.count && bytes[k] >= 48 && bytes[k] <= 57
    }
    mutating func digits() throws {
        if !isDigit(i) {
            throw bad("Invalid value around offset \(i).")
        }
        while isDigit(i) {
            i += 1
        }
    }
    mutating func number() throws -> String {
        let start = i
        if bytes[i] == 45 {
            i += 1
        }
        if i < bytes.count && bytes[i] == 48 && isDigit(i + 1) {
            throw bad("Number with leading zero around offset \(i).")
        }
        try digits()
        if i < bytes.count && bytes[i] == 46 {
            i += 1
            try digits()
        }
        if i < bytes.count && (bytes[i] == 101 || bytes[i] == 69) {
            i += 1
            if i < bytes.count && (bytes[i] == 43 || bytes[i] == 45) {
                i += 1
            }
            try digits()
        }
        return text(start, i)
    }
    func text(_ from: Int, _ to: Int) -> String {
        var part: [UInt8] = []
        part.reserveCapacity(to - from)
        for k in from..<to {
            part.append(bytes[k])
        }
        return String(decoding: part, as: UTF8.self)
    }
    mutating func hex() throws -> Int {
        var v = 0
        for _ in 0..<4 {
            if i >= bytes.count {
                throw bad("Unexpected end of file")
            }
            let b = Int(bytes[i])
            i += 1
            if b >= 48 && b <= 57 {
                v = v * 16 + b - 48
            } else if b >= 65 && b <= 70 {
                v = v * 16 + b - 55
            } else if b >= 97 && b <= 102 {
                v = v * 16 + b - 87
            } else {
                throw bad("Invalid hex encoding around offset \(i).")
            }
        }
        return v
    }
    mutating func string() throws -> String {
        i += 1
        let start = i
        while i < bytes.count && bytes[i] != 34 && bytes[i] != 92 && bytes[i] >= 32 {
            i += 1
        }
        if i < bytes.count && bytes[i] == 34 {
            i += 1
            return text(start, i - 1)
        }
        var out: [UInt8] = []
        for k in start..<i {
            out.append(bytes[k])
        }
        while i < bytes.count {
            let b = bytes[i]
            i += 1
            if b == 34 {
                return String(decoding: out, as: UTF8.self)
            }
            if b < 32 {
                throw bad("Unescaped control character around offset \(i - 1).")
            }
            if b != 92 {
                out.append(b)
                continue
            }
            if i >= bytes.count {
                break
            }
            let e = bytes[i]
            i += 1
            switch e {
            case 34, 92, 47: out.append(e)
            case 110: out.append(10)
            case 116: out.append(9)
            case 114: out.append(13)
            case 98: out.append(8)
            case 102: out.append(12)
            case 117:
                var v = try hex()
                if v >= 0xD800 && v < 0xDC00 {
                    if i + 1 >= bytes.count || bytes[i] != 92 || bytes[i + 1] != 117 {
                        throw bad("Missing low surrogate around offset \(i).")
                    }
                    i += 2
                    let low = try hex()
                    if low < 0xDC00 || low > 0xDFFF {
                        throw bad("Missing low surrogate around offset \(i).")
                    }
                    v = 0x10000 + (v - 0xD800) * 1024 + low - 0xDC00
                } else if v >= 0xDC00 && v <= 0xDFFF {
                    throw bad("Unexpected low surrogate around offset \(i).")
                }
                if v < 0x80 {
                    out.append(UInt8(v))
                } else if v < 0x800 {
                    out.append(UInt8(0xC0 | v >> 6))
                    out.append(UInt8(0x80 | v & 63))
                } else if v < 0x10000 {
                    out.append(UInt8(0xE0 | v >> 12))
                    out.append(UInt8(0x80 | v >> 6 & 63))
                    out.append(UInt8(0x80 | v & 63))
                } else {
                    out.append(UInt8(0xF0 | v >> 18))
                    out.append(UInt8(0x80 | v >> 12 & 63))
                    out.append(UInt8(0x80 | v >> 6 & 63))
                    out.append(UInt8(0x80 | v & 63))
                }
            default: throw bad("Invalid escape sequence around offset \(i - 1).")
            }
        }
        throw bad("Unterminated string around offset \(start - 1).")
    }
}
extension Range: Encodable where Bound: Encodable {
    func encode(to encoder: any Encoder) throws {
        let node = __jsonNode(encoder)
        node.open(3)
        try lowerBound.encode(to: node.element())
        try upperBound.encode(to: node.element())
    }
}
extension Range: Decodable where Bound: Decodable {
    init(from decoder: any Decoder) throws {
        var all = try decoder.unkeyedContainer()
        let first = try all.decode(Bound.self)
        let last = try all.decode(Bound.self)
        if first > last {
            throw __unorderedBounds(decoder, "\(Self.self)", "\(first)", "\(last)")
        }
        self.init(uncheckedBounds: (lower: first, upper: last))
    }
}
extension ClosedRange: Encodable where Bound: Encodable {
    func encode(to encoder: any Encoder) throws {
        let node = __jsonNode(encoder)
        node.open(3)
        try lowerBound.encode(to: node.element())
        try upperBound.encode(to: node.element())
    }
}
extension ClosedRange: Decodable where Bound: Decodable {
    init(from decoder: any Decoder) throws {
        var all = try decoder.unkeyedContainer()
        let first = try all.decode(Bound.self)
        let last = try all.decode(Bound.self)
        if first > last {
            throw __unorderedBounds(decoder, "\(Self.self)", "\(first)", "\(last)")
        }
        self.init(uncheckedBounds: (lower: first, upper: last))
    }
}
extension PartialRangeFrom: Encodable where Bound: Encodable {
    func encode(to encoder: any Encoder) throws {
        let node = __jsonNode(encoder)
        node.open(3)
        try lowerBound.encode(to: node.element())
    }
}
extension PartialRangeFrom: Decodable where Bound: Decodable {
    init(from decoder: any Decoder) throws {
        var all = try decoder.unkeyedContainer()
        self.init(try all.decode(Bound.self))
    }
}
extension PartialRangeUpTo: Encodable where Bound: Encodable {
    func encode(to encoder: any Encoder) throws {
        let node = __jsonNode(encoder)
        node.open(3)
        try upperBound.encode(to: node.element())
    }
}
extension PartialRangeUpTo: Decodable where Bound: Decodable {
    init(from decoder: any Decoder) throws {
        var all = try decoder.unkeyedContainer()
        self.init(try all.decode(Bound.self))
    }
}
extension PartialRangeThrough: Encodable where Bound: Encodable {
    func encode(to encoder: any Encoder) throws {
        let node = __jsonNode(encoder)
        node.open(3)
        try upperBound.encode(to: node.element())
    }
}
extension PartialRangeThrough: Decodable where Bound: Decodable {
    init(from decoder: any Decoder) throws {
        var all = try decoder.unkeyedContainer()
        self.init(try all.decode(Bound.self))
    }
}
func __unorderedBounds(_ decoder: any Decoder, _ type: String, _ first: String, _ last: String) -> DecodingError {
    let text = "Cannot initialize \(type) with a lowerBound (\(first)) greater than upperBound (\(last))"
    return DecodingError.dataCorrupted(
        DecodingError.Context(codingPath: decoder.codingPath, debugDescription: text))
}
extension ArraySlice: Encodable where Element: Encodable {
    func encode(to encoder: any Encoder) throws {
        try Array(self).encode(to: encoder)
    }
}
extension ArraySlice: Decodable where Element: Decodable {
    init(from decoder: any Decoder) throws {
        self = try [Element](from: decoder)[...]
    }
}
