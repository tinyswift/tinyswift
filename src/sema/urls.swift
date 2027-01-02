// Foundation's `URL`, `URLComponents` and `URLQueryItem`, for programs that
// name one (`URL_NAMES` in more.rs, `urlNames` in the port). The syntax is
// that of RFC 3986. Domain names with characters outside ASCII are not
// supported, and nothing here looks at the file system.

// The parts of a URL, all as they are written (percent encoded).
struct __URLParts: Hashable, Sendable {
    var scheme: String? = nil
    var user: String? = nil
    var password: String? = nil
    var host: String? = nil
    var port: Int? = nil
    var path = ""
    var query: String? = nil
    var fragment: String? = nil

    init() {}
    init?(_ text: String) {
        var rest = Array(text.utf8)
        if let k = rest.firstIndex(of: 35) {
            fragment = __tsURLText(rest[(k + 1)...], 5)
            rest = Array(rest[..<k])
        }
        if let k = rest.firstIndex(of: 63) {
            query = __tsURLText(rest[(k + 1)...], 5)
            rest = Array(rest[..<k])
        }
        // The scheme ends at a colon in the first segment.
        var k = 0
        while k < rest.count && rest[k] != 58 && rest[k] != 47 {
            k += 1
        }
        if k < rest.count && rest[k] == 58 {
            let name = String(decoding: rest[..<k], as: UTF8.self)
            guard __tsIsScheme(name) else {
                return nil
            }
            scheme = name
            rest = Array(rest[(k + 1)...])
        }
        if rest.count >= 2 && rest[0] == 47 && rest[1] == 47 {
            var end = 2
            while end < rest.count && rest[end] != 47 {
                end += 1
            }
            var at = 2
            for i in 2..<end where rest[i] == 64 {
                at = i + 1
            }
            if at > 2 {
                var colon = 2
                while colon < at - 1 && rest[colon] != 58 {
                    colon += 1
                }
                user = __tsURLText(rest[2..<colon], 1)
                if colon < at - 1 {
                    password = __tsURLText(rest[(colon + 1)..<(at - 1)], 1)
                }
            }
            var stop = at
            if at < end && rest[at] == 91 {
                while stop < end && rest[stop] != 93 {
                    stop += 1
                }
                guard stop < end else {
                    return nil
                }
                stop += 1
            }
            while stop < end && rest[stop] != 58 {
                stop += 1
            }
            for b in rest[at..<stop] where !__tsURLAllows(b, 2) && b != 37 {
                return nil
            }
            host = String(decoding: rest[at..<stop], as: UTF8.self)
            if stop + 1 < end {
                guard let n = Int(String(decoding: rest[(stop + 1)..<end], as: UTF8.self)), n >= 0 else {
                    return nil
                }
                port = n
            }
            rest = Array(rest[end...])
        }
        path = __tsURLText(rest[...], 3)
    }

    // `user:password@host:port`, if there is a host.
    var authority: String? {
        guard let host = host else {
            return nil
        }
        var out = ""
        if let user = user {
            out += user
            if let password = password {
                out += ":" + password
            }
            out += "@"
        }
        out += host
        if let port = port {
            out += ":\(port)"
        }
        return out
    }
    var text: String {
        var out = ""
        if let scheme = scheme {
            out += scheme + ":"
        }
        if let authority = authority {
            out += "//" + authority
        }
        out += path
        if let query = query {
            out += "?" + query
        }
        if let fragment = fragment {
            out += "#" + fragment
        }
        return out
    }
    // What these parts mean at `base` (RFC 3986, 5.2.2).
    func at(_ base: __URLParts) -> __URLParts {
        var out = self
        if scheme != nil {
            out.path = __tsWithoutDots(path)
            return out
        }
        out.scheme = base.scheme
        if host != nil {
            out.path = __tsWithoutDots(path)
            return out
        }
        out.user = base.user
        out.password = base.password
        out.host = base.host
        out.port = base.port
        if path.isEmpty {
            out.path = base.path
            out.query = query ?? base.query
        } else if path.utf8.first == 47 {
            out.path = __tsWithoutDots(path)
        } else {
            var all = Array(base.path.utf8)
            while let last = all.last, last != 47 {
                all.removeLast()
            }
            if all.isEmpty && base.host != nil {
                all = [47]
            }
            out.path = __tsWithoutDots(String(decoding: all, as: UTF8.self) + path)
        }
        return out
    }
}

func __tsIsScheme(_ name: String) -> Bool {
    let all = Array(name.utf8)
    if all.isEmpty || !__tsIsASCIILetter(all[0]) {
        return false
    }
    for b in all where !__tsIsASCIILetter(b) && !(b >= 48 && b <= 57) && b != 43 && b != 45 && b != 46 {
        return false
    }
    return true
}
func __tsIsASCIILetter(_ b: UInt8) -> Bool {
    return b >= 97 && b <= 122 || b >= 65 && b <= 90
}
// Whether the byte `b` may stand for itself in a part of a URL: 1 in a user
// or password, 2 in a host, 3 in a path, 4 in the name or value of a query
// item, and 5 in a query or fragment.
func __tsURLAllows(_ b: UInt8, _ part: Int) -> Bool {
    if __tsIsASCIILetter(b) || b >= 48 && b <= 57 {
        return true
    }
    switch b {
    case 45, 46, 95, 126, 33, 36, 39, 40, 41, 42, 43, 44, 59:
        return true
    case 38, 61:
        return part != 4
    case 58:
        return part != 1
    case 64, 47:
        return part >= 3
    case 63:
        return part >= 4
    case 91, 93:
        return part == 2
    default:
        return false
    }
}
// `bytes`, percent encoded where the part does not allow them. What is
// encoded already stays.
func __tsURLText(_ bytes: ArraySlice<UInt8>, _ part: Int, _ keepsEncoded: Bool = true) -> String {
    let digits = Array("0123456789ABCDEF".utf8)
    var out: [UInt8] = []
    let end = bytes.endIndex
    for i in bytes.indices {
        let b = bytes[i]
        let encoded =
            keepsEncoded && b == 37 && i + 2 < end && __tsHexDigit(bytes[i + 1]) != nil && __tsHexDigit(bytes[i + 2]) != nil
        if encoded || __tsURLAllows(b, part) {
            out.append(b)
        } else {
            out.append(37)
            out.append(digits[Int(b >> 4)])
            out.append(digits[Int(b & 15)])
        }
    }
    return String(decoding: out, as: UTF8.self)
}
func __tsURLEncoded(_ text: String?, _ part: Int) -> String? {
    guard let text = text else {
        return nil
    }
    return __tsURLText(Array(text.utf8)[...], part, false)
}
func __tsURLDecoded(_ text: String?) -> String? {
    guard let text = text else {
        return nil
    }
    return text.removingPercentEncoding ?? text
}
// A path without the segments `.` and `..` (RFC 3986, 5.2.4).
func __tsWithoutDots(_ path: String) -> String {
    let rooted = path.utf8.first == 47
    var out: [String] = []
    let parts = path.split(separator: "/", omittingEmptySubsequences: false)
    for i in 0..<parts.count {
        let part = String(parts[i])
        let last = i == parts.count - 1
        if part == "." || part == ".." {
            if part == ".." && out.count > (rooted ? 1 : 0) {
                out.removeLast()
            }
            if last {
                out.append("")
            }
        } else {
            out.append(part)
        }
    }
    let text = out.joined(separator: "/")
    return rooted && text.utf8.first != 47 ? "/" + text : text
}

struct URL: Hashable, Sendable, CustomStringConvertible, CustomDebugStringConvertible {
    var __parts: __URLParts
    // What it is relative to.
    var __base: __URLParts?

    init(__parts: __URLParts, __base: __URLParts?) {
        self.__parts = __parts
        self.__base = __base
    }
    init?(string: String) {
        self.init(string: string, relativeTo: nil)
    }
    init?(string: String, relativeTo base: URL?) {
        guard !string.isEmpty || base != nil, let parts = __URLParts(string) else {
            return nil
        }
        __parts = parts
        __base = parts.scheme == nil ? base?.__whole : nil
    }
    init(fileURLWithPath path: String) {
        self.init(fileURLWithPath: path, isDirectory: false)
    }
    init(fileURLWithPath path: String, isDirectory: Bool) {
        var parts = __URLParts()
        parts.scheme = "file"
        parts.host = ""
        parts.path = __tsURLEncoded(path.isEmpty ? "." : path, 3) ?? ""
        if isDirectory && parts.path.utf8.last != 47 {
            parts.path += "/"
        }
        if parts.path.utf8.first != 47 {
            // (Relative to where the program runs.)
            let folder = ProcessInfo.processInfo.environment["PWD"] ?? ""
            let joined = (__tsURLEncoded(folder, 3) ?? "") + "/" + parts.path
            parts.path = __tsWithoutDots(joined)
        }
        __parts = parts
        __base = nil
    }
    init(filePath path: String) {
        self.init(fileURLWithPath: path)
    }

    var __whole: __URLParts {
        guard let base = __base else {
            return __parts
        }
        return __parts.at(base)
    }
    var absoluteString: String { return __whole.text }
    var absoluteURL: URL { return __base == nil ? self : URL(__parts: __whole, __base: nil) }
    var baseURL: URL? {
        guard let base = __base else {
            return nil
        }
        return URL(__parts: base, __base: nil)
    }
    var relativeString: String { return __parts.text }
    var relativePath: String { return __tsPlainPath(__parts.path) }
    var scheme: String? { return __whole.scheme }
    var user: String? { return __tsURLDecoded(__whole.user) }
    var password: String? { return __whole.password }
    var host: String? { return host(percentEncoded: false) }
    var port: Int? { return __whole.port }
    var path: String { return __tsPlainPath(__whole.path) }
    var query: String? { return __whole.query }
    var fragment: String? { return __whole.fragment }
    func user(percentEncoded: Bool = true) -> String? {
        return percentEncoded ? __whole.user : __tsURLDecoded(__whole.user)
    }
    func password(percentEncoded: Bool = true) -> String? {
        return percentEncoded ? __whole.password : __tsURLDecoded(__whole.password)
    }
    func host(percentEncoded: Bool = true) -> String? {
        guard var host = __whole.host, !host.isEmpty else {
            return nil
        }
        if host.utf8.first == 91 {
            host = String(host.dropFirst().dropLast())
        }
        return percentEncoded ? host : __tsURLDecoded(host)
    }
    func path(percentEncoded: Bool = true) -> String {
        return percentEncoded ? __whole.path : __tsURLDecoded(__whole.path) ?? ""
    }
    func query(percentEncoded: Bool = true) -> String? {
        return percentEncoded ? __whole.query : __tsURLDecoded(__whole.query)
    }
    func fragment(percentEncoded: Bool = true) -> String? {
        return percentEncoded ? __whole.fragment : __tsURLDecoded(__whole.fragment)
    }
    var isFileURL: Bool { return scheme?.lowercased() == "file" }
    var hasDirectoryPath: Bool { return __whole.path.utf8.last == 47 }
    var pathComponents: [String] {
        let whole = __whole.path
        var out = whole.utf8.first == 47 ? ["/"] : []
        for part in whole.split(separator: "/") {
            out.append(__tsURLDecoded(String(part)) ?? "")
        }
        return out
    }
    var lastPathComponent: String { return pathComponents.last ?? "" }
    var pathExtension: String { return __tsExtension(lastPathComponent) }

    func __with(_ path: String) -> URL {
        var out = self
        out.__parts.path = path
        return out
    }
    // (`text` is encoded.)
    func __appending(_ text: String, _ directory: Bool) -> URL {
        var path = __parts.path
        if path.isEmpty && __parts.host != nil || !path.isEmpty && path.utf8.last != 47 {
            path += "/"
        }
        var added = Array(text.utf8)
        while path.utf8.last == 47 && added.first == 47 {
            added.removeFirst()
        }
        path += String(decoding: added, as: UTF8.self)
        if directory && path.utf8.last != 47 {
            path += "/"
        }
        return __with(path)
    }
    func appendingPathComponent(_ component: String) -> URL {
        return __appending(__tsURLEncoded(component, 3) ?? "", false)
    }
    func appendingPathComponent(_ component: String, isDirectory: Bool) -> URL {
        return __appending(__tsURLEncoded(component, 3) ?? "", isDirectory)
    }
    func appending(path: String) -> URL {
        return __appending(__tsURLEncoded(path, 3) ?? "", false)
    }
    func appending(component: String) -> URL {
        let text = __tsURLEncoded(component, 3) ?? ""
        return __appending(text.replacingOccurrences(of: "/", with: "%2F"), false)
    }
    func appending(queryItems: [URLQueryItem]) -> URL {
        var out = self
        let more = __tsQueryText(queryItems, true)
        if let query = __parts.query, !query.isEmpty {
            out.__parts.query = query + "&" + more
        } else {
            out.__parts.query = more
        }
        return out
    }
    func deletingLastPathComponent() -> URL {
        var parts = __parts.path.split(separator: "/", omittingEmptySubsequences: false).map { String($0) }
        while parts.count > 1 && parts[parts.count - 1].isEmpty {
            parts.removeLast()
        }
        guard let last = parts.last, !last.isEmpty, last != ".", last != ".." else {
            let path = __parts.path
            let start = path.isEmpty && __parts.host != nil || !path.isEmpty && path.utf8.last != 47 ? "/" : ""
            return __with(path + start + "../")
        }
        parts.removeLast()
        return __with(parts.isEmpty ? "./" : parts.joined(separator: "/") + "/")
    }
    func deletingPathExtension() -> URL {
        let ending = pathExtension
        if ending.isEmpty {
            return self
        }
        var all = Array(__parts.path.utf8)
        let slash = all.last == 47
        while let last = all.last, last != 46 {
            all.removeLast()
        }
        all.removeLast()
        return __with(String(decoding: all, as: UTF8.self) + (slash ? "/" : ""))
    }
    func appendingPathExtension(_ ending: String) -> URL {
        var path = __parts.path
        let slash = path.utf8.last == 47
        while path.utf8.last == 47 {
            path = String(path.dropLast())
        }
        if path.isEmpty || ending.isEmpty {
            return self
        }
        return __with(path + "." + (__tsURLEncoded(ending, 3) ?? "") + (slash ? "/" : ""))
    }
    mutating func appendPathComponent(_ component: String) {
        self = appendingPathComponent(component)
    }
    mutating func appendPathComponent(_ component: String, isDirectory: Bool) {
        self = appendingPathComponent(component, isDirectory: isDirectory)
    }
    mutating func append(path: String) {
        self = appending(path: path)
    }
    mutating func append(component: String) {
        self = appending(component: component)
    }
    mutating func append(queryItems: [URLQueryItem]) {
        self = appending(queryItems: queryItems)
    }
    mutating func deleteLastPathComponent() {
        self = deletingLastPathComponent()
    }
    mutating func deletePathExtension() {
        self = deletingPathExtension()
    }
    mutating func appendPathExtension(_ ending: String) {
        self = appendingPathExtension(ending)
    }
    var standardized: URL { return __with(__tsWithoutDots(__parts.path)) }
    var standardizedFileURL: URL { return isFileURL ? standardized : self }
    mutating func standardize() {
        self = standardized
    }
    var description: String {
        guard let base = __base else {
            return relativeString
        }
        return "\(relativeString) -- \(base.text)"
    }
    var debugDescription: String { return description }
}
// A path as text: decoded, and without the slash at its end.
func __tsPlainPath(_ path: String) -> String {
    var all = Array(path.utf8)
    while all.count > 1 && all.last == 47 {
        all.removeLast()
    }
    return __tsURLDecoded(String(decoding: all, as: UTF8.self)) ?? ""
}
func __tsExtension(_ name: String) -> String {
    let all = Array(name.utf8)
    guard let dot = all.lastIndex(of: 46), dot > 0, dot + 1 < all.count, !all.contains(32) else {
        return ""
    }
    return String(decoding: all[(dot + 1)...], as: UTF8.self)
}

struct URLQueryItem: Hashable, Sendable, CustomStringConvertible {
    var name: String
    var value: String?
    init(name: String, value: String?) {
        self.name = name
        self.value = value
    }
    var description: String { return "\(name)=\(value ?? "")" }
}
func __tsQueryText(_ items: [URLQueryItem], _ encodes: Bool) -> String {
    var out = ""
    for item in items {
        if !out.isEmpty {
            out += "&"
        }
        out += encodes ? __tsURLEncoded(item.name, 4) ?? "" : item.name
        if let value = item.value {
            out += "=" + (encodes ? __tsURLEncoded(value, 4) ?? "" : value)
        }
    }
    return out
}
func __tsQueryItems(_ query: String?, _ decodes: Bool) -> [URLQueryItem]? {
    guard let query = query else {
        return nil
    }
    var out: [URLQueryItem] = []
    if query.isEmpty {
        return out
    }
    for part in query.split(separator: "&", omittingEmptySubsequences: false) {
        let all = Array(part.utf8)
        let equals = all.firstIndex(of: 61)
        let name = String(decoding: all[..<(equals ?? all.count)], as: UTF8.self)
        var value: String? = nil
        if let equals = equals {
            value = String(decoding: all[(equals + 1)...], as: UTF8.self)
        }
        out.append(
            URLQueryItem(
                name: decodes ? __tsURLDecoded(name) ?? "" : name, value: decodes ? __tsURLDecoded(value) : value))
    }
    return out
}

struct URLComponents: Hashable, Sendable, CustomStringConvertible {
    var __parts = __URLParts()
    init() {}
    init?(string: String) {
        guard let parts = __URLParts(string) else {
            return nil
        }
        __parts = parts
    }
    init?(url: URL, resolvingAgainstBaseURL resolve: Bool) {
        __parts = resolve ? url.__whole : url.__parts
    }
    var scheme: String? {
        get { return __parts.scheme }
        set {
            precondition(newValue == nil || __tsIsScheme(newValue!), "invalid characters in scheme")
            __parts.scheme = newValue
        }
    }
    var user: String? {
        get { return __tsURLDecoded(__parts.user) }
        set { __parts.user = __tsURLEncoded(newValue, 1) }
    }
    var password: String? {
        get { return __tsURLDecoded(__parts.password) }
        set { __parts.password = __tsURLEncoded(newValue, 1) }
    }
    var host: String? {
        get { return __tsURLDecoded(__parts.host) }
        set { __parts.host = __tsURLEncoded(newValue, 2) }
    }
    var port: Int? {
        get { return __parts.port }
        set {
            precondition(newValue == nil || newValue! >= 0, "invalid port: it is negative")
            __parts.port = newValue
        }
    }
    var path: String {
        get { return __tsURLDecoded(__parts.path) ?? "" }
        set { __parts.path = __tsURLEncoded(newValue, 3) ?? "" }
    }
    var query: String? {
        get { return __tsURLDecoded(__parts.query) }
        set { __parts.query = __tsURLEncoded(newValue, 5) }
    }
    var fragment: String? {
        get { return __tsURLDecoded(__parts.fragment) }
        set { __parts.fragment = __tsURLEncoded(newValue, 5) }
    }
    var percentEncodedUser: String? {
        get { return __parts.user }
        set { __parts.user = newValue }
    }
    var percentEncodedPassword: String? {
        get { return __parts.password }
        set { __parts.password = newValue }
    }
    var percentEncodedHost: String? {
        get { return __parts.host }
        set { __parts.host = newValue }
    }
    var percentEncodedPath: String {
        get { return __parts.path }
        set { __parts.path = newValue }
    }
    var percentEncodedQuery: String? {
        get { return __parts.query }
        set { __parts.query = newValue }
    }
    var percentEncodedFragment: String? {
        get { return __parts.fragment }
        set { __parts.fragment = newValue }
    }
    var queryItems: [URLQueryItem]? {
        get { return __tsQueryItems(__parts.query, true) }
        set {
            if let items = newValue {
                __parts.query = __tsQueryText(items, true)
            } else {
                __parts.query = nil
            }
        }
    }
    var percentEncodedQueryItems: [URLQueryItem]? {
        get { return __tsQueryItems(__parts.query, false) }
        set {
            if let items = newValue {
                __parts.query = __tsQueryText(items, false)
            } else {
                __parts.query = nil
            }
        }
    }
    var string: String? {
        var parts = __parts
        if parts.host == nil && (parts.user != nil || parts.password != nil || parts.port != nil) {
            parts.host = ""
        }
        if parts.host != nil {
            if !parts.path.isEmpty && parts.path.utf8.first != 47 {
                return nil
            }
        } else if parts.path.hasPrefix("//") {
            return nil
        }
        return parts.text
    }
    var url: URL? {
        guard let text = string else {
            return nil
        }
        return URL(string: text)
    }
    func url(relativeTo base: URL?) -> URL? {
        guard let text = string else {
            return nil
        }
        return URL(string: text, relativeTo: base)
    }
    var description: String { return string ?? "" }
}

// Files at URLs.
struct __DataWritingOptions: OptionSet, Sendable {
    let rawValue: UInt
    init(rawValue: UInt) { self.rawValue = rawValue }
    static let atomic = __DataWritingOptions(rawValue: 1)
}
extension Data {
    typealias WritingOptions = __DataWritingOptions

    init(contentsOf url: URL) throws {
        guard let bytes = __tsReadFile(url.path) else {
            throw __FoundationError(path: url.path)
        }
        self.init(Array(bytes.utf8))
    }
    func write(to url: URL, options: __DataWritingOptions = []) throws {
        try __tsWriteString(__tsStringFromBytes(__bytes), url.path)
    }
}
func __tsContentsOfURL(_ url: URL) throws -> String {
    return try __tsContentsOfFile(url.path)
}
func __tsWriteStringTo(_ s: String, _ url: URL) throws {
    try __tsWriteString(s, url.path)
}
