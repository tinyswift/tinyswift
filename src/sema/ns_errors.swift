// Foundation's `NSError`. `x as NSError` makes one of any other error, see
// src/ns_errors.rs.
var NSLocalizedDescriptionKey: String { return "NSLocalizedDescription" }
var NSLocalizedFailureReasonErrorKey: String { return "NSLocalizedFailureReason" }
var NSLocalizedRecoverySuggestionErrorKey: String { return "NSLocalizedRecoverySuggestion" }
var NSUnderlyingErrorKey: String { return "NSUnderlyingError" }
var NSCocoaErrorDomain: String { return "NSCocoaErrorDomain" }
var NSPOSIXErrorDomain: String { return "NSPOSIXErrorDomain" }
var NSURLErrorDomain: String { return "NSURLErrorDomain" }
class NSError: Error, Hashable, CustomStringConvertible, @unchecked Sendable {
    let domain: String
    let code: Int
    let userInfo: [String: Any]
    // What another error says.
    var __text: String?
    init(domain: String, code: Int, userInfo dict: [String: Any]? = nil) {
        self.domain = domain
        self.code = code
        userInfo = dict ?? [:]
    }
    var localizedDescription: String {
        if let text = userInfo["NSLocalizedDescription"] as? String {
            return text
        }
        if let text = __text {
            return text
        }
        return "The operation could not be completed. " + (localizedFailureReason ?? "(\(domain) error \(code).)")
    }
    var localizedFailureReason: String? { return userInfo["NSLocalizedFailureReason"] as? String }
    var localizedRecoverySuggestion: String? { return userInfo["NSLocalizedRecoverySuggestion"] as? String }
    var description: String {
        return "Error Domain=\(domain) Code=\(code) \"\(localizedFailureReason ?? "(null)")\""
    }
    static func == (a: NSError, b: NSError) -> Bool { return a.domain == b.domain && a.code == b.code }
    func hash(into hasher: inout Hasher) {
        hasher.combine(domain)
        hasher.combine(code)
    }
}
protocol CustomNSError: Error {
    static var errorDomain: String { get }
    var errorCode: Int { get }
    var errorUserInfo: [String: Any] { get }
}
extension CustomNSError {
    static var errorDomain: String { return String(reflecting: self) }
    var errorCode: Int { return 1 }
    var errorUserInfo: [String: Any] { return [:] }
}
struct CocoaError: CustomNSError, Hashable {
    struct Code: RawRepresentable, Hashable, Sendable {
        let rawValue: Int
        static var fileNoSuchFile: Code { Code(rawValue: 4) }
        static var fileReadUnknown: Code { Code(rawValue: 256) }
        static var fileReadNoPermission: Code { Code(rawValue: 257) }
        static var fileReadCorruptFile: Code { Code(rawValue: 259) }
        static var fileReadNoSuchFile: Code { Code(rawValue: 260) }
        static var fileWriteUnknown: Code { Code(rawValue: 512) }
        static var fileWriteNoPermission: Code { Code(rawValue: 513) }
        static var fileWriteFileExists: Code { Code(rawValue: 516) }
        static var fileWriteOutOfSpace: Code { Code(rawValue: 640) }
        static var formatting: Code { Code(rawValue: 2048) }
        static var userCancelled: Code { Code(rawValue: 3072) }
        static var coderReadCorrupt: Code { Code(rawValue: 4864) }
        static var coderValueNotFound: Code { Code(rawValue: 4865) }
        static var coderInvalidValue: Code { Code(rawValue: 4866) }
    }
    static var errorDomain: String { return "NSCocoaErrorDomain" }
    let code: Code
    init(_ code: Code) { self.code = code }
    var errorCode: Int { return code.rawValue }
}
func __tsNSError(_ e: any Error) -> NSError {
    // (`e as? NSError` would call this function.)
    let held: Any = e
    if let n = held as? NSError {
        return n
    }
    if let c = e as? any CustomNSError {
        let made = NSError(domain: type(of: c).errorDomain, code: c.errorCode, userInfo: c.errorUserInfo)
        made.__text = (e as? any LocalizedError)?.errorDescription
        return made
    }
    let made = NSError(domain: __tsErrorType(e), code: 1)
    made.__text = e.localizedDescription
    return made
}
