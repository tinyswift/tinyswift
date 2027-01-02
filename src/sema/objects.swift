// Foundation's `NSObject`, for classes that come from it.
protocol NSObjectProtocol: AnyObject {
    func isEqual(_ object: Any?) -> Bool
    var hash: Int { get }
    var description: String { get }
}
class NSObject: NSObjectProtocol, Hashable, CustomStringConvertible, CustomDebugStringConvertible {
    init() {}
    func isEqual(_ object: Any?) -> Bool {
        guard let other = object as? NSObject else {
            return false
        }
        return self === other
    }
    var hash: Int { return ObjectIdentifier(self).hashValue }
    var description: String {
        let place = String(UInt(bitPattern: ObjectIdentifier(self).hashValue), radix: 16)
        return "<\(type(of: self)): 0x\(String(repeating: "0", count: 16 - place.count))\(place)>"
    }
    var debugDescription: String { return description }
    func hash(into hasher: inout Hasher) { hasher.combine(hash) }
    static func == (a: NSObject, b: NSObject) -> Bool { return a.isEqual(b) }
}
