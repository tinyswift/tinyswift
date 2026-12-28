// expect-error: 5:16: conditional conformance of type 'Box<T>' to protocol 'Comparable' does not imply conformance to inherited protocol 'Equatable'
struct Box<T> {
    var t: T
}
extension Box: Comparable where T: Comparable {
    static func < (a: Box<T>, b: Box<T>) -> Bool { a.t < b.t }
}
