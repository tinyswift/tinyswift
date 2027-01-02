// What Foundation's `FileManager` and `FileHandle` do with URLs, for
// programs that name them and `URL`.

struct URLResourceKey: RawRepresentable, Hashable, Sendable {
    let rawValue: String
    init(rawValue: String) { self.rawValue = rawValue }
    static let isDirectoryKey = URLResourceKey(rawValue: "NSURLIsDirectoryKey")
    static let isRegularFileKey = URLResourceKey(rawValue: "NSURLIsRegularFileKey")
    static let isSymbolicLinkKey = URLResourceKey(rawValue: "NSURLIsSymbolicLinkKey")
    static let fileSizeKey = URLResourceKey(rawValue: "NSURLFileSizeKey")
    static let nameKey = URLResourceKey(rawValue: "NSURLNameKey")
}
struct __DirectoryOptions: OptionSet, Sendable {
    let rawValue: UInt
    init(rawValue: UInt) { self.rawValue = rawValue }
    static let skipsHiddenFiles = __DirectoryOptions(rawValue: 4)
    static let skipsSubdirectoryDescendants = __DirectoryOptions(rawValue: 1)
    static let skipsPackageDescendants = __DirectoryOptions(rawValue: 2)
}
extension FileManager {
    typealias DirectoryEnumerationOptions = __DirectoryOptions

    var temporaryDirectory: URL {
        let path = __tsWithPath("TMPDIR", { __tsCGetenv($0) }).map { __tsPathText($0) } ?? "/tmp"
        return URL(fileURLWithPath: path, isDirectory: true)
    }
    var homeDirectoryForCurrentUser: URL {
        let path = __tsWithPath("HOME", { __tsCGetenv($0) }).map { __tsPathText($0) } ?? "/"
        return URL(fileURLWithPath: path, isDirectory: true)
    }
    func removeItem(at url: URL) throws { try removeItem(atPath: url.path) }
    func moveItem(at from: URL, to: URL) throws { try moveItem(atPath: from.path, toPath: to.path) }
    func copyItem(at from: URL, to: URL) throws { try copyItem(atPath: from.path, toPath: to.path) }
    func createDirectory(
        at url: URL, withIntermediateDirectories: Bool, attributes: [FileAttributeKey: Any]? = nil
    ) throws {
        try createDirectory(atPath: url.path, withIntermediateDirectories: withIntermediateDirectories)
    }
    func contentsOfDirectory(
        at url: URL, includingPropertiesForKeys keys: [URLResourceKey]?, options: __DirectoryOptions = []
    ) throws -> [URL] {
        var out: [URL] = []
        for name in try contentsOfDirectory(atPath: url.path) {
            if !options.contains(.skipsHiddenFiles) || !name.hasPrefix(".") {
                let isDirectory = __tsNamesIn(__tsJoinPath(url.path, name)) != nil
                out.append(url.appendingPathComponent(name, isDirectory: isDirectory))
            }
        }
        return out
    }
    func enumerator(
        at url: URL, includingPropertiesForKeys keys: [URLResourceKey]?, options: __DirectoryOptions = [],
        errorHandler: ((URL, any Error) -> Bool)? = nil
    ) -> FileManager.DirectoryEnumerator? {
        let names = __tsNamesIn(url.path)
        if names == nil, let handler = errorHandler {
            _ = handler(url, __FoundationError(path: url.path))
        }
        return __DirectoryWalk(
            url.path, names ?? [], hidden: !options.contains(.skipsHiddenFiles),
            deep: !options.contains(.skipsSubdirectoryDescendants)
        ) { name, isDirectory in
            url.appendingPathComponent(name, isDirectory: isDirectory)
        }
    }
}
struct URLResourceValues {
    var name: String? = nil
    var isDirectory: Bool? = nil
    var isRegularFile: Bool? = nil
    var isSymbolicLink: Bool? = nil
    var fileSize: Int? = nil
}
extension URL {
    func resourceValues(forKeys keys: Set<URLResourceKey>) throws -> URLResourceValues {
        let link = __tsIsLink(path)
        let isDirectory = !link && __tsNamesIn(path) != nil
        let size = __tsSizeOfFile(path)
        guard link || isDirectory || size != nil else { throw __FoundationError(path: path) }
        var values = URLResourceValues()
        if keys.contains(.nameKey) { values.name = lastPathComponent }
        if keys.contains(.isDirectoryKey) { values.isDirectory = isDirectory }
        if keys.contains(.isRegularFileKey) { values.isRegularFile = !link && !isDirectory }
        if keys.contains(.isSymbolicLinkKey) { values.isSymbolicLink = link }
        if keys.contains(.fileSizeKey) && !isDirectory && !link { values.fileSize = size }
        return values
    }
}
extension FileHandle {
    init(forReadingFrom url: URL) throws {
        __standard = -1
        __file = try __tsOpenURL(url, "rb")
        __path = url.path
    }
    init(forWritingTo url: URL) throws {
        __standard = -1
        __file = try __tsOpenURL(url, "r+b")
        __path = url.path
    }
    init(forUpdating url: URL) throws {
        __standard = -1
        __file = try __tsOpenURL(url, "r+b")
        __path = url.path
    }
}
func __tsOpenURL(_ url: URL, _ mode: String) throws -> UnsafeMutableRawPointer {
    guard let f = __tsOpenPath(url.path, mode) else { throw __FoundationError(path: url.path) }
    return f
}
