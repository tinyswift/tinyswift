// Foundation's `FileManager` and `FileHandle`, for the programs that name
// one. What the C library does here is for programs with an operating system:
// WebAssembly has the reading and writing of whole files.

#if os(WASI)
// (There is none of this, so nothing that needs it works.)
func __tsCMkdir(_ path: UnsafeMutablePointer<UInt8>, _ mode: UInt32) -> Int32 { -1 }
func __tsCRename(_ from: UnsafeMutablePointer<UInt8>, _ to: UnsafeMutablePointer<UInt8>) -> Int32 { -1 }
func __tsCAccess(_ path: UnsafeMutablePointer<UInt8>, _ mode: Int32) -> Int32 { -1 }
func __tsCChdir(_ path: UnsafeMutablePointer<UInt8>) -> Int32 { -1 }
func __tsCGetcwd(_ to: UnsafeMutablePointer<UInt8>, _ size: Int) -> UnsafeMutablePointer<UInt8>? { nil }
func __tsCReadlink(_ path: UnsafeMutablePointer<UInt8>, _ to: UnsafeMutablePointer<UInt8>, _ size: Int) -> Int { -1 }
func __tsCGetenv(_ name: UnsafeMutablePointer<UInt8>) -> UnsafeMutablePointer<UInt8>? { nil }
func __tsCClosedir(_ dir: UnsafeMutableRawPointer) -> Int32 { -1 }
func __tsCFopen(_ path: UnsafeMutablePointer<UInt8>, _ mode: UnsafeMutablePointer<UInt8>) -> UnsafeMutableRawPointer? { nil }
func __tsCFclose(_ file: UnsafeMutableRawPointer) -> Int32 { -1 }
func __tsCFflush(_ file: UnsafeMutableRawPointer) -> Int32 { -1 }
func __tsCFread(_ to: UnsafeMutablePointer<UInt8>, _ size: Int, _ count: Int, _ file: UnsafeMutableRawPointer) -> Int { 0 }
func __tsCFwrite(_ from: UnsafeMutablePointer<UInt8>, _ size: Int, _ count: Int, _ file: UnsafeMutableRawPointer) -> Int { 0 }
func __tsCFseek(_ file: UnsafeMutableRawPointer, _ offset: Int, _ from: Int32) -> Int32 { -1 }
func __tsCFtell(_ file: UnsafeMutableRawPointer) -> Int { -1 }
func __tsCFileno(_ file: UnsafeMutableRawPointer) -> Int32 { -1 }
func __tsCFtruncate(_ file: Int32, _ size: Int) -> Int32 { -1 }
func __tsCOpendir(_ path: UnsafeMutablePointer<UInt8>) -> UnsafeMutableRawPointer? { nil }
func __tsCReaddir(_ dir: UnsafeMutableRawPointer) -> UnsafeMutablePointer<UInt8>? { nil }
#else
@_extern(c, "mkdir") func __tsCMkdir(_ path: UnsafeMutablePointer<UInt8>, _ mode: UInt32) -> Int32
@_extern(c, "rename") func __tsCRename(_ from: UnsafeMutablePointer<UInt8>, _ to: UnsafeMutablePointer<UInt8>) -> Int32
@_extern(c, "access") func __tsCAccess(_ path: UnsafeMutablePointer<UInt8>, _ mode: Int32) -> Int32
@_extern(c, "chdir") func __tsCChdir(_ path: UnsafeMutablePointer<UInt8>) -> Int32
@_extern(c, "getcwd") func __tsCGetcwd(
    _ to: UnsafeMutablePointer<UInt8>, _ size: Int
) -> UnsafeMutablePointer<UInt8>?
@_extern(c, "readlink") func __tsCReadlink(
    _ path: UnsafeMutablePointer<UInt8>, _ to: UnsafeMutablePointer<UInt8>, _ size: Int
) -> Int
@_extern(c, "getenv") func __tsCGetenv(_ name: UnsafeMutablePointer<UInt8>) -> UnsafeMutablePointer<UInt8>?
@_extern(c, "closedir") func __tsCClosedir(_ dir: UnsafeMutableRawPointer) -> Int32
@_extern(c, "fopen") func __tsCFopen(
    _ path: UnsafeMutablePointer<UInt8>, _ mode: UnsafeMutablePointer<UInt8>
) -> UnsafeMutableRawPointer?
@_extern(c, "fclose") func __tsCFclose(_ file: UnsafeMutableRawPointer) -> Int32
@_extern(c, "fflush") func __tsCFflush(_ file: UnsafeMutableRawPointer) -> Int32
@_extern(c, "fread") func __tsCFread(
    _ to: UnsafeMutablePointer<UInt8>, _ size: Int, _ count: Int, _ file: UnsafeMutableRawPointer
) -> Int
@_extern(c, "fwrite") func __tsCFwrite(
    _ from: UnsafeMutablePointer<UInt8>, _ size: Int, _ count: Int, _ file: UnsafeMutableRawPointer
) -> Int
@_extern(c, "fseek") func __tsCFseek(_ file: UnsafeMutableRawPointer, _ offset: Int, _ from: Int32) -> Int32
@_extern(c, "ftell") func __tsCFtell(_ file: UnsafeMutableRawPointer) -> Int
@_extern(c, "fileno") func __tsCFileno(_ file: UnsafeMutableRawPointer) -> Int32
@_extern(c, "ftruncate") func __tsCFtruncate(_ file: Int32, _ size: Int) -> Int32
#endif

#if os(macOS) && arch(x86_64)
@_extern(c, "opendir$INODE64") func __tsCOpendir(_ path: UnsafeMutablePointer<UInt8>) -> UnsafeMutableRawPointer?
@_extern(c, "readdir$INODE64") func __tsCReaddir(_ dir: UnsafeMutableRawPointer) -> UnsafeMutablePointer<UInt8>?
#elseif !os(WASI)
@_extern(c, "opendir") func __tsCOpendir(_ path: UnsafeMutablePointer<UInt8>) -> UnsafeMutableRawPointer?
@_extern(c, "readdir") func __tsCReaddir(_ dir: UnsafeMutableRawPointer) -> UnsafeMutablePointer<UInt8>?
#endif

// Where a `struct dirent` holds the entry's name.
func __tsEntryName() -> Int {
    #if os(macOS)
    return 21
    #else
    return 19
    #endif
}

// What `body` gives for a copy of `s` that ends with a zero byte.
func __tsWithPath<R>(_ s: String, _ body: (UnsafeMutablePointer<UInt8>) -> R) -> R {
    let bytes = Array(s.utf8)
    let p = UnsafeMutablePointer<UInt8>.allocate(capacity: bytes.count + 1)
    defer { p.deallocate() }
    for i in 0..<bytes.count {
        p[i] = bytes[i]
    }
    p[bytes.count] = 0
    return body(p)
}

func __tsPathText(_ p: UnsafeMutablePointer<UInt8>) -> String {
    var bytes: [UInt8] = []
    while p[bytes.count] != 0 {
        bytes.append(p[bytes.count])
    }
    return String(decoding: bytes, as: UTF8.self)
}

// The names in the directory `path`, or nil if it is none.
func __tsNamesIn(_ path: String) -> [String]? {
    guard let dir = __tsWithPath(path, { __tsCOpendir($0) }) else { return nil }
    var names: [String] = []
    while let entry = __tsCReaddir(dir) {
        let name = __tsPathText(entry.advanced(by: __tsEntryName()))
        if name != "." && name != ".." {
            names.append(name)
        }
    }
    _ = __tsCClosedir(dir)
    return names
}

func __tsIsLink(_ path: String) -> Bool {
    let to = UnsafeMutablePointer<UInt8>.allocate(capacity: 1)
    defer { to.deallocate() }
    return __tsWithPath(path) { __tsCReadlink($0, to, 1) } >= 0
}

func __tsJoinPath(_ dir: String, _ name: String) -> String {
    return dir.hasSuffix("/") ? dir + name : dir + "/" + name
}

// Removes what is at `path`, directories with all that is in them. What a
// symbolic link leads to stays.
func __tsRemoveTree(_ path: String) -> Bool {
    if __tsRemoveFile(path) {
        return true
    }
    guard !__tsIsLink(path), let names = __tsNamesIn(path) else { return false }
    for name in names where !__tsRemoveTree(__tsJoinPath(path, name)) {
        return false
    }
    return __tsRemoveFile(path)
}

func __tsCopyTree(_ from: String, _ to: String) -> Bool {
    guard let names = __tsNamesIn(from) else {
        guard let bytes = __tsReadFile(from) else { return false }
        return __tsWriteFile(to, bytes)
    }
    guard __tsWithPath(to, { __tsCMkdir($0, 0o777) }) == 0 else { return false }
    for name in names where !__tsCopyTree(__tsJoinPath(from, name), __tsJoinPath(to, name)) {
        return false
    }
    return true
}

func __tsSizeOfFile(_ path: String) -> Int? {
    guard let f = FileHandle(forReadingAtPath: path) else { return nil }
    return Int(f.seekToEndOfFile())
}

struct ObjCBool: ExpressibleByBooleanLiteral, CustomStringConvertible, Equatable, Sendable {
    var boolValue: Bool
    init(_ value: Bool) { boolValue = value }
    init(booleanLiteral value: Bool) { boolValue = value }
    var description: String { boolValue ? "true" : "false" }
}

struct FileAttributeKey: RawRepresentable, Hashable, Sendable {
    let rawValue: String
    init(rawValue: String) { self.rawValue = rawValue }
    init(_ rawValue: String) { self.rawValue = rawValue }
    static let size = FileAttributeKey("NSFileSize")
    static let type = FileAttributeKey("NSFileType")
}

struct FileAttributeType: RawRepresentable, Hashable, Sendable {
    let rawValue: String
    init(rawValue: String) { self.rawValue = rawValue }
    static let typeDirectory = FileAttributeType(rawValue: "NSFileTypeDirectory")
    static let typeRegular = FileAttributeType(rawValue: "NSFileTypeRegular")
    static let typeSymbolicLink = FileAttributeType(rawValue: "NSFileTypeSymbolicLink")
}

// What a directory holds, and what those in it hold: `enumerator(atPath:)`.
final class __DirectoryWalk: Sequence, IteratorProtocol {
    let _root: String
    let _hidden: Bool
    let _deep: Bool
    let _make: (String, Bool) -> Any
    // The names not yet given in each directory, the last first, and the
    // path to it.
    var _open: [[String]]
    var _paths: [String] = [""]
    var _last = ""
    init(_ root: String, _ names: [String], hidden: Bool, deep: Bool, _ make: @escaping (String, Bool) -> Any) {
        _root = root
        _hidden = hidden
        _deep = deep
        _make = make
        _open = [names.reversed()]
    }
    // How deep the last one is: 1 for those in the directory itself.
    var level: Int { _open.count - (_entered ? 1 : 0) }
    var _entered = false
    var fileAttributes: [FileAttributeKey: Any]? {
        return try? FileManager.default.attributesOfItem(atPath: __tsJoinPath(_root, _last))
    }
    func skipDescendants() {
        if _entered {
            _open.removeLast()
            _paths.removeLast()
            _entered = false
        }
    }
    func skipDescendents() {
        skipDescendants()
    }
    func nextObject() -> Any? {
        _entered = false
        while let names = _open.last {
            guard let name = names.last else {
                _open.removeLast()
                _paths.removeLast()
                continue
            }
            _open[_open.count - 1].removeLast()
            if !_hidden && name.hasPrefix(".") {
                continue
            }
            _last = _paths[_paths.count - 1] + name
            let path = __tsJoinPath(_root, _last)
            let inner = __tsIsLink(path) ? nil : __tsNamesIn(path)
            if _deep, let inner = inner {
                _open.append(inner.reversed())
                _paths.append(_last + "/")
                _entered = true
            }
            return _make(_last, inner != nil)
        }
        return nil
    }
    func next() -> Any? { nextObject() }
    var allObjects: [Any] {
        var out: [Any] = []
        while let x = nextObject() {
            out.append(x)
        }
        return out
    }
}

final class FileManager: @unchecked Sendable {
    typealias DirectoryEnumerator = __DirectoryWalk
    static let `default` = FileManager()
    init() {}

    var currentDirectoryPath: String {
        let to = UnsafeMutablePointer<UInt8>.allocate(capacity: 4097)
        defer { to.deallocate() }
        return __tsCGetcwd(to, 4097).map { __tsPathText($0) } ?? ""
    }
    @discardableResult func changeCurrentDirectoryPath(_ path: String) -> Bool {
        return __tsWithPath(path) { __tsCChdir($0) } == 0
    }

    func fileExists(atPath path: String) -> Bool {
        return __tsFileExists(path)
    }
    func fileExists(atPath path: String, isDirectory: inout ObjCBool) -> Bool {
        isDirectory = ObjCBool(__tsNamesIn(path) != nil)
        return isDirectory.boolValue || __tsFileExists(path)
    }
    func isReadableFile(atPath path: String) -> Bool {
        return __tsWithPath(path) { __tsCAccess($0, 4) } == 0
    }
    func isWritableFile(atPath path: String) -> Bool {
        return __tsWithPath(path) { __tsCAccess($0, 2) } == 0
    }
    func isExecutableFile(atPath path: String) -> Bool {
        return __tsWithPath(path) { __tsCAccess($0, 1) } == 0
    }

    func contents(atPath path: String) -> Data? {
        return __tsReadFile(path).map { Data(Array($0.utf8)) }
    }
    @discardableResult func createFile(
        atPath path: String, contents data: Data?, attributes: [FileAttributeKey: Any]? = nil
    ) -> Bool {
        return __tsWriteFile(path, __tsStringFromBytes(data?.__bytes ?? []))
    }
    func contentsEqual(atPath path1: String, andPath path2: String) -> Bool {
        if let a = __tsNamesIn(path1), let b = __tsNamesIn(path2) {
            return a.sorted() == b.sorted()
                && !a.contains { !contentsEqual(atPath: __tsJoinPath(path1, $0), andPath: __tsJoinPath(path2, $0)) }
        }
        guard let a = __tsReadFile(path1), let b = __tsReadFile(path2) else { return false }
        return Array(a.utf8) == Array(b.utf8)
    }

    func removeItem(atPath path: String) throws {
        if !__tsRemoveTree(path) {
            throw __FoundationError(path: path)
        }
    }
    func moveItem(atPath from: String, toPath to: String) throws {
        // `rename` would replace what is there.
        let there = __tsFileExists(to) || __tsNamesIn(to) != nil
        if there || __tsWithPath(from, { f in __tsWithPath(to) { __tsCRename(f, $0) } }) != 0 {
            throw __FoundationError(path: there ? to : from)
        }
    }
    func copyItem(atPath from: String, toPath to: String) throws {
        let there = __tsFileExists(to) || __tsNamesIn(to) != nil
        if there || !__tsCopyTree(from, to) {
            throw __FoundationError(path: there ? to : from)
        }
    }

    func createDirectory(
        atPath path: String, withIntermediateDirectories: Bool, attributes: [FileAttributeKey: Any]? = nil
    ) throws {
        if withIntermediateDirectories {
            if __tsNamesIn(path) != nil {
                return
            }
            let parts = path.split(separator: "/")
            if parts.count > 1 {
                let parent = (path.hasPrefix("/") ? "/" : "") + parts.dropLast().joined(separator: "/")
                try createDirectory(atPath: parent, withIntermediateDirectories: true)
            }
        }
        if __tsWithPath(path, { __tsCMkdir($0, 0o777) }) != 0 {
            throw __FoundationError(path: path)
        }
    }
    func contentsOfDirectory(atPath path: String) throws -> [String] {
        guard let names = __tsNamesIn(path) else { throw __FoundationError(path: path) }
        return names
    }
    func subpathsOfDirectory(atPath path: String) throws -> [String] {
        var out: [String] = []
        for name in try contentsOfDirectory(atPath: path) {
            out.append(name)
            let inner = __tsJoinPath(path, name)
            if !__tsIsLink(inner) && __tsNamesIn(inner) != nil {
                for deeper in try subpathsOfDirectory(atPath: inner) {
                    out.append(name + "/" + deeper)
                }
            }
        }
        return out
    }
    func enumerator(atPath path: String) -> FileManager.DirectoryEnumerator? {
        guard let names = __tsNamesIn(path) else { return nil }
        return __DirectoryWalk(path, names, hidden: true, deep: true) { name, _ in name }
    }
    func subpaths(atPath path: String) -> [String]? {
        return try? subpathsOfDirectory(atPath: path)
    }
    func attributesOfItem(atPath path: String) throws -> [FileAttributeKey: Any] {
        if __tsIsLink(path) {
            return [.type: FileAttributeType.typeSymbolicLink]
        }
        if __tsNamesIn(path) != nil {
            return [.type: FileAttributeType.typeDirectory]
        }
        guard let size = __tsSizeOfFile(path) else { throw __FoundationError(path: path) }
        return [.type: FileAttributeType.typeRegular, .size: size]
    }
    func destinationOfSymbolicLink(atPath path: String) throws -> String {
        let to = UnsafeMutablePointer<UInt8>.allocate(capacity: 4097)
        defer { to.deallocate() }
        let n = __tsWithPath(path) { __tsCReadlink($0, to, 4096) }
        guard n >= 0 else { throw __FoundationError(path: path) }
        to[n] = 0
        return __tsPathText(to)
    }
    func displayName(atPath path: String) -> String {
        return path.split(separator: "/").last.map { String($0) } ?? path
    }
}

func __tsOpenPath(_ path: String, _ mode: String) -> UnsafeMutableRawPointer? {
    return __tsWithPath(path) { p in __tsWithPath(mode) { __tsCFopen(p, $0) } }
}

// An open file, or one of the three that every program has.
final class FileHandle {
    let __standard: Int32
    var __file: UnsafeMutableRawPointer?
    var __path: String

    init(__standard: Int32) {
        self.__standard = __standard
        __file = nil
        __path = ""
    }
    init?(forReadingAtPath path: String) {
        guard let f = __tsOpenPath(path, "rb") else { return nil }
        __standard = -1
        __file = f
        __path = path
    }
    init?(forWritingAtPath path: String) {
        guard let f = __tsOpenPath(path, "r+b") else { return nil }
        __standard = -1
        __file = f
        __path = path
    }
    init?(forUpdatingAtPath path: String) {
        guard let f = __tsOpenPath(path, "r+b") else { return nil }
        __standard = -1
        __file = f
        __path = path
    }
    deinit {
        if let f = __file {
            _ = __tsCFclose(f)
        }
    }

    static var standardInput: FileHandle { FileHandle(__standard: 0) }
    static var standardOutput: FileHandle { FileHandle(__standard: 1) }
    static var standardError: FileHandle { FileHandle(__standard: 2) }

    var fileDescriptor: Int32 {
        if let f = __file {
            return __tsCFileno(f)
        }
        return __standard
    }

    func write(_ data: Data) {
        do {
            try write(contentsOf: data)
        } catch {
            fatalError("cannot write to the file")
        }
    }
    func write(contentsOf data: Data) throws {
        let bytes = data.__bytes
        if __standard > 0 {
            if !__tsWriteStream(Int(__standard), __tsStringFromBytes(bytes)) {
                throw __FoundationError(path: __path)
            }
            return
        }
        guard let f = __file else { throw __FoundationError(path: __path) }
        let p = UnsafeMutablePointer<UInt8>.allocate(capacity: bytes.count + 1)
        defer { p.deallocate() }
        for i in 0..<bytes.count {
            p[i] = bytes[i]
        }
        // C wants a file positioned between reading and writing it.
        _ = __tsCFseek(f, 0, 1)
        if __tsCFwrite(p, 1, bytes.count, f) != bytes.count || __tsCFflush(f) != 0 {
            throw __FoundationError(path: __path)
        }
    }

    // Up to `count` bytes, fewer at the end.
    func __read(_ count: Int) -> [UInt8] {
        var out: [UInt8] = []
        if __standard == 0 {
            while out.count < count, let line = readLine(strippingNewline: false) {
                out += Array(line.utf8)
            }
            return out
        }
        guard let f = __file else { return out }
        _ = __tsCFseek(f, 0, 1)
        let size = min(count, 65536)
        let p = UnsafeMutablePointer<UInt8>.allocate(capacity: size + 1)
        defer { p.deallocate() }
        while out.count < count {
            let got = __tsCFread(p, 1, min(size, count - out.count), f)
            if got <= 0 {
                break
            }
            for i in 0..<got {
                out.append(p[i])
            }
        }
        return out
    }
    func readDataToEndOfFile() -> Data { Data(__read(Int.max)) }
    func readData(ofLength length: Int) -> Data { Data(__read(length)) }
    func readToEnd() throws -> Data? {
        let bytes = __read(Int.max)
        return bytes.isEmpty ? nil : Data(bytes)
    }
    func read(upToCount count: Int) throws -> Data? {
        let bytes = __read(count)
        return bytes.isEmpty ? nil : Data(bytes)
    }
    var availableData: Data { Data(__read(__standard == 0 ? 1 : Int.max)) }

    func __seek(_ offset: Int, _ from: Int32) -> Bool {
        guard let f = __file else { return false }
        return __tsCFseek(f, offset, from) == 0
    }
    var offsetInFile: UInt64 {
        guard let f = __file else { return 0 }
        return UInt64(max(__tsCFtell(f), 0))
    }
    func offset() throws -> UInt64 { offsetInFile }
    @discardableResult func seekToEndOfFile() -> UInt64 {
        _ = __seek(0, 2)
        return offsetInFile
    }
    @discardableResult func seekToEnd() throws -> UInt64 {
        if !__seek(0, 2) {
            throw __FoundationError(path: __path)
        }
        return offsetInFile
    }
    func seek(toFileOffset offset: UInt64) { _ = __seek(Int(offset), 0) }
    func seek(toOffset offset: UInt64) throws {
        if !__seek(Int(offset), 0) {
            throw __FoundationError(path: __path)
        }
    }
    func truncate(atOffset offset: UInt64) throws {
        guard let f = __file, __tsCFtruncate(__tsCFileno(f), Int(offset)) == 0, __seek(Int(offset), 0) else {
            throw __FoundationError(path: __path)
        }
    }
    func truncateFile(atOffset offset: UInt64) { try? truncate(atOffset: offset) }
    func synchronizeFile() {}
    func synchronize() throws {}
    func closeFile() {
        if let f = __file {
            _ = __tsCFclose(f)
        }
        __file = nil
    }
    func close() throws { closeFile() }
}
