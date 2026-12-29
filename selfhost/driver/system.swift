// What the driver needs of the operating system, from the C library:
// other programs, the environment, directories and standard error.
import Foundation

@_extern(c, "fork") func c_fork() -> Int32
@_extern(c, "execvp") func c_execvp(
    _ file: UnsafeMutablePointer<UInt8>, _ argv: UnsafeMutablePointer<Int>
) -> Int32
@_extern(c, "waitpid") func c_waitpid(_ pid: Int32, _ status: UnsafeMutablePointer<Int32>, _ options: Int32) -> Int32
@_extern(c, "pipe") func c_pipe(_ ends: UnsafeMutablePointer<Int32>) -> Int32
@_extern(c, "dup2") func c_dup2(_ from: Int32, _ to: Int32) -> Int32
@_extern(c, "close") func c_close(_ fd: Int32) -> Int32
@_extern(c, "read") func c_read(_ fd: Int32, _ to: UnsafeMutablePointer<UInt8>, _ count: Int) -> Int
@_extern(c, "write") func c_write(_ fd: Int32, _ from: UnsafeMutablePointer<UInt8>, _ count: Int) -> Int
@_extern(c, "_exit") func c_exitNow(_ code: Int32)
@_extern(c, "exit") func c_exit(_ code: Int32)
@_extern(c, "getpid") func c_getpid() -> Int32
@_extern(c, "getenv") func c_getenv(_ name: UnsafeMutablePointer<UInt8>) -> UnsafeMutablePointer<UInt8>?
@_extern(c, "realpath") func c_realpath(
    _ path: UnsafeMutablePointer<UInt8>, _ to: UnsafeMutablePointer<UInt8>
) -> UnsafeMutablePointer<UInt8>?
@_extern(c, "mkdir") func c_mkdir(_ path: UnsafeMutablePointer<UInt8>, _ mode: UInt32) -> Int32
@_extern(c, "rmdir") func c_rmdir(_ path: UnsafeMutablePointer<UInt8>) -> Int32
@_extern(c, "rename") func c_rename(_ from: UnsafeMutablePointer<UInt8>, _ to: UnsafeMutablePointer<UInt8>) -> Int32
@_extern(c, "fopen") func c_fopen(
    _ path: UnsafeMutablePointer<UInt8>, _ mode: UnsafeMutablePointer<UInt8>
) -> UnsafeMutableRawPointer?
@_extern(c, "fclose") func c_fclose(_ file: UnsafeMutableRawPointer) -> Int32
@_extern(c, "fread") func c_fread(
    _ to: UnsafeMutablePointer<UInt8>, _ size: Int, _ count: Int, _ file: UnsafeMutableRawPointer
) -> Int
@_extern(c, "fwrite") func c_fwrite(
    _ from: UnsafeMutablePointer<UInt8>, _ size: Int, _ count: Int, _ file: UnsafeMutableRawPointer
) -> Int
@_extern(c, "ferror") func c_ferror(_ file: UnsafeMutableRawPointer) -> Int32
@_extern(c, "fileno") func c_fileno(_ file: UnsafeMutableRawPointer) -> Int32
@_extern(c, "flock") func c_flock(_ fd: Int32, _ operation: Int32) -> Int32
@_extern(c, "closedir") func c_closedir(_ dir: UnsafeMutableRawPointer) -> Int32

// The third resource is the stack, on Linux and macOS.
@_extern(c, "getrlimit") func c_getrlimit(_ resource: Int32, _ limit: UnsafeMutablePointer<UInt>) -> Int32
@_extern(c, "setrlimit") func c_setrlimit(_ resource: Int32, _ limit: UnsafeMutablePointer<UInt>) -> Int32

@_extern(c, "strerror") func c_strerror(_ code: Int32) -> UnsafeMutablePointer<UInt8>

#if os(macOS)
@_extern(c, "__error") func c_errno() -> UnsafeMutablePointer<Int32>
#else
@_extern(c, "__errno_location") func c_errno() -> UnsafeMutablePointer<Int32>
#endif

#if os(macOS) && arch(x86_64)
@_extern(c, "opendir$INODE64") func c_opendir(_ path: UnsafeMutablePointer<UInt8>) -> UnsafeMutableRawPointer?
@_extern(c, "readdir$INODE64") func c_readdir(_ dir: UnsafeMutableRawPointer) -> UnsafeMutablePointer<UInt8>?
#else
@_extern(c, "opendir") func c_opendir(_ path: UnsafeMutablePointer<UInt8>) -> UnsafeMutableRawPointer?
@_extern(c, "readdir") func c_readdir(_ dir: UnsafeMutableRawPointer) -> UnsafeMutablePointer<UInt8>?
#endif

// Where a `struct dirent` holds the entry's name.
#if os(macOS)
let direntName = 21
#else
let direntName = 19
#endif

// A copy of `s` that ends with a zero byte. The caller deallocates it.
func cString(_ s: String) -> UnsafeMutablePointer<UInt8> {
    let bytes = Array(s.utf8)
    let p = UnsafeMutablePointer<UInt8>.allocate(capacity: bytes.count + 1)
    for i in 0..<bytes.count {
        p[i] = bytes[i]
    }
    p[bytes.count] = 0
    return p
}

func fromCString(_ p: UnsafeMutablePointer<UInt8>) -> String {
    var bytes: [UInt8] = []
    while p[bytes.count] != 0 {
        bytes.append(p[bytes.count])
    }
    return String(decoding: bytes, as: UTF8.self)
}

// The value of an environment variable, or nil.
func environment(_ name: String) -> String? {
    let n = cString(name)
    defer { n.deallocate() }
    return c_getenv(n).map { fromCString($0) }
}

// Why the last call to the system failed, in Rust's words.
func systemError() -> String {
    let code = c_errno()[0]
    return "\(fromCString(c_strerror(code))) (os error \(code))"
}

func printError(_ text: String) {
    _ = writeAll(2, text + "\n")
}

// Writes `text` to the open file `file`, and says whether it could.
func writeAll(_ file: Int32, _ text: String) -> Bool {
    let bytes = cString(text)
    defer { bytes.deallocate() }
    let count = text.utf8.count
    var done = 0
    while done < count {
        let n = c_write(file, bytes.advanced(by: done), count - done)
        if n <= 0 {
            return false
        }
        done += n
    }
    return true
}

// Makes room for deeply nested programs: every pass follows the nesting of
// statements and expressions, and the checker takes its whole state along.
func growStack() {
    // How much this process may use, and how much it may ask for.
    let limit = UnsafeMutablePointer<UInt>.allocate(capacity: 2)
    defer { limit.deallocate() }
    guard c_getrlimit(3, limit) == 0 else { return }
    let wanted = min(limit[1], 64 << 20)
    guard limit[0] < wanted else { return }
    limit[0] = wanted
    guard c_setrlimit(3, limit) == 0 else { return }
    // Linux lets the stack grow to the new limit at once, macOS only in a
    // program that starts after the change.
    #if os(macOS)
    become(CommandLine.arguments)
    #endif
}

// Replaces this process by `command`, which is looked up in PATH if it has
// no `/`. Returns only if that fails.
func become(_ command: [String]) {
    // The arguments' addresses, and a null pointer.
    let argv = UnsafeMutablePointer<Int>.allocate(capacity: command.count + 1)
    for i in 0..<command.count {
        argv[i] = Int(bitPattern: UnsafeMutableRawPointer(cString(command[i])))
    }
    argv[command.count] = 0
    _ = c_execvp(cString(command[0]), argv)
}

// Runs `command` to its end and returns its exit code (127 if it could not
// be started, and 134 if a signal ended it).
func run(_ command: [String]) -> Int32 {
    let pid = c_fork()
    if pid == 0 {
        become(command)
        c_exitNow(127)
    }
    return pid < 0 ? 127 : wait(pid)
}

func wait(_ pid: Int32) -> Int32 {
    let status = UnsafeMutablePointer<Int32>.allocate(capacity: 1)
    defer { status.deallocate() }
    status[0] = 0
    // A signal may interrupt the wait.
    while c_waitpid(pid, status, 0) < 0 {}
    let s = status[0]
    return s & 0x7f == 0 ? (s >> 8) & 0xff : 134
}

struct ProgramResult {
    let code: Int32
    // What it printed.
    let bytes: [UInt8]
    let errors: String

    var output: String {
        return String(decoding: bytes, as: UTF8.self)
    }
}

// Runs `command` and keeps what it prints. It must not print more to
// standard error than a pipe holds, because that is read last. Its standard
// input is the file `input`, or this program's.
func capture(_ command: [String], input: String? = nil) -> ProgramResult {
    let ends = UnsafeMutablePointer<Int32>.allocate(capacity: 4)
    defer { ends.deallocate() }
    if c_pipe(ends) != 0 {
        return ProgramResult(code: 127, bytes: [], errors: "")
    }
    if c_pipe(ends.advanced(by: 2)) != 0 {
        _ = c_close(ends[0])
        _ = c_close(ends[1])
        return ProgramResult(code: 127, bytes: [], errors: "")
    }
    let pid = c_fork()
    if pid == 0 {
        _ = c_dup2(ends[1], 1)
        _ = c_dup2(ends[3], 2)
        for i in 0..<4 {
            _ = c_close(ends[i])
        }
        if let path = input {
            guard let file = openFile(path, "rb") else {
                c_exitNow(127)
                return ProgramResult(code: 127, bytes: [], errors: "")
            }
            _ = c_dup2(c_fileno(file), 0)
        }
        become(command)
        c_exitNow(127)
    }
    _ = c_close(ends[1])
    _ = c_close(ends[3])
    let bytes = readAll(ends[0])
    let errors = String(decoding: readAll(ends[2]), as: UTF8.self)
    return ProgramResult(code: pid < 0 ? 127 : wait(pid), bytes: bytes, errors: errors)
}

// What `command` prints, or nil if it fails. Its errors go where this
// program's go, or nowhere if it is to be `quiet`.
func output(_ command: [String], quiet: Bool = false) -> String? {
    let ends = UnsafeMutablePointer<Int32>.allocate(capacity: 2)
    defer { ends.deallocate() }
    if c_pipe(ends) != 0 {
        return nil
    }
    let pid = c_fork()
    if pid == 0 {
        _ = c_dup2(ends[1], 1)
        _ = c_close(ends[0])
        _ = c_close(ends[1])
        if quiet, let null = openFile("/dev/null", "wb") {
            _ = c_dup2(c_fileno(null), 2)
        }
        become(command)
        c_exitNow(127)
    }
    _ = c_close(ends[1])
    let bytes = readAll(ends[0])
    return pid > 0 && wait(pid) == 0 ? String(decoding: bytes, as: UTF8.self) : nil
}

// Reads `file` to its end and closes it.
func readAll(_ file: Int32) -> [UInt8] {
    let size = 65536
    let buffer = UnsafeMutablePointer<UInt8>.allocate(capacity: size)
    var bytes: [UInt8] = []
    while true {
        let n = c_read(file, buffer, size)
        if n <= 0 {
            break
        }
        for i in 0..<n {
            bytes.append(buffer[i])
        }
    }
    buffer.deallocate()
    _ = c_close(file)
    return bytes
}

// The names in a directory, but for `.` and `..`, or nil if there is no
// directory `path`.
func directory(_ path: String) -> [String]? {
    let p = cString(path)
    defer { p.deallocate() }
    guard let dir = c_opendir(p) else {
        return nil
    }
    var names: [String] = []
    while let entry = c_readdir(dir) {
        let name = fromCString(entry.advanced(by: direntName))
        if name != "." && name != ".." {
            names.append(name)
        }
    }
    _ = c_closedir(dir)
    return names
}

func isDirectory(_ path: String) -> Bool {
    return directory(path) != nil
}

// Creates the directory `path` and those it is in, and says whether it is
// there.
func makeDirectory(_ path: String) -> Bool {
    if isDirectory(path) {
        return true
    }
    if let parent = parentPath(path), !makeDirectory(parent) {
        return false
    }
    let p = cString(path)
    defer { p.deallocate() }
    return c_mkdir(p, 0o777) == 0 || isDirectory(path)
}

// Writes `text` to the file `path`, and says whether it could.
func writeFile(_ path: String, _ text: String) -> Bool {
    do {
        try text.write(toFile: path, atomically: false, encoding: .utf8)
        return true
    } catch {
        return false
    }
}

func openFile(_ path: String, _ mode: String) -> UnsafeMutableRawPointer? {
    let p = cString(path)
    let m = cString(mode)
    defer {
        p.deallocate()
        m.deallocate()
    }
    return c_fopen(p, m)
}

// The contents of a file, or nil if it cannot be read.
func readBytes(_ path: String) -> [UInt8]? {
    guard let file = openFile(path, "rb") else {
        return nil
    }
    let size = 65536
    let buffer = UnsafeMutablePointer<UInt8>.allocate(capacity: size)
    defer {
        buffer.deallocate()
        _ = c_fclose(file)
    }
    var bytes: [UInt8] = []
    while true {
        let n = c_fread(buffer, 1, size, file)
        if n == 0 {
            return c_ferror(file) == 0 ? bytes : nil
        }
        for i in 0..<n {
            bytes.append(buffer[i])
        }
    }
}

// The text of the file `path`.
func readText(_ path: String) throws -> String {
    guard let bytes = readBytes(path) else {
        throw UsageError(message: "cannot read '\(path)': \(systemError())")
    }
    guard let text = validText(bytes) else {
        throw UsageError(message: "cannot read '\(path)': \(invalidText)")
    }
    return text
}

// The text that `bytes` encode, or nil if they are not UTF-8.
func validText(_ bytes: [UInt8]) -> String? {
    let text = String(decoding: bytes, as: UTF8.self)
    return Array(text.utf8) == bytes ? text : nil
}

let invalidText = "stream did not contain valid UTF-8"

// Writes `bytes` to the file `path`, and says whether it could.
func writeBytes(_ path: String, _ bytes: [UInt8]) -> Bool {
    guard let file = openFile(path, "wb") else {
        return false
    }
    let buffer = UnsafeMutablePointer<UInt8>.allocate(capacity: bytes.count + 1)
    defer { buffer.deallocate() }
    for i in 0..<bytes.count {
        buffer[i] = bytes[i]
    }
    let written = c_fwrite(buffer, 1, bytes.count, file)
    return c_fclose(file) == 0 && written == bytes.count
}

func renameFile(_ from: String, _ to: String) -> Bool {
    let f = cString(from)
    let t = cString(to)
    defer {
        f.deallocate()
        t.deallocate()
    }
    return c_rename(f, t) == 0
}

// Removes a directory and all that is in it. `rm` does not follow symbolic
// links.
func removeTree(_ path: String) -> Bool {
    return run(["rm", "-rf", "--", path]) == 0
}

func removeFile(_ path: String) {
    do {
        try FileManager.default.removeItem(atPath: path)
    } catch {
    }
}

func removeDirectory(_ path: String) {
    let p = cString(path)
    _ = c_rmdir(p)
    p.deallocate()
}

// `path` without symbolic links, or nil if there is nothing there.
func realPath(_ path: String) -> String? {
    let p = cString(path)
    // PATH_MAX is 4096 on Linux and 1024 on macOS.
    let buffer = UnsafeMutablePointer<UInt8>.allocate(capacity: 4097)
    defer {
        p.deallocate()
        buffer.deallocate()
    }
    return c_realpath(p, buffer).map { fromCString($0) }
}

// Paths.

func fileName(_ path: String) -> String {
    return path.split(separator: "/").last.map { String($0) } ?? path
}

// The directory `path` is in, or nil if it has no `/` but at the start.
func parentPath(_ path: String) -> String? {
    let chars = Array(path)
    var end = chars.count
    while end > 0 && chars[end - 1] == "/" {
        end -= 1
    }
    while end > 0 && chars[end - 1] != "/" {
        end -= 1
    }
    while end > 0 && chars[end - 1] == "/" {
        end -= 1
    }
    return end == 0 ? nil : String(chars[0..<end])
}

func joinPath(_ dir: String, _ name: String) -> String {
    return dir == "." || dir.isEmpty ? name : dir.hasSuffix("/") ? dir + name : dir + "/" + name
}

// `a/b.swift` without `.swift`.
func withoutExtension(_ path: String) -> String {
    let name = Array(fileName(path))
    var dot = name.count - 1
    while dot > 0 && name[dot] != "." {
        dot -= 1
    }
    return dot > 0 ? String(path.dropLast(name.count - dot)) : path
}
