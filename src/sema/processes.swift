// Foundation's `Process` and `Pipe`, for programs that run others. They need
// an operating system with processes.

#if os(WASI)
func __tsCFork() -> Int32 { -1 }
func __tsCExecv(_ path: UnsafeMutablePointer<UInt8>, _ args: UnsafeMutablePointer<Int>) -> Int32 { -1 }
func __tsCExecve(
    _ path: UnsafeMutablePointer<UInt8>, _ args: UnsafeMutablePointer<Int>, _ names: UnsafeMutablePointer<Int>
) -> Int32 { -1 }
func __tsCWaitpid(_ pid: Int32, _ status: UnsafeMutablePointer<Int32>, _ options: Int32) -> Int32 { -1 }
func __tsCPipe(_ ends: UnsafeMutablePointer<Int32>) -> Int32 { -1 }
func __tsCDup2(_ from: Int32, _ to: Int32) -> Int32 { -1 }
func __tsCKill(_ pid: Int32, _ signal: Int32) -> Int32 { -1 }
func __tsCFdopen(_ fd: Int32, _ mode: UnsafeMutablePointer<UInt8>) -> UnsafeMutableRawPointer? { nil }
func __tsCExitNow(_ code: Int32) {}
func __tsCClose(_ fd: Int32) -> Int32 { -1 }
#else
@_extern(c, "fork") func __tsCFork() -> Int32
@_extern(c, "execv") func __tsCExecv(
    _ path: UnsafeMutablePointer<UInt8>, _ args: UnsafeMutablePointer<Int>
) -> Int32
@_extern(c, "execve") func __tsCExecve(
    _ path: UnsafeMutablePointer<UInt8>, _ args: UnsafeMutablePointer<Int>, _ names: UnsafeMutablePointer<Int>
) -> Int32
@_extern(c, "waitpid") func __tsCWaitpid(
    _ pid: Int32, _ status: UnsafeMutablePointer<Int32>, _ options: Int32
) -> Int32
@_extern(c, "pipe") func __tsCPipe(_ ends: UnsafeMutablePointer<Int32>) -> Int32
@_extern(c, "dup2") func __tsCDup2(_ from: Int32, _ to: Int32) -> Int32
@_extern(c, "kill") func __tsCKill(_ pid: Int32, _ signal: Int32) -> Int32
@_extern(c, "fdopen") func __tsCFdopen(
    _ fd: Int32, _ mode: UnsafeMutablePointer<UInt8>
) -> UnsafeMutableRawPointer?
@_extern(c, "_exit") func __tsCExitNow(_ code: Int32)
@_extern(c, "close") func __tsCClose(_ fd: Int32) -> Int32
#endif

final class Pipe {
    let fileHandleForReading: FileHandle
    let fileHandleForWriting: FileHandle
    init() {
        let ends = UnsafeMutablePointer<Int32>.allocate(capacity: 2)
        defer { ends.deallocate() }
        guard __tsCPipe(ends) == 0 else { fatalError("cannot make a pipe") }
        fileHandleForReading = FileHandle(__standard: -1)
        fileHandleForWriting = FileHandle(__standard: -1)
        fileHandleForReading.__file = __tsWithPath("rb") { __tsCFdopen(ends[0], $0) }
        fileHandleForWriting.__file = __tsWithPath("wb") { __tsCFdopen(ends[1], $0) }
    }
}

// Texts as C's arrays of them, which end with a zero.
func __tsTexts(_ all: [String]) -> UnsafeMutablePointer<Int> {
    let out = UnsafeMutablePointer<Int>.allocate(capacity: all.count + 1)
    for (i, s) in all.enumerated() {
        let bytes = Array(s.utf8)
        let p = UnsafeMutablePointer<UInt8>.allocate(capacity: bytes.count + 1)
        for k in 0..<bytes.count {
            p[k] = bytes[k]
        }
        p[bytes.count] = 0
        out[i] = Int(bitPattern: UnsafeMutableRawPointer(p))
    }
    out[all.count] = 0
    return out
}
func __tsText(_ p: UnsafeMutablePointer<Int>, _ i: Int) -> UnsafeMutablePointer<UInt8> {
    return UnsafeMutableRawPointer(bitPattern: p[i])!.assumingMemoryBound(to: UInt8.self)
}
func __tsFreeTexts(_ p: UnsafeMutablePointer<Int>) {
    var i = 0
    while p[i] != 0 {
        __tsText(p, i).deallocate()
        i += 1
    }
    p.deallocate()
}

// The open file that `stream` stands for, or -1.
func __tsEnd(_ stream: Any?, _ reads: Bool) -> Int32 {
    if let pipe = stream as? Pipe {
        return (reads ? pipe.fileHandleForReading : pipe.fileHandleForWriting).fileDescriptor
    }
    if let file = stream as? FileHandle {
        return file.fileDescriptor
    }
    return -1
}
func __tsClosePipe(_ stream: Any?, _ reads: Bool) {
    if let pipe = stream as? Pipe {
        (reads ? pipe.fileHandleForReading : pipe.fileHandleForWriting).closeFile()
    }
}

final class Process {
    enum TerminationReason: Int, Sendable { case exit = 1, uncaughtSignal }

    var executableURL: URL?
    var arguments: [String]?
    var environment: [String: String]?
    var currentDirectoryURL: URL?
    var standardInput: Any?
    var standardOutput: Any?
    var standardError: Any?
    var terminationHandler: ((Process) -> Void)?
    private(set) var processIdentifier: Int32 = 0
    var __status: Int32?

    init() {}

    class func run(
        _ url: URL, arguments: [String], terminationHandler: ((Process) -> Void)? = nil
    ) throws -> Process {
        let p = Process()
        p.executableURL = url
        p.arguments = arguments
        p.terminationHandler = terminationHandler
        try p.run()
        return p
    }

    func run() throws {
        let path = executableURL?.path ?? ""
        guard processIdentifier == 0, __tsNamesIn(path) == nil, FileManager.default.isExecutableFile(atPath: path) else {
            throw __FoundationError(path: path)
        }
        if let d = currentDirectoryURL, __tsNamesIn(d.path) == nil {
            throw __FoundationError(path: d.path)
        }
        // All that the new process needs is made before there is one.
        let args = __tsTexts([path] + (arguments ?? []))
        let names = environment.map { all in __tsTexts(all.map { $0.key + "=" + $0.value }) }
        let program = __tsTexts([path, currentDirectoryURL?.path ?? "."])
        defer {
            __tsFreeTexts(args)
            __tsFreeTexts(program)
            if let names {
                __tsFreeTexts(names)
            }
        }
        let (i, o, e) = (
            __tsEnd(standardInput, true), __tsEnd(standardOutput, false), __tsEnd(standardError, false)
        )
        // What was printed so far is not printed twice.
        _ = __tsWriteStream(1, "")
        let pid = __tsCFork()
        if pid == 0 {
            if i >= 0 {
                _ = __tsCDup2(i, 0)
            }
            if o >= 0 {
                _ = __tsCDup2(o, 1)
            }
            if e >= 0 {
                _ = __tsCDup2(e, 2)
            }
            __tsCloseOthers()
            _ = __tsCChdir(__tsText(program, 1))
            let file = __tsText(program, 0)
            if let names {
                _ = __tsCExecve(file, args, names)
            } else {
                _ = __tsCExecv(file, args)
            }
            __tsCExitNow(127)
        }
        guard pid > 0 else { throw __FoundationError(path: path) }
        processIdentifier = pid
        // The other side of a pipe is the new process's now.
        __tsClosePipe(standardInput, true)
        __tsClosePipe(standardOutput, false)
        __tsClosePipe(standardError, false)
    }

    // Takes note if the process has ended, and waits for that if `wait`.
    func __check(_ wait: Bool) {
        if __status != nil || processIdentifier == 0 {
            return
        }
        let status = UnsafeMutablePointer<Int32>.allocate(capacity: 1)
        defer { status.deallocate() }
        status[0] = 0
        // (1 is `WNOHANG`.)
        if __tsCWaitpid(processIdentifier, status, wait ? 0 : 1) == processIdentifier {
            __status = status[0]
            if let done = terminationHandler {
                terminationHandler = nil
                done(self)
            }
        }
    }
    func waitUntilExit() { __check(true) }
    var isRunning: Bool {
        __check(false)
        return processIdentifier != 0 && __status == nil
    }
    var terminationStatus: Int32 {
        __check(false)
        guard let s = __status else { fatalError("the process is still running") }
        return s & 127 == 0 ? (s >> 8) & 255 : s & 127
    }
    var terminationReason: TerminationReason {
        guard let s = __status else { fatalError("the process is still running") }
        return s & 127 == 0 ? .exit : .uncaughtSignal
    }
    func terminate() {
        if isRunning {
            _ = __tsCKill(processIdentifier, 15)
        }
    }
    func interrupt() {
        if isRunning {
            _ = __tsCKill(processIdentifier, 2)
        }
    }
}

// Closes what a new process gets besides the three streams: a pipe whose
// other end it holds would never end.
func __tsCloseOthers() {
    for fd in 3..<256 {
        _ = __tsCClose(Int32(fd))
    }
}
