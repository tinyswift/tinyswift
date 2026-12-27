// TCP connections and listeners, on the sockets of the platform: POSIX.swift
// or, in WebAssembly, WASI.swift.

// tinyswift's task runtime: runs another task, waiting for one to be ready;
// 0 if there are none.
@_extern(c) func ts_co_run() -> Int

/// A connected TCP socket.
public final class TCPConnection {
    let handle: SocketHandle
    var buffer: [UInt8] = []
    var closed = false

    init(handle: SocketHandle) {
        self.handle = handle
    }

    #if !os(WASI)
    /// The socket's file descriptor.
    public var fd: Int32 {
        return handle
    }
    #endif

    /// Connects to `host` (a name, or an IPv4 or IPv6 address) on `port`.
    public static func connect(host: String, port: Int) -> TCPConnection? {
        guard let ip = resolveAddress(host), let handle = openConnection(ip, port) else {
            return nil
        }
        return TCPConnection(handle: handle)
    }

    /// What arrives, past `buffer`; nothing once closed, when the handle
    /// may be another connection's.
    func receive(max: Int) -> [UInt8] {
        return closed ? [] : receiveBytes(handle, max: max)
    }

    /// Up to `max` bytes; empty at the end of the stream.
    public func read(max: Int = 4096) -> [UInt8] {
        if !buffer.isEmpty {
            let n = buffer.count < max ? buffer.count : max
            let out = Array(buffer[0..<n])
            buffer.removeFirst(n)
            return out
        }
        return receive(max: max)
    }

    /// The next line without its `\r\n` (or `\n`), or nil at the end of
    /// the stream.
    public func readLine() -> String? {
        while true {
            if let end = buffer.firstIndex(of: 10) {
                var line = Array(buffer[0..<end])
                buffer.removeFirst(end + 1)
                if line.last == 13 {
                    line.removeLast()
                }
                return String(decoding: line, as: UTF8.self)
            }
            // Not `read`, which would return the part of a line in `buffer`.
            let more = receive(max: 4096)
            if more.isEmpty {
                if buffer.isEmpty {
                    return nil
                }
                let rest = buffer
                buffer = []
                return String(decoding: rest, as: UTF8.self)
            }
            buffer.append(contentsOf: more)
        }
    }

    /// Exactly `count` bytes, or fewer at the end of the stream.
    public func read(exactly count: Int) -> [UInt8] {
        var out: [UInt8] = []
        while out.count < count {
            let chunk = read(max: count - out.count)
            if chunk.isEmpty {
                break
            }
            out.append(contentsOf: chunk)
        }
        return out
    }

    /// Everything up to the end of the stream.
    public func readAll() -> [UInt8] {
        var out: [UInt8] = []
        while true {
            let chunk = read(max: 4096)
            if chunk.isEmpty {
                return out
            }
            out.append(contentsOf: chunk)
        }
    }

    /// Writes all of `bytes`; false if the connection failed.
    @discardableResult
    public func write(bytes: [UInt8]) -> Bool {
        if closed {
            return false
        }
        if bytes.isEmpty {
            return true
        }
        let buf = UnsafeMutablePointer<UInt8>.allocate(capacity: bytes.count)
        defer { buf.deallocate() }
        for (i, b) in bytes.enumerated() {
            buf[i] = b
        }
        return sendBytes(handle, buf, count: bytes.count)
    }

    @discardableResult
    public func write(_ text: String) -> Bool {
        return write(bytes: Array(text.utf8))
    }

    /// Closes the connection. Other tasks' reads and writes that wait for
    /// it end, as if it had failed.
    public func close() {
        if !closed {
            closed = true
            closeSocket(handle)
        }
    }
}

/// A listening TCP socket.
public final class TCPListener {
    let handle: SocketHandle
    public let port: Int
    var closed = false

    init(handle: SocketHandle, port: Int) {
        self.handle = handle
        self.port = port
    }

    /// Listens on `port` at `address` (by default every IPv4 interface;
    /// `"::"` is every IPv6 one, `"::1"` IPv6 loopback), or nil.
    public static func listen(port: Int, address: String = "0.0.0.0", backlog: Int = 64) -> TCPListener? {
        guard let ip = parseIPv4(address) ?? parseIPv6(address), let handle = openListener(ip, port, backlog) else {
            return nil
        }
        return TCPListener(handle: handle, port: port)
    }

    /// The next connection, or nil if accepting failed or the listener was
    /// closed. Other tasks run while it waits.
    public func accept() -> TCPConnection? {
        guard !closed, let c = acceptConnection(handle) else {
            return nil
        }
        return TCPConnection(handle: c)
    }

    /// Closes the listener. Other tasks' `accept` returns nil.
    public func close() {
        if !closed {
            closed = true
            closeSocket(handle)
        }
    }
}
