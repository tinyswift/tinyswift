// TCP sockets over the POSIX socket API (Linux and macOS).

@_extern(c, "socket") func c_socket(_ domain: Int32, _ type: Int32, _ proto: Int32) -> Int32
@_extern(c, "setsockopt") func c_setsockopt(_ fd: Int32, _ level: Int32, _ name: Int32, _ value: UnsafePointer<Int32>, _ size: UInt32) -> Int32
@_extern(c, "bind") func c_bind(_ fd: Int32, _ addr: UnsafePointer<UInt8>, _ size: UInt32) -> Int32
@_extern(c, "connect") func c_connect(_ fd: Int32, _ addr: UnsafePointer<UInt8>, _ size: UInt32) -> Int32
@_extern(c, "listen") func c_listen(_ fd: Int32, _ backlog: Int32) -> Int32
@_extern(c, "accept") func c_accept(_ fd: Int32, _ addr: UnsafeMutableRawPointer?, _ size: UnsafeMutableRawPointer?) -> Int32
@_extern(c, "read") func c_read(_ fd: Int32, _ buf: UnsafeMutablePointer<UInt8>, _ count: Int) -> Int
@_extern(c, "write") func c_write(_ fd: Int32, _ buf: UnsafePointer<UInt8>, _ count: Int) -> Int
@_extern(c, "close") func c_close(_ fd: Int32) -> Int32
// tinyswift's task runtime: waits until `fd` is ready (1: to read, 4: to
// write) while other tasks run.
@_extern(c) func ts_co_wait_fd(_ fd: Int, _ events: Int)
// Lets the other tasks run; 0 if there are none.
@_extern(c) func ts_co_yield() -> Int
@_extern(c, "getaddrinfo") func c_getaddrinfo(
    _ node: UnsafePointer<Int8>,
    _ service: UnsafeRawPointer?,
    _ hints: UnsafeRawPointer,
    _ res: UnsafeMutablePointer<Int>
) -> Int32
@_extern(c, "freeaddrinfo") func c_freeaddrinfo(_ ai: UnsafeMutableRawPointer)

/// An IPv4 address and port, as `struct sockaddr_in` bytes. Linux starts
/// it with a 16-bit family; BSD and macOS with a length and a family byte.
func socketAddress(_ ip: [UInt8], _ port: Int, bsd: Bool) -> UnsafeMutablePointer<UInt8> {
    let addr = UnsafeMutablePointer<UInt8>.allocate(capacity: 16)
    for i in 0..<16 {
        addr[i] = 0
    }
    if bsd {
        addr[0] = 16
        addr[1] = 2
    } else {
        addr[0] = 2
    }
    addr[2] = UInt8((port >> 8) & 0xff)
    addr[3] = UInt8(port & 0xff)
    for i in 0..<4 {
        addr[4 + i] = ip[i]
    }
    return addr
}

/// `"127.0.0.1"` as four bytes, or nil.
public func parseIPv4(_ text: String) -> [UInt8]? {
    let parts = text.split(separator: ".")
    if parts.count != 4 {
        return nil
    }
    var bytes: [UInt8] = []
    for p in parts {
        guard let n = Int(String(p)), n >= 0, n <= 255 else {
            return nil
        }
        bytes.append(UInt8(n))
    }
    return bytes
}

/// The IPv4 address of `host` (a name, or an address in dots), from the
/// system's resolver (`getaddrinfo`), or nil.
public func resolveIPv4(_ host: String) -> [UInt8]? {
    if let ip = parseIPv4(host) {
        return ip
    }
    let bytes = Array(host.utf8)
    let name = UnsafeMutablePointer<Int8>.allocate(capacity: bytes.count + 1)
    for (i, b) in bytes.enumerated() {
        name[i] = Int8(truncatingIfNeeded: b)
    }
    name[bytes.count] = 0
    // `struct addrinfo` hints: IPv4 (`ai_family` at 4), TCP (`ai_socktype` at 8).
    let hints = UnsafeMutablePointer<Int32>.allocate(capacity: 12)
    for i in 0..<12 {
        hints[i] = 0
    }
    hints[1] = 2
    hints[2] = 1
    let result = UnsafeMutablePointer<Int>.allocate(capacity: 1)
    result[0] = 0
    let status = c_getaddrinfo(UnsafePointer(name), nil, UnsafeRawPointer(hints), result)
    name.deallocate()
    hints.deallocate()
    let list = result[0]
    result.deallocate()
    guard status == 0, let info = UnsafeMutableRawPointer(bitPattern: list) else {
        return nil
    }
    // `ai_addr` is the pointer at offset 24 on Linux; BSD and macOS put
    // `ai_canonname` (null here) there and `ai_addr` at 32.
    let words = info.assumingMemoryBound(to: Int.self)
    let addr = words[3] != 0 ? words[3] : words[4]
    var ip: [UInt8]? = nil
    if let sockaddr = UnsafeRawPointer(bitPattern: addr) {
        let b = sockaddr.assumingMemoryBound(to: UInt8.self)
        ip = [b[4], b[5], b[6], b[7]]
    }
    c_freeaddrinfo(info)
    return ip
}

/// A connected TCP socket.
public final class TCPConnection {
    public let fd: Int32
    var buffer: [UInt8] = []
    var closed = false

    init(fd: Int32) {
        self.fd = fd
    }

    /// Connects to `host` (a name or an IPv4 address) on `port`.
    public static func connect(host: String, port: Int) -> TCPConnection? {
        guard let ip = resolveIPv4(host) else {
            return nil
        }
        for bsd in [false, true] {
            let fd = c_socket(2, 1, 0)
            if fd < 0 {
                return nil
            }
            let addr = socketAddress(ip, port, bsd: bsd)
            let ok = c_connect(fd, UnsafePointer(addr), 16) == 0
            addr.deallocate()
            if ok {
                return TCPConnection(fd: fd)
            }
            _ = c_close(fd)
        }
        return nil
    }

    /// Up to `max` bytes; empty at the end of the stream.
    public func read(max: Int = 4096) -> [UInt8] {
        if !buffer.isEmpty {
            let n = buffer.count < max ? buffer.count : max
            let out = Array(buffer[0..<n])
            buffer.removeFirst(n)
            return out
        }
        let buf = UnsafeMutablePointer<UInt8>.allocate(capacity: max)
        defer { buf.deallocate() }
        ts_co_wait_fd(Int(fd), 1)
        let n = c_read(fd, buf, max)
        var out: [UInt8] = []
        var i = 0
        while i < n {
            out.append(buf[i])
            i += 1
        }
        return out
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
            let more = read(max: 4096)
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
        if bytes.isEmpty {
            return true
        }
        let buf = UnsafeMutablePointer<UInt8>.allocate(capacity: bytes.count)
        defer { buf.deallocate() }
        for (i, b) in bytes.enumerated() {
            buf[i] = b
        }
        var sent = 0
        while sent < bytes.count {
            ts_co_wait_fd(Int(fd), 4)
            let n = c_write(fd, UnsafePointer(buf + sent), bytes.count - sent)
            if n <= 0 {
                return false
            }
            sent += n
        }
        return true
    }

    @discardableResult
    public func write(_ text: String) -> Bool {
        return write(bytes: Array(text.utf8))
    }

    public func close() {
        if !closed {
            closed = true
            _ = c_close(fd)
        }
    }
}

/// A listening TCP socket.
public final class TCPListener {
    public let fd: Int32
    public let port: Int

    init(fd: Int32, port: Int) {
        self.fd = fd
        self.port = port
    }

    /// Listens on `port` on every interface, or nil.
    public static func listen(port: Int, backlog: Int = 64) -> TCPListener? {
        let fd = c_socket(2, 1, 0)
        if fd < 0 {
            return nil
        }
        // SO_REUSEADDR: Linux's numbers, then BSD's.
        let one = UnsafeMutablePointer<Int32>.allocate(capacity: 1)
        one.pointee = 1
        if c_setsockopt(fd, 1, 2, UnsafePointer(one), 4) != 0 {
            _ = c_setsockopt(fd, 0xffff, 4, UnsafePointer(one), 4)
        }
        one.deallocate()
        for bsd in [false, true] {
            let addr = socketAddress([0, 0, 0, 0], port, bsd: bsd)
            let ok = c_bind(fd, UnsafePointer(addr), 16) == 0
            addr.deallocate()
            if ok {
                if c_listen(fd, Int32(backlog)) != 0 {
                    break
                }
                return TCPListener(fd: fd, port: port)
            }
        }
        _ = c_close(fd)
        return nil
    }

    /// The next connection, or nil if accepting failed. Other tasks run
    /// while it waits.
    public func accept() -> TCPConnection? {
        ts_co_wait_fd(Int(fd), 1)
        let c = c_accept(fd, nil, nil)
        return c < 0 ? nil : TCPConnection(fd: c)
    }

    public func close() {
        _ = c_close(fd)
    }
}
