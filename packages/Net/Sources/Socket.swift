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
// Runs another task, waiting for one to be ready; 0 if there are none.
@_extern(c) func ts_co_run() -> Int
@_extern(c, "getaddrinfo") func c_getaddrinfo(
    _ node: UnsafePointer<Int8>,
    _ service: UnsafeRawPointer?,
    _ hints: UnsafeRawPointer,
    _ res: UnsafeMutablePointer<Int>
) -> Int32
@_extern(c, "freeaddrinfo") func c_freeaddrinfo(_ ai: UnsafeMutableRawPointer)

/// Waits until `fd` is readable (or else writable); other tasks run in
/// the meantime. For libraries that drive a socket themselves, like TLS.
public func waitForIO(_ fd: Int32, readable: Bool) {
    ts_co_wait_fd(Int(fd), readable ? 1 : 4)
}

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

/// The ways to make an IPv6 socket: `AF_INET6` is 10 on Linux, 30 on
/// macOS and 28 on FreeBSD (whose addresses start with a length byte).
let ipv6Families: [(Int32, Bool)] = [(10, false), (30, true), (28, true)]

/// An IPv6 address and port, as `struct sockaddr_in6` bytes (28).
func socketAddress6(_ ip: [UInt8], _ port: Int, family: Int32, bsd: Bool) -> UnsafeMutablePointer<UInt8> {
    let addr = UnsafeMutablePointer<UInt8>.allocate(capacity: 28)
    for i in 0..<28 {
        addr[i] = 0
    }
    if bsd {
        addr[0] = 28
        addr[1] = UInt8(family)
    } else {
        addr[0] = UInt8(family)
    }
    addr[2] = UInt8((port >> 8) & 0xff)
    addr[3] = UInt8(port & 0xff)
    for i in 0..<16 {
        addr[8 + i] = ip[i]
    }
    return addr
}

/// A socket of `ip`'s family (4 bytes: IPv4, 16: IPv6) at `port`, set up
/// by `attach` (`bind` or `connect`), or -1. Tries each system's layout.
func openSocket(_ ip: [UInt8], _ port: Int, _ attach: (Int32, UnsafePointer<UInt8>, UInt32) -> Bool) -> Int32 {
    var ways: [(Int32, Bool)] = [(2, false), (2, true)]
    if ip.count == 16 {
        ways = ipv6Families
    }
    for (family, bsd) in ways {
        let fd = c_socket(family, 1, 0)
        if fd < 0 {
            continue
        }
        let addr = ip.count == 16 ? socketAddress6(ip, port, family: family, bsd: bsd) : socketAddress(ip, port, bsd: bsd)
        let ok = attach(fd, UnsafePointer(addr), ip.count == 16 ? 28 : 16)
        addr.deallocate()
        if ok {
            return fd
        }
        _ = c_close(fd)
    }
    return -1
}

/// Whether this system can make IPv6 sockets at all.
public func hasIPv6() -> Bool {
    for (family, _) in ipv6Families {
        let fd = c_socket(family, 1, 0)
        if fd >= 0 {
            _ = c_close(fd)
            return true
        }
    }
    return false
}

/// `"::1"`, `"fe80::1:2"` or `"2001:db8:0:0:0:0:0:1"` as sixteen bytes
/// (`::` stands for a run of zero groups; a last part may be an IPv4
/// address, as in `"::ffff:10.0.0.1"`), or nil.
public func parseIPv6(_ text: String) -> [UInt8]? {
    // Split at `::`.
    var halves: [String] = [""]
    var previous: Character = " "
    for c in text {
        if c == ":" && previous == ":" {
            halves[halves.count - 1] = String(halves[halves.count - 1].dropLast())
            halves.append("")
            previous = " "
            continue
        }
        halves[halves.count - 1].append(c)
        previous = c
    }
    if halves.count > 2 {
        return nil
    }
    // The 16-bit groups before and after `::`.
    var sides: [[Int]] = []
    for (h, half) in halves.enumerated() {
        var groups: [Int] = []
        if half.isEmpty {
            sides.append(groups)
            continue
        }
        let parts = half.split(separator: ":", omittingEmptySubsequences: false)
        for (i, p) in parts.enumerated() {
            let part = String(p)
            if h == halves.count - 1 && i == parts.count - 1 && part.contains(".") {
                guard let v4 = parseIPv4(part) else {
                    return nil
                }
                groups.append(Int(v4[0]) << 8 | Int(v4[1]))
                groups.append(Int(v4[2]) << 8 | Int(v4[3]))
                continue
            }
            guard part.count >= 1, part.count <= 4, let g = Int(part, radix: 16) else {
                return nil
            }
            groups.append(g)
        }
        sides.append(groups)
    }
    var groups = sides[0]
    if sides.count == 2 {
        let zeros = 8 - sides[0].count - sides[1].count
        if zeros < 1 {
            return nil
        }
        for _ in 0..<zeros {
            groups.append(0)
        }
        groups += sides[1]
    }
    if groups.count != 8 {
        return nil
    }
    var bytes: [UInt8] = []
    for g in groups {
        bytes.append(UInt8(g >> 8))
        bytes.append(UInt8(g & 0xff))
    }
    return bytes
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
    return resolve(host, family: 2)
}

/// An address of `host`: an IPv4 address (4 bytes) or an IPv6 one (16),
/// written out or from the system's resolver (which is asked for IPv4
/// first, so `localhost` is 127.0.0.1), or nil.
public func resolveAddress(_ host: String) -> [UInt8]? {
    if let ip = parseIPv6(host) {
        return ip
    }
    return resolve(host, family: 2) ?? resolve(host, family: 0)
}

/// The first address of `host` from `getaddrinfo` for `family` (2: IPv4,
/// 0: any).
func resolve(_ host: String, family: Int32) -> [UInt8]? {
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
    hints[1] = family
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
    // `ai_family` is the int at offset 4.
    let found = info.assumingMemoryBound(to: Int32.self)[1]
    var ip: [UInt8]? = nil
    if let sockaddr = UnsafeRawPointer(bitPattern: addr) {
        let b = sockaddr.assumingMemoryBound(to: UInt8.self)
        if found == 2 {
            ip = [b[4], b[5], b[6], b[7]]
        } else {
            var v6: [UInt8] = []
            for i in 8..<24 {
                v6.append(b[i])
            }
            ip = v6
        }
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

    /// Connects to `host` (a name, or an IPv4 or IPv6 address) on `port`.
    public static func connect(host: String, port: Int) -> TCPConnection? {
        guard let ip = resolveAddress(host) else {
            return nil
        }
        let fd = openSocket(ip, port) { fd, addr, size in c_connect(fd, addr, size) == 0 }
        return fd < 0 ? nil : TCPConnection(fd: fd)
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

    /// Listens on `port` at `address` (by default every IPv4 interface;
    /// `"::"` is every IPv6 one, `"::1"` IPv6 loopback), or nil.
    public static func listen(port: Int, address: String = "0.0.0.0", backlog: Int = 64) -> TCPListener? {
        guard let ip = parseIPv4(address) ?? parseIPv6(address) else {
            return nil
        }
        let fd = openSocket(ip, port) { fd, addr, size in
            // SO_REUSEADDR: Linux's numbers, then BSD's.
            let one = UnsafeMutablePointer<Int32>.allocate(capacity: 1)
            one.pointee = 1
            if c_setsockopt(fd, 1, 2, UnsafePointer(one), 4) != 0 {
                _ = c_setsockopt(fd, 0xffff, 4, UnsafePointer(one), 4)
            }
            one.deallocate()
            return c_bind(fd, addr, size) == 0 && c_listen(fd, Int32(backlog)) == 0
        }
        return fd < 0 ? nil : TCPListener(fd: fd, port: port)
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
