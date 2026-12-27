#if !os(WASI)
// Sockets over the POSIX socket API (Linux, macOS and FreeBSD). WASI.swift
// has the same functions for WebAssembly.

@_extern(c, "socket") func c_socket(_ domain: Int32, _ type: Int32, _ proto: Int32) -> Int32
@_extern(c, "setsockopt") func c_setsockopt(_ fd: Int32, _ level: Int32, _ name: Int32, _ value: UnsafePointer<Int32>, _ size: UInt32) -> Int32
@_extern(c, "bind") func c_bind(_ fd: Int32, _ addr: UnsafePointer<UInt8>, _ size: UInt32) -> Int32
@_extern(c, "connect") func c_connect(_ fd: Int32, _ addr: UnsafePointer<UInt8>, _ size: UInt32) -> Int32
@_extern(c, "listen") func c_listen(_ fd: Int32, _ backlog: Int32) -> Int32
@_extern(c, "accept") func c_accept(_ fd: Int32, _ addr: UnsafeMutableRawPointer?, _ size: UnsafeMutableRawPointer?) -> Int32
@_extern(c, "read") func c_read(_ fd: Int32, _ buf: UnsafeMutablePointer<UInt8>, _ count: Int) -> Int
@_extern(c, "send") func c_send(_ fd: Int32, _ buf: UnsafePointer<UInt8>, _ count: Int, _ flags: Int32) -> Int
@_extern(c, "close") func c_close(_ fd: Int32) -> Int32
// tinyswift's task runtime: waits until `fd` is ready (1: to read, 4: to
// write) while other tasks run; 0 if it was closed in the meantime.
@_extern(c) func ts_co_wait_fd(_ fd: Int, _ events: Int) -> Int
// Ends every task's wait for `fd`.
@_extern(c) func ts_co_unwait_fd(_ fd: Int)
@_extern(c, "getaddrinfo") func c_getaddrinfo(
    _ node: UnsafePointer<Int8>,
    _ service: UnsafeRawPointer?,
    _ hints: UnsafeRawPointer,
    _ res: UnsafeMutablePointer<Int>
) -> Int32
@_extern(c, "freeaddrinfo") func c_freeaddrinfo(_ ai: UnsafeMutableRawPointer)

/// What a connection or listener holds: a file descriptor.
typealias SocketHandle = Int32

/// Waits until `fd` is readable (or else writable); other tasks run in
/// the meantime. False if the connection was closed while it waited: `fd`
/// may be another file by then. For libraries that drive a socket
/// themselves, like TLS.
@discardableResult
public func waitForIO(_ fd: Int32, readable: Bool) -> Bool {
    return ts_co_wait_fd(Int(fd), readable ? 1 : 4) != 0
}

/// Makes sending on `fd` after the other end hung up an error, instead of
/// the signal (SIGPIPE) that ends the program. Linux has no such setting:
/// there `send` takes a flag for it (`sendFlags`).
func disableSignals(_ fd: Int32) {
    #if !os(Linux)
    let one = UnsafeMutablePointer<Int32>.allocate(capacity: 1)
    one.pointee = 1
    // SO_NOSIGPIPE.
    #if os(FreeBSD)
    _ = c_setsockopt(fd, 0xffff, 0x800, UnsafePointer(one), 4)
    #else
    _ = c_setsockopt(fd, 0xffff, 0x1022, UnsafePointer(one), 4)
    #endif
    one.deallocate()
    #endif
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
        disableSignals(fd)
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

/// The first address of `host` from `getaddrinfo` for `family` (2: IPv4,
/// 0: any).
func lookUp(_ host: String, family: Int32) -> [UInt8]? {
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

/// A connection to `ip` at `port`, or nil.
func openConnection(_ ip: [UInt8], _ port: Int) -> SocketHandle? {
    let fd = openSocket(ip, port) { fd, addr, size in c_connect(fd, addr, size) == 0 }
    return fd < 0 ? nil : fd
}

/// A socket listening on `ip` at `port`, or nil.
func openListener(_ ip: [UInt8], _ port: Int, _ backlog: Int) -> SocketHandle? {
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
    return fd < 0 ? nil : fd
}

/// The next connection to the listener `fd`, or nil if accepting failed.
func acceptConnection(_ fd: SocketHandle) -> SocketHandle? {
    if !waitForIO(fd, readable: true) {
        return nil
    }
    let c = c_accept(fd, nil, nil)
    if c < 0 {
        return nil
    }
    disableSignals(c)
    return c
}

/// Up to `max` bytes; empty at the end of the stream.
func receiveBytes(_ fd: SocketHandle, max: Int) -> [UInt8] {
    if !waitForIO(fd, readable: true) {
        return []
    }
    let buf = UnsafeMutablePointer<UInt8>.allocate(capacity: max)
    defer { buf.deallocate() }
    let n = c_read(fd, buf, max)
    var out: [UInt8] = []
    var i = 0
    while i < n {
        out.append(buf[i])
        i += 1
    }
    return out
}

// The flags for `send` to take what fits and return (`MSG_DONTWAIT`), and
// on Linux not to signal a closed connection (`MSG_NOSIGNAL`, 0x4000). On
// macOS that flag doesn't stop a stream socket from waiting for room, but
// the kernel's `MSG_NBIO` does, whose bit is `MSG_NOSIGNAL` on FreeBSD.
#if os(Linux)
let sendFlags: Int32 = 0x40 | 0x4000
#else
let sendFlags: Int32 = 0x80 | 0x20000
#endif

/// Sends the `count` bytes at `bytes`; false if the connection failed.
func sendBytes(_ fd: SocketHandle, _ bytes: UnsafeMutablePointer<UInt8>, count: Int) -> Bool {
    var sent = 0
    while sent < count {
        if !waitForIO(fd, readable: false) {
            return false
        }
        // As much as fits: waiting for the rest in here
        // would hold up the other tasks, and one of them may be the reader.
        let n = c_send(fd, UnsafePointer(bytes + sent), count - sent, sendFlags)
        if n <= 0 {
            return false
        }
        sent += n
    }
    return true
}

/// Closes a connection or a listener. Tasks that wait for it go on, as if
/// it had failed.
func closeSocket(_ fd: SocketHandle) {
    ts_co_unwait_fd(Int(fd))
    _ = c_close(fd)
}
#endif
