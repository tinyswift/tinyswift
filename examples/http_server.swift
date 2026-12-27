// swift-flags: -enable-experimental-feature Extern
// A tiny HTTP server on POSIX sockets, called directly from Swift.
//
//     tinyswift run examples/http_server.swift -- 8080 3
//
// serves three requests on port 8080 (then exits), answering each with a
// greeting and the request line it got.

@_extern(c) func socket(_ domain: Int32, _ type: Int32, _ proto: Int32) -> Int32
@_extern(c) func setsockopt(_ fd: Int32, _ level: Int32, _ name: Int32, _ value: UnsafePointer<Int32>, _ size: UInt32) -> Int32
@_extern(c) func bind(_ fd: Int32, _ addr: UnsafePointer<UInt8>, _ size: UInt32) -> Int32
@_extern(c) func listen(_ fd: Int32, _ backlog: Int32) -> Int32
@_extern(c) func accept(_ fd: Int32, _ addr: UnsafeMutableRawPointer?, _ size: UnsafeMutableRawPointer?) -> Int32
@_extern(c) func read(_ fd: Int32, _ buf: UnsafeMutablePointer<UInt8>, _ count: Int) -> Int
@_extern(c) func write(_ fd: Int32, _ buf: UnsafePointer<UInt8>, _ count: Int) -> Int
@_extern(c) func close(_ fd: Int32) -> Int32
@_extern(c) func signal(_ number: Int32, _ handler: Int) -> Int

let afInet: Int32 = 2
let sockStream: Int32 = 1

/// Linux's SOL_SOCKET and SO_REUSEADDR, or the BSD/macOS values.
func reuseAddress(_ fd: Int32) {
    let one = UnsafeMutablePointer<Int32>.allocate(capacity: 1)
    one.pointee = 1
    if setsockopt(fd, 1, 2, UnsafePointer(one), 4) != 0 {
        _ = setsockopt(fd, 0xffff, 4, UnsafePointer(one), 4)
    }
    one.deallocate()
}

/// Binds `fd` to `port` on every interface. `struct sockaddr_in` starts
/// with a 16-bit family on Linux, and with a length byte and a family byte
/// on BSD and macOS: try one layout, then the other.
func bindAny(_ fd: Int32, _ port: Int) -> Bool {
    let addr = UnsafeMutablePointer<UInt8>.allocate(capacity: 16)
    defer { addr.deallocate() }
    for layout in 0..<2 {
        for i in 0..<16 {
            addr[i] = 0
        }
        if layout == 0 {
            addr[0] = UInt8(afInet)
        } else {
            addr[0] = 16
            addr[1] = UInt8(afInet)
        }
        // The port, in network byte order.
        addr[2] = UInt8(port >> 8)
        addr[3] = UInt8(port & 0xff)
        if bind(fd, UnsafePointer(addr), 16) == 0 {
            return true
        }
    }
    return false
}

func send(_ fd: Int32, _ text: String) {
    let bytes = Array(text.utf8)
    let buf = UnsafeMutablePointer<UInt8>.allocate(capacity: bytes.count)
    for (i, b) in bytes.enumerated() {
        buf[i] = b
    }
    var sent = 0
    while sent < bytes.count {
        let n = write(fd, UnsafePointer(buf + sent), bytes.count - sent)
        if n <= 0 {
            break
        }
        sent += n
    }
    buf.deallocate()
}

/// The request's first line (`GET / HTTP/1.1`).
func requestLine(_ fd: Int32) -> String {
    let buf = UnsafeMutablePointer<UInt8>.allocate(capacity: 4096)
    defer { buf.deallocate() }
    let n = read(fd, buf, 4096)
    var line: [UInt8] = []
    var i = 0
    while i < n && buf[i] != 13 && buf[i] != 10 {
        line.append(buf[i])
        i += 1
    }
    return String(decoding: line, as: UTF8.self)
}

let args = CommandLine.arguments
let port = args.count > 1 ? Int(args[1]) ?? 8080 : 8080
let requests = args.count > 2 ? Int(args[2]) ?? 1 : 1

// SIG_IGN for SIGPIPE: writing to a client that hung up fails, instead of
// ending the program.
_ = signal(13, 1)
let server = socket(afInet, sockStream, 0)
reuseAddress(server)
if server < 0 || !bindAny(server, port) || listen(server, 16) != 0 {
    print("cannot listen on port \(port)")
} else {
    print("listening on port \(port)")
    var served = 0
    while served < requests {
        let client = accept(server, nil, nil)
        if client < 0 {
            continue
        }
        let line = requestLine(client)
        let body = "Hello from tinyswift! You asked for: \(line)\n"
        send(client, "HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\nContent-Length: \(body.utf8.count)\r\nConnection: close\r\n\r\n\(body)")
        _ = close(client)
        served += 1
    }
    _ = close(server)
    print("served \(served) requests")
}
