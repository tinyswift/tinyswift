#if os(WASI)
// Sockets in WebAssembly components, over WASI 0.2 (`wasi:sockets`). Has
// the functions of POSIX.swift. Resources are `Int32` handles, and results
// that don't fit one Wasm value are stored where the last parameter points,
// laid out by the component model's canonical ABI.

@_extern(wasm, module: "wasi:sockets/instance-network@0.2.0", name: "instance-network")
func wasi_instance_network() -> Int32
@_extern(wasm, module: "wasi:sockets/tcp-create-socket@0.2.0", name: "create-tcp-socket")
func wasi_create_tcp_socket(_ family: Int32, _ result: UnsafeMutablePointer<UInt32>)

// An address is a case (0: IPv4, 1: IPv6) and eleven numbers. IPv4: the port
// and four bytes. IPv6: the port, the flow, eight groups and the scope.
@_extern(wasm, module: "wasi:sockets/tcp@0.2.0", name: "[method]tcp-socket.start-bind")
func wasi_start_bind(
    _ socket: Int32, _ network: Int32, _ kind: Int32, _ port: Int32, _ a: Int32, _ b: Int32, _ c: Int32, _ d: Int32,
    _ e: Int32, _ f: Int32, _ g: Int32, _ h: Int32, _ i: Int32, _ j: Int32, _ result: UnsafeMutablePointer<UInt32>
)
@_extern(wasm, module: "wasi:sockets/tcp@0.2.0", name: "[method]tcp-socket.start-connect")
func wasi_start_connect(
    _ socket: Int32, _ network: Int32, _ kind: Int32, _ port: Int32, _ a: Int32, _ b: Int32, _ c: Int32, _ d: Int32,
    _ e: Int32, _ f: Int32, _ g: Int32, _ h: Int32, _ i: Int32, _ j: Int32, _ result: UnsafeMutablePointer<UInt32>
)
@_extern(wasm, module: "wasi:sockets/tcp@0.2.0", name: "[method]tcp-socket.finish-bind")
func wasi_finish_bind(_ socket: Int32, _ result: UnsafeMutablePointer<UInt32>)
@_extern(wasm, module: "wasi:sockets/tcp@0.2.0", name: "[method]tcp-socket.finish-connect")
func wasi_finish_connect(_ socket: Int32, _ result: UnsafeMutablePointer<UInt32>)
@_extern(wasm, module: "wasi:sockets/tcp@0.2.0", name: "[method]tcp-socket.set-listen-backlog-size")
func wasi_set_backlog(_ socket: Int32, _ size: UInt64, _ result: UnsafeMutablePointer<UInt32>)
@_extern(wasm, module: "wasi:sockets/tcp@0.2.0", name: "[method]tcp-socket.start-listen")
func wasi_start_listen(_ socket: Int32, _ result: UnsafeMutablePointer<UInt32>)
@_extern(wasm, module: "wasi:sockets/tcp@0.2.0", name: "[method]tcp-socket.finish-listen")
func wasi_finish_listen(_ socket: Int32, _ result: UnsafeMutablePointer<UInt32>)
@_extern(wasm, module: "wasi:sockets/tcp@0.2.0", name: "[method]tcp-socket.accept")
func wasi_accept(_ socket: Int32, _ result: UnsafeMutablePointer<UInt32>)
@_extern(wasm, module: "wasi:sockets/tcp@0.2.0", name: "[method]tcp-socket.subscribe")
func wasi_subscribe_socket(_ socket: Int32) -> Int32
@_extern(wasm, module: "wasi:sockets/tcp@0.2.0", name: "[resource-drop]tcp-socket")
func wasi_drop_socket(_ socket: Int32)

@_extern(wasm, module: "wasi:sockets/ip-name-lookup@0.2.0", name: "resolve-addresses")
func wasi_resolve_addresses(
    _ network: Int32, _ name: UnsafePointer<UInt8>, _ count: Int32, _ result: UnsafeMutablePointer<UInt32>
)
@_extern(
    wasm, module: "wasi:sockets/ip-name-lookup@0.2.0", name: "[method]resolve-address-stream.resolve-next-address")
func wasi_next_address(_ stream: Int32, _ result: UnsafeMutablePointer<UInt32>)
@_extern(wasm, module: "wasi:sockets/ip-name-lookup@0.2.0", name: "[method]resolve-address-stream.subscribe")
func wasi_subscribe_addresses(_ stream: Int32) -> Int32
@_extern(wasm, module: "wasi:sockets/ip-name-lookup@0.2.0", name: "[resource-drop]resolve-address-stream")
func wasi_drop_addresses(_ stream: Int32)

@_extern(wasm, module: "wasi:io/streams@0.2.0", name: "[method]input-stream.read")
func wasi_read(_ stream: Int32, _ max: UInt64, _ result: UnsafeMutablePointer<UInt32>)
@_extern(wasm, module: "wasi:io/streams@0.2.0", name: "[method]input-stream.subscribe")
func wasi_subscribe_input(_ stream: Int32) -> Int32
@_extern(wasm, module: "wasi:io/streams@0.2.0", name: "[resource-drop]input-stream")
func wasi_drop_input(_ stream: Int32)
@_extern(wasm, module: "wasi:io/streams@0.2.0", name: "[method]output-stream.check-write")
func wasi_check_write(_ stream: Int32, _ result: UnsafeMutablePointer<UInt32>)
@_extern(wasm, module: "wasi:io/streams@0.2.0", name: "[method]output-stream.write")
func wasi_write(
    _ stream: Int32, _ bytes: UnsafePointer<UInt8>, _ count: Int32, _ result: UnsafeMutablePointer<UInt32>
)
@_extern(wasm, module: "wasi:io/streams@0.2.0", name: "[method]output-stream.flush")
func wasi_flush(_ stream: Int32, _ result: UnsafeMutablePointer<UInt32>)
@_extern(wasm, module: "wasi:io/streams@0.2.0", name: "[method]output-stream.subscribe")
func wasi_subscribe_output(_ stream: Int32) -> Int32
@_extern(wasm, module: "wasi:io/streams@0.2.0", name: "[resource-drop]output-stream")
func wasi_drop_output(_ stream: Int32)

@_extern(wasm, module: "wasi:io/poll@0.2.0", name: "[resource-drop]pollable")
func wasi_drop_pollable(_ pollable: Int32)

@_extern(wasm, module: "wasi:io/error@0.2.0", name: "[resource-drop]error")
func wasi_drop_error(_ error: Int32)

// tinyswift's task runtime: waits until a pollable is ready while other tasks
// run, and ends such a wait early.
@_extern(c) func ts_co_poll(_ pollable: Int) -> Int
@_extern(c) func ts_co_unpoll(_ pollable: Int)

/// What a connection or listener holds: the socket and, for a connection,
/// its two streams (0 is never a handle).
final class SocketHandle {
    let socket: Int32
    var input: Int32
    var output: Int32
    var closed = false
    /// The pollables that tasks wait for. They have to go before the socket.
    var waiting: [Int32] = []

    init(socket: Int32, input: Int32 = 0, output: Int32 = 0) {
        self.socket = socket
        self.input = input
        self.output = output
    }

    /// Waits for `pollable`, of this socket or its streams, and drops it;
    /// false if the socket was closed in the meantime.
    func wait(_ pollable: Int32) -> Bool {
        waiting.append(pollable)
        _ = ts_co_poll(Int(pollable))
        if closed {
            return false
        }
        if let i = waiting.firstIndex(of: pollable) {
            waiting.remove(at: i)
        }
        wasi_drop_pollable(pollable)
        return true
    }

    /// Closes the socket. Its streams go first.
    func close() {
        if closed {
            return
        }
        closed = true
        for pollable in waiting {
            ts_co_unpoll(Int(pollable))
            wasi_drop_pollable(pollable)
        }
        waiting = []
        if input != 0 {
            wasi_drop_input(input)
            wasi_drop_output(output)
        }
        wasi_drop_socket(socket)
    }
}

/// The network the host gives the program, for all its sockets.
let wasiNetwork: Int32 = wasi_instance_network()

/// The `error-code` for an operation that has not finished yet.
let wasiWouldBlock: UInt32 = 8

/// Memory for the result of a WASI call.
final class WASIResult {
    let words = UnsafeMutablePointer<UInt32>.allocate(capacity: 6)

    /// The byte at `offset`.
    func byte(_ offset: Int) -> UInt8 {
        return UInt8((words[offset / 4] >> UInt32(8 * (offset % 4))) & 0xff)
    }

    /// Whether the result is `ok` rather than an error.
    var isOK: Bool {
        return byte(0) == 0
    }

    func handle(_ word: Int) -> Int32 {
        return Int32(truncatingIfNeeded: words[word])
    }

    deinit {
        words.deallocate()
    }
}

/// Calls `finish` until the operation it finishes is done, waiting for
/// `c` in between; false if it failed. `error` is where in the result the
/// error code is.
func finishes(_ c: SocketHandle, _ result: WASIResult, error: Int, _ finish: (UnsafeMutablePointer<UInt32>) -> Void) -> Bool {
    while !c.closed {
        finish(result.words)
        if result.isOK {
            return true
        }
        if UInt32(result.byte(error)) != wasiWouldBlock {
            return false
        }
        _ = c.wait(wasi_subscribe_socket(c.socket))
    }
    return false
}

/// `ip` and `port` as the numbers `start-bind` and `start-connect` take.
func socketAddress(_ ip: [UInt8], _ port: Int) -> [Int32] {
    var a: [Int32] = [ip.count == 16 ? 1 : 0, Int32(port)]
    if ip.count == 16 {
        a.append(0)
        for i in 0..<8 {
            a.append(Int32(ip[2 * i]) << 8 | Int32(ip[2 * i + 1]))
        }
    } else {
        for b in ip {
            a.append(Int32(b))
        }
    }
    while a.count < 12 {
        a.append(0)
    }
    return a
}

/// A new socket of `ip`'s family, or nil.
func makeSocket(ipv6: Bool) -> Int32? {
    let result = WASIResult()
    wasi_create_tcp_socket(ipv6 ? 1 : 0, result.words)
    return result.isOK ? result.handle(1) : nil
}

/// Whether this system can make IPv6 sockets at all.
public func hasIPv6() -> Bool {
    guard let socket = makeSocket(ipv6: true) else {
        return false
    }
    wasi_drop_socket(socket)
    return true
}

/// The first address of `host` from the host's resolver for `family` (2:
/// IPv4, 0: any).
func lookUp(_ host: String, family: Int32) -> [UInt8]? {
    let bytes = Array(host.utf8)
    let name = UnsafeMutablePointer<UInt8>.allocate(capacity: bytes.count)
    for (i, b) in bytes.enumerated() {
        name[i] = b
    }
    let result = WASIResult()
    wasi_resolve_addresses(wasiNetwork, UnsafePointer(name), Int32(bytes.count), result.words)
    name.deallocate()
    if !result.isOK {
        return nil
    }
    let stream = result.handle(1)
    defer { wasi_drop_addresses(stream) }
    while true {
        // result<option<ip-address>, error-code>: whether it failed at 0; the
        // error, or whether there is an address, at 2; its case at 4 and its
        // bytes, or 16-bit groups, from 6.
        wasi_next_address(stream, result.words)
        if !result.isOK {
            if UInt32(result.byte(2)) != wasiWouldBlock {
                return nil
            }
            let pollable = wasi_subscribe_addresses(stream)
            _ = ts_co_poll(Int(pollable))
            wasi_drop_pollable(pollable)
            continue
        }
        if result.byte(2) == 0 {
            return nil
        }
        var ip: [UInt8] = []
        if result.byte(4) == 0 {
            for i in 0..<4 {
                ip.append(result.byte(6 + i))
            }
            return ip
        }
        if family == 2 {
            continue
        }
        for i in 0..<8 {
            ip.append(result.byte(7 + 2 * i))
            ip.append(result.byte(6 + 2 * i))
        }
        return ip
    }
}

/// A connection to `ip` at `port`, or nil.
func openConnection(_ ip: [UInt8], _ port: Int) -> SocketHandle? {
    guard port >= 0, port <= 65535, let socket = makeSocket(ipv6: ip.count == 16) else {
        return nil
    }
    let c = SocketHandle(socket: socket)
    let a = socketAddress(ip, port)
    let result = WASIResult()
    wasi_start_connect(
        socket, wasiNetwork, a[0], a[1], a[2], a[3], a[4], a[5], a[6], a[7], a[8], a[9], a[10], a[11], result.words)
    if result.isOK && finishes(c, result, error: 4, { wasi_finish_connect(socket, $0) }) {
        c.input = result.handle(1)
        c.output = result.handle(2)
        return c
    }
    c.close()
    return nil
}

/// A socket listening on `ip` at `port`, or nil.
func openListener(_ ip: [UInt8], _ port: Int, _ backlog: Int) -> SocketHandle? {
    guard port >= 0, port <= 65535, let socket = makeSocket(ipv6: ip.count == 16) else {
        return nil
    }
    let c = SocketHandle(socket: socket)
    let a = socketAddress(ip, port)
    let result = WASIResult()
    // Only a hint, like the backlog of POSIX.
    wasi_set_backlog(socket, UInt64(max(backlog, 1)), result.words)
    wasi_start_bind(
        socket, wasiNetwork, a[0], a[1], a[2], a[3], a[4], a[5], a[6], a[7], a[8], a[9], a[10], a[11], result.words)
    if result.isOK && finishes(c, result, error: 1, { wasi_finish_bind(socket, $0) }) {
        wasi_start_listen(socket, result.words)
        if result.isOK && finishes(c, result, error: 1, { wasi_finish_listen(socket, $0) }) {
            return c
        }
    }
    c.close()
    return nil
}

/// The next connection to `listener`, or nil if accepting failed.
func acceptConnection(_ listener: SocketHandle) -> SocketHandle? {
    let result = WASIResult()
    if !finishes(listener, result, error: 4, { wasi_accept(listener.socket, $0) }) {
        return nil
    }
    return SocketHandle(socket: result.handle(1), input: result.handle(2), output: result.handle(3))
}

/// Up to `max` bytes; empty at the end of the stream.
func receiveBytes(_ c: SocketHandle, max: Int) -> [UInt8] {
    let result = WASIResult()
    var out: [UInt8] = []
    while !c.closed {
        wasi_read(c.input, UInt64(max), result.words)
        if !result.isOK {
            _ = dropStreamError(result, 1)
            break
        }
        let count = Int(result.words[2])
        if count > 0, let list = UnsafeMutableRawPointer(bitPattern: Int(result.words[1])) {
            let bytes = list.assumingMemoryBound(to: UInt8.self)
            for i in 0..<count {
                out.append(bytes[i])
            }
            bytes.deallocate()
            break
        }
        // Nothing has arrived yet.
        _ = c.wait(wasi_subscribe_input(c.input))
    }
    return out
}

/// How many bytes the output of `c` takes, once it takes any; nil if the
/// connection failed.
func roomToSend(_ c: SocketHandle, _ result: WASIResult) -> Int? {
    while !c.closed {
        // The result is a `u64`, after 8 bytes.
        wasi_check_write(c.output, result.words)
        if !result.isOK {
            // The error is where the `u64` would be.
            _ = dropStreamError(result, 2)
            return nil
        }
        let room = Int(result.words[2]) | Int(result.words[3]) << 32
        if room > 0 {
            return room
        }
        _ = c.wait(wasi_subscribe_output(c.output))
    }
    return nil
}

/// Sends the `count` bytes at `bytes`; false if the connection failed.
func sendBytes(_ c: SocketHandle, _ bytes: UnsafeMutablePointer<UInt8>, count: Int) -> Bool {
    let result = WASIResult()
    var sent = 0
    while sent < count {
        guard let room = roomToSend(c, result) else {
            return false
        }
        let n = min(room, count - sent)
        wasi_write(c.output, UnsafePointer(bytes + sent), Int32(n), result.words)
        if !result.isOK {
            return dropStreamError(result, 1)
        }
        sent += n
    }
    if c.closed {
        return false
    }
    wasi_flush(c.output, result.words)
    if !result.isOK {
        return dropStreamError(result, 1)
    }
    // The stream takes more once all of that is on its way.
    return roomToSend(c, result) != nil
}

/// Drops the error in the `stream-error` at `word`, if it has one (rather
/// than being `closed`), and returns false.
func dropStreamError(_ result: WASIResult, _ word: Int) -> Bool {
    if result.byte(4 * word) == 0 {
        wasi_drop_error(result.handle(word + 1))
    }
    return false
}

/// Closes a connection or a listener. Tasks that wait for it go on, as if
/// it had failed.
func closeSocket(_ c: SocketHandle) {
    c.close()
}
#endif
