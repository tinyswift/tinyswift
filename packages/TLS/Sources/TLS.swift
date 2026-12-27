import Net

// TLS over OpenSSL (libssl 1.1 or 3): clients and servers on the Net
// package's TCP connections. Handshakes, reads and writes wait for the
// socket like the rest of Net, so other tasks run in the meantime.

@_extern(c, "OPENSSL_init_ssl") func c_OPENSSL_init_ssl(_ opts: UInt64, _ settings: UnsafeRawPointer?) -> Int32
@_extern(c, "TLS_client_method") func c_TLS_client_method() -> UnsafeRawPointer
@_extern(c, "TLS_server_method") func c_TLS_server_method() -> UnsafeRawPointer
@_extern(c, "SSL_CTX_new") func c_SSL_CTX_new(_ method: UnsafeRawPointer) -> UnsafeMutableRawPointer?
@_extern(c, "SSL_CTX_free") func c_SSL_CTX_free(_ ctx: UnsafeMutableRawPointer)
@_extern(c, "SSL_CTX_set_default_verify_paths") func c_SSL_CTX_set_default_verify_paths(_ ctx: UnsafeMutableRawPointer) -> Int32
@_extern(c, "SSL_CTX_load_verify_locations") func c_SSL_CTX_load_verify_locations(
    _ ctx: UnsafeMutableRawPointer, _ file: UnsafePointer<Int8>, _ dir: UnsafePointer<Int8>?
) -> Int32
@_extern(c, "SSL_CTX_set_verify") func c_SSL_CTX_set_verify(_ ctx: UnsafeMutableRawPointer, _ mode: Int32, _ callback: UnsafeRawPointer?)
@_extern(c, "SSL_CTX_use_certificate_chain_file") func c_SSL_CTX_use_certificate_chain_file(
    _ ctx: UnsafeMutableRawPointer, _ file: UnsafePointer<Int8>
) -> Int32
@_extern(c, "SSL_CTX_use_PrivateKey_file") func c_SSL_CTX_use_PrivateKey_file(
    _ ctx: UnsafeMutableRawPointer, _ file: UnsafePointer<Int8>, _ type: Int32
) -> Int32
@_extern(c, "SSL_new") func c_SSL_new(_ ctx: UnsafeMutableRawPointer) -> UnsafeMutableRawPointer?
@_extern(c, "SSL_free") func c_SSL_free(_ ssl: UnsafeMutableRawPointer)
@_extern(c, "SSL_set_fd") func c_SSL_set_fd(_ ssl: UnsafeMutableRawPointer, _ fd: Int32) -> Int32
@_extern(c, "SSL_ctrl") func c_SSL_ctrl(_ ssl: UnsafeMutableRawPointer, _ cmd: Int32, _ larg: Int, _ parg: UnsafeMutableRawPointer?) -> Int
@_extern(c, "SSL_set1_host") func c_SSL_set1_host(_ ssl: UnsafeMutableRawPointer, _ host: UnsafePointer<Int8>) -> Int32
@_extern(c, "SSL_connect") func c_SSL_connect(_ ssl: UnsafeMutableRawPointer) -> Int32
@_extern(c, "SSL_accept") func c_SSL_accept(_ ssl: UnsafeMutableRawPointer) -> Int32
@_extern(c, "SSL_read") func c_SSL_read(_ ssl: UnsafeMutableRawPointer, _ buf: UnsafeMutablePointer<UInt8>, _ count: Int32) -> Int32
@_extern(c, "SSL_write") func c_SSL_write(_ ssl: UnsafeMutableRawPointer, _ buf: UnsafePointer<UInt8>, _ count: Int32) -> Int32
@_extern(c, "SSL_get_error") func c_SSL_get_error(_ ssl: UnsafeMutableRawPointer, _ ret: Int32) -> Int32
@_extern(c, "SSL_shutdown") func c_SSL_shutdown(_ ssl: UnsafeMutableRawPointer) -> Int32
@_extern(c, "ERR_clear_error") func c_ERR_clear_error()
@_extern(c, "BIO_socket_nbio") func c_BIO_socket_nbio(_ fd: Int32, _ on: Int32) -> Int32

#if os(Linux)
@_extern(c, "pthread_sigmask") func c_pthread_sigmask(_ how: Int32, _ set: UnsafePointer<Int>, _ old: UnsafeMutablePointer<Int>?) -> Int32
@_extern(c, "sigtimedwait") func c_sigtimedwait(_ set: UnsafePointer<Int>, _ info: UnsafeMutableRawPointer?, _ timeout: UnsafePointer<Int>) -> Int32

/// SIGPIPE (13) in the first word of a `sigset_t`.
let sigpipe = 1 << 12

/// Runs `call`, an OpenSSL call that may write to a socket. OpenSSL writes
/// with `write`, which on a connection the other end closed raises SIGPIPE
/// and ends the program; here it is an error like any other. (Elsewhere
/// Net turns the signal off for the socket.) Only this thread's signal is
/// held back and only for the call, so the rest of the program keeps
/// whatever it does about SIGPIPE.
func withoutSignals(_ call: () -> Int32) -> Int32 {
    // Three `sigset_t`s of 128 bytes; `none` doubles as a zero `timespec`.
    let sets = UnsafeMutablePointer<Int>.allocate(capacity: 48)
    defer { sets.deallocate() }
    for i in 0..<48 {
        sets[i] = 0
    }
    let pipe = sets
    let old = sets + 16
    let none = sets + 32
    pipe[0] = sigpipe
    _ = c_pthread_sigmask(0, UnsafePointer(pipe), old) // SIG_BLOCK
    let r = call()
    if old[0] & sigpipe == 0 {
        // Take the signal, if there is one, before letting it through. The
        // call may have succeeded all the same: a server's handshake does
        // when the client leaves just before the end.
        while c_sigtimedwait(UnsafePointer(pipe), nil, UnsafePointer(none)) == 13 {}
        _ = c_pthread_sigmask(2, UnsafePointer(old), nil) // SIG_SETMASK
    }
    return r
}
#else
func withoutSignals(_ call: () -> Int32) -> Int32 {
    return call()
}
#endif

/// Runs `call`, which may use a connection's socket. OpenSSL keeps a list
/// of errors for each thread, not each connection, and `SSL_get_error`
/// blames whatever is in it: what another connection left there goes first.
func openSSL(_ call: () -> Int32) -> Int32 {
    c_ERR_clear_error()
    return withoutSignals(call)
}

/// `text` as a NUL-terminated C string; the caller deallocates it.
func cString(_ text: String) -> UnsafeMutablePointer<Int8> {
    let bytes = Array(text.utf8)
    let s = UnsafeMutablePointer<Int8>.allocate(capacity: bytes.count + 1)
    for (i, b) in bytes.enumerated() {
        s[i] = Int8(truncatingIfNeeded: b)
    }
    s[bytes.count] = 0
    return s
}

/// Settings shared by connections: the protocol side, the certificates
/// trusted (clients) or presented (servers).
public final class TLSContext {
    let ctx: UnsafeMutableRawPointer

    init(ctx: UnsafeMutableRawPointer) {
        self.ctx = ctx
    }

    deinit {
        c_SSL_CTX_free(ctx)
    }

    /// For clients. Servers' certificates are checked against the system's
    /// trusted certificates, or those in `caFile` (PEM); with
    /// `verify: false`, not at all.
    public static func client(caFile: String? = nil, verify: Bool = true) -> TLSContext? {
        _ = c_OPENSSL_init_ssl(0, nil)
        guard let ctx = c_SSL_CTX_new(c_TLS_client_method()) else {
            return nil
        }
        let context = TLSContext(ctx: ctx)
        if verify {
            var loaded = false
            if let file = caFile {
                let path = cString(file)
                loaded = c_SSL_CTX_load_verify_locations(ctx, UnsafePointer(path), nil) == 1
                path.deallocate()
            } else {
                loaded = c_SSL_CTX_set_default_verify_paths(ctx) == 1
            }
            if !loaded {
                return nil
            }
            c_SSL_CTX_set_verify(ctx, 1, nil) // SSL_VERIFY_PEER
        }
        return context
    }

    /// For servers: the certificate chain and private key, PEM files.
    public static func server(certificateFile: String, privateKeyFile: String) -> TLSContext? {
        _ = c_OPENSSL_init_ssl(0, nil)
        guard let ctx = c_SSL_CTX_new(c_TLS_server_method()) else {
            return nil
        }
        let context = TLSContext(ctx: ctx)
        let cert = cString(certificateFile)
        let key = cString(privateKeyFile)
        let ok =
            c_SSL_CTX_use_certificate_chain_file(ctx, UnsafePointer(cert)) == 1
            && c_SSL_CTX_use_PrivateKey_file(ctx, UnsafePointer(key), 1) == 1
        cert.deallocate()
        key.deallocate()
        return ok ? context : nil
    }
}

/// A TLS session over a TCP connection.
public final class TLSConnection {
    public let socket: TCPConnection
    let context: TLSContext
    let ssl: UnsafeMutableRawPointer
    var buffer: [UInt8] = []
    var closed = false

    init(socket: TCPConnection, context: TLSContext, ssl: UnsafeMutableRawPointer) {
        self.socket = socket
        self.context = context
        self.ssl = ssl
    }

    /// Connects to `host` on `port` and performs the handshake, checking
    /// the server's certificate for `host` (unless the context doesn't
    /// verify), or nil.
    public static func connect(host: String, port: Int, context: TLSContext) -> TLSConnection? {
        guard let tcp = TCPConnection.connect(host: host, port: port) else {
            return nil
        }
        guard let ssl = c_SSL_new(context.ctx) else {
            tcp.close()
            return nil
        }
        let c = TLSConnection(socket: tcp, context: context, ssl: ssl)
        let name = cString(host)
        if parseIPv4(host) == nil && parseIPv6(host) == nil {
            // Server name indication (SSL_set_tlsext_host_name).
            _ = c_SSL_ctrl(ssl, 55, 0, UnsafeMutableRawPointer(name))
        }
        let named = c_SSL_set1_host(ssl, UnsafePointer(name)) == 1
        name.deallocate()
        if !named || !c.handshake(client: true) {
            c.close()
            return nil
        }
        return c
    }

    /// The server side of a connection a `TCPListener` accepted: performs
    /// the handshake, or nil.
    public static func accept(_ tcp: TCPConnection, context: TLSContext) -> TLSConnection? {
        guard let ssl = c_SSL_new(context.ctx) else {
            tcp.close()
            return nil
        }
        let c = TLSConnection(socket: tcp, context: context, ssl: ssl)
        if !c.handshake(client: false) {
            c.close()
            return nil
        }
        return c
    }

    func handshake(client: Bool) -> Bool {
        // Non-blocking, so that waiting happens in `wait`, where other
        // tasks can run.
        _ = c_BIO_socket_nbio(socket.fd, 1)
        if c_SSL_set_fd(ssl, socket.fd) != 1 {
            return false
        }
        while true {
            let r = openSSL { client ? c_SSL_connect(ssl) : c_SSL_accept(ssl) }
            if r == 1 {
                return true
            }
            if !wait(r) {
                return false
            }
        }
    }

    /// After an OpenSSL call returned `r`: if it needs the socket to be
    /// readable or writable, waits for that and returns true. False if it
    /// failed or was closed, by another task, which freed `ssl`.
    func wait(_ r: Int32) -> Bool {
        let e = c_SSL_get_error(ssl, r)
        if e == 2 { // SSL_ERROR_WANT_READ
            return waitForIO(socket.fd, readable: true)
        }
        if e == 3 { // SSL_ERROR_WANT_WRITE
            return waitForIO(socket.fd, readable: false)
        }
        return false
    }

    /// Up to `max` bytes; empty at the end of the stream.
    public func read(max: Int = 4096) -> [UInt8] {
        if !buffer.isEmpty {
            let n = buffer.count < max ? buffer.count : max
            let out = Array(buffer[0..<n])
            buffer.removeFirst(n)
            return out
        }
        if closed {
            return []
        }
        let buf = UnsafeMutablePointer<UInt8>.allocate(capacity: max)
        defer { buf.deallocate() }
        while true {
            let n = openSSL { c_SSL_read(ssl, buf, Int32(max)) }
            if n > 0 {
                var out: [UInt8] = []
                for i in 0..<Int(n) {
                    out.append(buf[i])
                }
                return out
            }
            if !wait(n) {
                return []
            }
        }
    }

    /// The next line, without its `\n` (or `\r\n`); nil at the end.
    public func readLine() -> String? {
        var line: [UInt8] = []
        while true {
            if buffer.isEmpty {
                buffer = read()
                if buffer.isEmpty {
                    return line.isEmpty ? nil : String(decoding: line, as: UTF8.self)
                }
            }
            let b = buffer.removeFirst()
            if b == 10 {
                if line.last == 13 {
                    line.removeLast()
                }
                return String(decoding: line, as: UTF8.self)
            }
            line.append(b)
        }
    }

    /// Everything up to the end of the stream.
    public func readAll() -> [UInt8] {
        var out: [UInt8] = []
        while true {
            let chunk = read()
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
        var sent = 0
        while sent < bytes.count {
            let n = openSSL { c_SSL_write(ssl, UnsafePointer(buf + sent), Int32(bytes.count - sent)) }
            if n > 0 {
                sent += Int(n)
            } else if !wait(n) {
                return false
            }
        }
        return true
    }

    @discardableResult
    public func write(_ text: String) -> Bool {
        return write(bytes: Array(text.utf8))
    }

    /// Sends the TLS close notification and closes the socket. Other tasks'
    /// reads and writes that wait for it end, as if it had failed.
    public func close() {
        if !closed {
            closed = true
            _ = openSSL { c_SSL_shutdown(ssl) }
            c_SSL_free(ssl)
            socket.close()
        }
    }
}
