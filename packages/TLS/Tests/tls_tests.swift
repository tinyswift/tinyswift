import Testing
@testable import TLS
import Net

// The tests use `cert.pem` and `key.pem` in the current directory, a
// self-signed certificate for `localhost` (CI makes them with `openssl
// req`); without them they check only what needs no certificate.

// tinyswift's task runtime: runs another task, waiting for one to be ready.
@_extern(c) func ts_co_run() -> Int

func freePort(_ base: Int) -> TCPListener? {
    for p in base..<(base + 200) {
        if let l = TCPListener.listen(port: p) {
            return l
        }
    }
    return nil
}

/// Records a failed expectation.
func fail(_ what: String) {
    #expect(what == "")
}

/// Whether the test certificate is there.
func haveCertificate() -> Bool {
    return TLSContext.server(certificateFile: "cert.pem", privateKeyFile: "key.pem") != nil
}

@Test func makesContexts() {
    #expect(TLSContext.client() != nil)
    #expect(TLSContext.client(verify: false) != nil)
    #expect(TLSContext.client(caFile: "no-such-file.pem") == nil)
    #expect(TLSContext.server(certificateFile: "no-such-file.pem", privateKeyFile: "no-such-key.pem") == nil)
}

@Test func echoesOverTLS() {
    guard haveCertificate() else {
        return
    }
    guard let listener = freePort(24200),
        let server = TLSContext.server(certificateFile: "cert.pem", privateKeyFile: "key.pem"),
        let client = TLSContext.client(caFile: "cert.pem")
    else {
        fail("setup")
        return
    }
    // The server: a task per connection.
    Task {
        while true {
            guard let tcp = listener.accept() else {
                break
            }
            Task {
                guard let c = TLSConnection.accept(tcp, context: server) else {
                    return
                }
                let line = c.readLine() ?? ""
                c.write("secret \(line)\n")
                c.close()
            }
        }
    }
    guard let c = TLSConnection.connect(host: "localhost", port: listener.port, context: client) else {
        fail("connect")
        return
    }
    c.write("hello\n")
    #expect(c.readLine() == "secret hello")
    #expect(c.readLine() == nil)
    c.close()
    // The certificate is for `localhost`, not for another name.
    #expect(TLSConnection.connect(host: "127.0.0.1", port: listener.port, context: client) == nil)
    // A client that trusts only the system's certificates rejects it.
    if let strict = TLSContext.client() {
        #expect(TLSConnection.connect(host: "localhost", port: listener.port, context: strict) == nil)
    }
    listener.close()
}

/// Clients that hang up, in the handshake or before they have the whole
/// response: the server goes on, and so do its other connections.
@Test func survivesClientsThatHangUp() {
    guard haveCertificate() else {
        return
    }
    guard let listener = freePort(24600),
        let server = TLSContext.server(certificateFile: "cert.pem", privateKeyFile: "key.pem"),
        let client = TLSContext.client(caFile: "cert.pem")
    else {
        fail("setup")
        return
    }
    let failures = Failures()
    Task {
        while true {
            guard let tcp = listener.accept() else {
                break
            }
            Task {
                guard let c = TLSConnection.accept(tcp, context: server) else {
                    failures.handshakes += 1
                    return
                }
                let line = c.readLine() ?? ""
                if line == "big" {
                    c.write("go\n")
                    // Until the client has hung up.
                    waitForIO(tcp.fd, readable: true)
                    let big = [UInt8](repeating: 120, count: 1 << 16)
                    var writes = 0
                    while writes < 1000 && c.write(bytes: big) {
                        writes += 1
                    }
                    if writes < 1000 {
                        failures.writes += 1
                    }
                } else {
                    c.write("secret \(line)\n")
                }
                c.close()
            }
        }
    }
    // Connected all along, waiting for its turn.
    guard let patient = TLSConnection.connect(host: "localhost", port: listener.port, context: client) else {
        fail("connect")
        return
    }
    for round in 1...3 {
        // Not TLS at all, then gone.
        guard let plain = TCPConnection.connect(host: "localhost", port: listener.port) else {
            fail("connect")
            return
        }
        plain.write("GET / HTTP/1.1\r\n\r\n")
        plain.close()
        guard let c = TLSConnection.connect(host: "localhost", port: listener.port, context: client) else {
            fail("connect")
            return
        }
        c.write("big\n")
        #expect(c.readLine() == "go")
        // Without TLS's goodbye, like a program that was stopped.
        c.socket.close()
        while failures.writes < round || failures.handshakes < round {
            _ = ts_co_run()
        }
        c.closed = true
    }
    // One client's failed handshake isn't taken for an error of another
    // connection, which waits for the rest of a line.
    guard let plain = TCPConnection.connect(host: "localhost", port: listener.port) else {
        fail("connect")
        return
    }
    plain.write("GET / HTTP/1.1\r\n\r\n")
    while failures.handshakes < 4 {
        _ = ts_co_run()
    }
    patient.write("hel")
    _ = ts_co_run()
    patient.write("lo\n")
    #expect(patient.readLine() == "secret hello")
    patient.close()
    plain.close()
    listener.close()
}

final class Failures {
    var handshakes = 0
    var writes = 0
}

/// Closing a connection ends another task's read of it.
@Test func closingEndsWaits() {
    guard haveCertificate() else {
        return
    }
    guard let listener = freePort(24800),
        let server = TLSContext.server(certificateFile: "cert.pem", privateKeyFile: "key.pem"),
        let client = TLSContext.client(caFile: "cert.pem")
    else {
        fail("setup")
        return
    }
    Task {
        if let tcp = listener.accept(), let c = TLSConnection.accept(tcp, context: server) {
            _ = c.readLine()
            c.close()
        }
    }
    guard let c = TLSConnection.connect(host: "localhost", port: listener.port, context: client) else {
        fail("connect")
        return
    }
    let failures = Failures()
    Task {
        #expect(c.readLine() == nil)
        failures.handshakes = 1
    }
    c.close()
    #expect(!c.write("more"))
    while failures.handshakes < 1 && ts_co_run() > 0 {}
    #expect(failures.handshakes == 1)
    listener.close()
}
