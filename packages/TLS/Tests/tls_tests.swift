import Testing
@testable import TLS
import Net

// The tests use `cert.pem` and `key.pem` in the current directory, a
// self-signed certificate for `localhost` (CI makes them with `openssl
// req`); without them they check only what needs no certificate.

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
