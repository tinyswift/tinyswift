# TLS

TLS for tinyswift programs, over OpenSSL (libssl 1.1 or 3), on top of the
[Net](../Net) package's TCP connections.

```swift
import TLS

let context = TLSContext.client()!  // trusts the system's certificates
if let c = TLSConnection.connect(host: "example.com", port: 443, context: context) {
    c.write("GET / HTTP/1.1\r\nHost: example.com\r\nConnection: close\r\n\r\n")
    print(c.readLine() ?? "")
    c.close()
}
```

A server wraps the connections a `TCPListener` accepts:

```swift
let server = TLSContext.server(certificateFile: "cert.pem", privateKeyFile: "key.pem")!
while let tcp = listener.accept() {
    Task {
        if let c = TLSConnection.accept(tcp, context: server) {
            c.write("hello\n")
            c.close()
        }
    }
}
```

Clients check the server's certificate and its name, against the
system's trusted certificates or those in `TLSContext.client(caFile:)`;
`verify: false` turns that off. Handshakes, reads and writes wait for
the socket the way Net's do, so other tasks run in the meantime. A peer
that hangs up is an error for its connection only, as in Net.

The manifest links `ssl` and `crypto` (`link = ["ssl", "crypto"]`). On
macOS, Homebrew's OpenSSL needs its library path:
`tinyswift test -L/opt/homebrew/opt/openssl@3/lib`.

The tests use a self-signed certificate for `localhost` in `cert.pem`
and `key.pem`, if present:

```sh
openssl req -x509 -newkey rsa:2048 -nodes -keyout key.pem -out cert.pem \
  -days 2 -subj /CN=localhost -addext subjectAltName=DNS:localhost
tinyswift test
```
