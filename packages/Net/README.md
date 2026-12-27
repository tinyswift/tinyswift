# Net

TCP sockets and HTTP/1.1 for tinyswift, written in Swift on top of the
POSIX socket API (`@_extern(c)`), for Linux and macOS, and on WASI sockets
(`@_extern(wasm)`) for WebAssembly components.

```toml
[dependencies]
Net = { path = "../packages/Net" }
```

(or `Net = "0.1"` from a [registry](../../README.md#package-registries)
that it was published to).

```swift
import Net

serveHTTP(port: 8080) { request in
    HTTPResponse(text: "Hello from \(request.path)\n")
}
```

* `TCPListener.listen(port:)`, `accept()`; `TCPConnection.connect(host:port:)`,
  `read(max:)`, `read(exactly:)`, `readLine()`, `readAll()`, `write(_:)`,
  `write(bytes:)`, `close()`.
* `HTTPRequest`, `HTTPResponse`, `readRequest(_:)`, `writeResponse(_:_:)`,
  `serveHTTP(port:limit:_:)` (a task per connection),
  `fetch(host:port:_:)` and `httpGet(host:port:path:)`.

Accepting, reading and writing wait for the socket to be ready while other
tasks run, so a server can give each connection its own `Task`, and a
client that stays silent doesn't hold up the rest. When every task waits
for I/O, the program sleeps in `poll`. Looking up a host name natively does
hold up the other tasks.

A peer that hangs up doesn't end the program: `write` returns false (there
is no SIGPIPE), and reads return what arrived, then nothing.

Closing a connection or listener ends other tasks' waits for it, as if it
had failed: `accept` returns nil, and a server's loop can end.

Hosts are names, resolved with the system's resolver (`resolveAddress`,
which prefers IPv4), or IPv4 or IPv6 addresses (`parseIPv6` reads `::1`,
`2001:db8::1` and `::ffff:10.0.0.1`). `TCPListener.listen(port:address:)`
listens on IPv4 by default; `address: "::"` listens on IPv6. The socket
layouts of Linux, macOS and FreeBSD are all handled.
[examples/web](../../examples/web) is a small service built on it.

## WebAssembly

The same programs run as WASI 0.2 components. The host decides whether a
component gets the network and a name resolver:

```sh
cd examples/web
tinyswift emit-wasm --component -o web.wasm
wasmtime run -S inherit-network,allow-ip-name-lookup web.wasm serve 8080
```

Tasks that wait for the network let the others run there too, so `serveHTTP`
serves many connections at once.
`TCPConnection.fd` and `waitForIO` (and so the `TLS` package) are for native
programs only.
