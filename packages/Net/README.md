# Net

TCP sockets and HTTP/1.1 for tinyswift, written in Swift on top of the
POSIX socket API (`@_extern(c)`), for Linux and macOS.

```toml
[dependencies]
Net = { path = "../packages/Net" }
```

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
  `serveHTTP(port:limit:_:)` (one connection at a time),
  `fetch(host:port:_:)` and `httpGet(host:port:path:)`.

Hosts are IPv4 addresses (or `localhost`); there is no DNS lookup yet.
[examples/web](../../examples/web) is a small service built on it.
