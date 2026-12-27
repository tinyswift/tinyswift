// HTTP/1.1 over TCPConnection: a server loop and a client.

/// A request: method, target and headers (names in lower case).
public struct HTTPRequest {
    public var method: String
    public var path: String
    public var headers: [String: String]
    public var body: [UInt8]

    public init(method: String, path: String, headers: [String: String] = [:], body: [UInt8] = []) {
        self.method = method
        self.path = path
        self.headers = headers
        self.body = body
    }

    public var text: String {
        return String(decoding: body, as: UTF8.self)
    }
}

/// A response: status code, headers and body.
public struct HTTPResponse {
    public var status: Int
    public var headers: [String: String]
    public var body: [UInt8]

    public init(status: Int = 200, headers: [String: String] = [:], body: [UInt8] = []) {
        self.status = status
        self.headers = headers
        self.body = body
    }

    /// A text response (`text/plain` unless `contentType` says otherwise).
    public init(status: Int = 200, text: String, contentType: String = "text/plain; charset=utf-8") {
        self.status = status
        self.headers = ["content-type": contentType]
        self.body = Array(text.utf8)
    }

    public var text: String {
        return String(decoding: body, as: UTF8.self)
    }
}

/// The reason phrase for common status codes.
public func reasonPhrase(_ status: Int) -> String {
    switch status {
    case 200: return "OK"
    case 201: return "Created"
    case 204: return "No Content"
    case 301: return "Moved Permanently"
    case 302: return "Found"
    case 304: return "Not Modified"
    case 400: return "Bad Request"
    case 401: return "Unauthorized"
    case 403: return "Forbidden"
    case 404: return "Not Found"
    case 405: return "Method Not Allowed"
    case 500: return "Internal Server Error"
    default: return "Status"
    }
}

/// Reads header lines up to the blank line; nil at the end of the stream.
func readHeaders(_ c: TCPConnection) -> [String: String]? {
    var headers: [String: String] = [:]
    while true {
        guard let line = c.readLine() else {
            return nil
        }
        if line.isEmpty {
            return headers
        }
        if let colon = line.firstIndex(of: ":") {
            let name = String(line[line.startIndex..<colon]).lowercased()
            let value = trimmingSpaces(String(line[line.index(after: colon)...]))
            headers[name] = value
        }
    }
}

func trimmingSpaces(_ s: String) -> String {
    var chars = Array(s)
    while let f = chars.first, f == " " || f == "\t" {
        chars.removeFirst()
    }
    while let l = chars.last, l == " " || l == "\t" {
        chars.removeLast()
    }
    return String(chars)
}

/// Reads one request from `c`, or nil if the stream ended or was malformed.
public func readRequest(_ c: TCPConnection) -> HTTPRequest? {
    guard let line = c.readLine() else {
        return nil
    }
    let parts = line.split(separator: " ")
    if parts.count < 2 {
        return nil
    }
    guard let headers = readHeaders(c) else {
        return nil
    }
    var body: [UInt8] = []
    if let length = headers["content-length"], let n = Int(length), n > 0 {
        body = c.read(exactly: n)
    }
    return HTTPRequest(method: String(parts[0]), path: String(parts[1]), headers: headers, body: body)
}

/// Writes `r` to `c`, with `Content-Length` and `Connection: close`.
public func writeResponse(_ c: TCPConnection, _ r: HTTPResponse) {
    var head = "HTTP/1.1 \(r.status) \(reasonPhrase(r.status))\r\n"
    for (name, value) in r.headers.sorted(by: { $0.key < $1.key }) {
        head += "\(name): \(value)\r\n"
    }
    head += "content-length: \(r.body.count)\r\nconnection: close\r\n\r\n"
    c.write(head)
    c.write(bytes: r.body)
}

/// Serves HTTP on `port`, calling `handler` for each request; each
/// connection is a task of its own. Stops after `limit` requests if given. Returns
/// false if it could not listen.
@discardableResult
public func serveHTTP(port: Int, limit: Int? = nil, _ handler: @escaping (HTTPRequest) -> HTTPResponse) -> Bool {
    guard let listener = TCPListener.listen(port: port) else {
        return false
    }
    // Each connection is served by its own task, so a slow client doesn't
    // hold up the others.
    let pending = ConnectionCount()
    var served = 0
    while limit == nil || served < limit! {
        guard let c = listener.accept() else {
            continue
        }
        served += 1
        pending.count += 1
        Task {
            if let request = readRequest(c) {
                writeResponse(c, handler(request))
            }
            c.close()
            pending.count -= 1
        }
    }
    listener.close()
    while pending.count > 0 && ts_co_run() > 0 {}
    return true
}

final class ConnectionCount {
    var count = 0
}

/// Sends `request` to `host:port` and reads the response, or nil.
public func fetch(host: String, port: Int, _ request: HTTPRequest) -> HTTPResponse? {
    guard let c = TCPConnection.connect(host: host, port: port) else {
        return nil
    }
    defer { c.close() }
    var head = "\(request.method) \(request.path) HTTP/1.1\r\nhost: \(host)\r\n"
    for (name, value) in request.headers.sorted(by: { $0.key < $1.key }) {
        head += "\(name): \(value)\r\n"
    }
    head += "content-length: \(request.body.count)\r\nconnection: close\r\n\r\n"
    if !c.write(head) || !c.write(bytes: request.body) {
        return nil
    }
    guard let status = c.readLine() else {
        return nil
    }
    let parts = status.split(separator: " ")
    guard parts.count >= 2, let code = Int(String(parts[1])), let headers = readHeaders(c) else {
        return nil
    }
    var body: [UInt8]
    if let length = headers["content-length"], let n = Int(length) {
        body = c.read(exactly: n)
    } else {
        body = c.readAll()
    }
    return HTTPResponse(status: code, headers: headers, body: body)
}

/// `GET path` from `host:port`.
public func httpGet(host: String, port: Int, path: String) -> HTTPResponse? {
    return fetch(host: host, port: port, HTTPRequest(method: "GET", path: path))
}
