// The Net package on WASI sockets: a client and a server in one program,
// taking turns (the host completes connections and buffers what is sent).
import Net

func listen(from base: Int, address: String) -> TCPListener? {
    for port in base..<(base + 200) {
        if let l = TCPListener.listen(port: port, address: address) {
            return l
        }
    }
    return nil
}

func echo(host: String, address: String) -> String {
    guard let listener = listen(from: 24000, address: address) else {
        return "cannot listen"
    }
    defer { listener.close() }
    guard let client = TCPConnection.connect(host: host, port: listener.port) else {
        return "cannot connect"
    }
    client.write("hello\nwor")
    guard let server = listener.accept() else {
        return "cannot accept"
    }
    var lines = [server.readLine() ?? "?"]
    client.write("ld\n")
    lines.append(server.readLine() ?? "?")
    server.write("bye\r\n")
    server.close()
    let last = client.readLine() ?? "?"
    let end = client.readLine() == nil
    client.close()
    return "\(lines) \(last) \(end)"
}

print("IPv4:", echo(host: "127.0.0.1", address: "127.0.0.1"))
print("name:", echo(host: "localhost", address: "127.0.0.1"))
if hasIPv6() {
    print("IPv6:", echo(host: "::1", address: "::1"))
}
print(resolveIPv4("localhost") ?? [], resolveAddress("no-such-host.invalid") == nil)

// Handles and memory are given back: many connections, one after another.
var same = 0
for _ in 0..<200 {
    if echo(host: "127.0.0.1", address: "127.0.0.1") == "[\"hello\", \"world\"] bye true" {
        same += 1
    }
}
print(same)

print("nobody there:", httpGet(host: "127.0.0.1", port: 1, path: "/") == nil)
print("bad port:", TCPListener.listen(port: 70000) == nil)
