import Testing
@testable import Net

// Single-threaded: the kernel completes a connection into the listener's
// backlog, so a client can connect and send before the server accepts.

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

@Test func parsesAddresses() {
    #expect(parseIPv4("127.0.0.1") == [127, 0, 0, 1])
    #expect(parseIPv4("256.0.0.1") == nil)
    #expect(parseIPv4("1.2.3") == nil)
}

@Test func parsesIPv6Addresses() {
    #expect(parseIPv6("::1") == [0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1])
    #expect(parseIPv6("::") == [UInt8](repeating: 0, count: 16))
    #expect(parseIPv6("2001:db8::ff00:42") == [0x20, 0x01, 0x0d, 0xb8, 0, 0, 0, 0, 0, 0, 0, 0, 0xff, 0, 0, 0x42])
    #expect(parseIPv6("1:2:3:4:5:6:7:8") == [0, 1, 0, 2, 0, 3, 0, 4, 0, 5, 0, 6, 0, 7, 0, 8])
    #expect(parseIPv6("::ffff:10.0.0.1") == [0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0xff, 0xff, 10, 0, 0, 1])
    #expect(parseIPv6("1::2::3") == nil)
    #expect(parseIPv6("1:2:3:4:5:6:7:8:9") == nil)
    #expect(parseIPv6("12345::") == nil)
    #expect(parseIPv6("127.0.0.1") == nil)
}

/// TCP over IPv6 loopback, where the system has IPv6.
@Test func echoesOverIPv6() {
    if !hasIPv6() {
        return
    }
    var found: TCPListener? = nil
    for p in 23800..<24000 {
        if let l = TCPListener.listen(port: p, address: "::1") {
            found = l
            break
        }
    }
    guard let listener = found else {
        fail("listen on ::1")
        return
    }
    guard let client = TCPConnection.connect(host: "::1", port: listener.port) else {
        fail("connect to ::1")
        return
    }
    client.write("v6\n")
    guard let server = listener.accept() else {
        fail("accept")
        return
    }
    #expect(server.readLine() == "v6")
    server.close()
    client.close()
    listener.close()
}

@Test func resolvesNames() {
    #expect(resolveIPv4("localhost") == [127, 0, 0, 1])
    #expect(resolveIPv4("10.1.2.3") == [10, 1, 2, 3])
    #expect(resolveIPv4("no-such-host.invalid") == nil)
}

@Test func echoesOverTCP() {
    guard let listener = freePort(23000) else {
        fail("setup")
        return
    }
    guard let client = TCPConnection.connect(host: "localhost", port: listener.port) else {
        fail("setup")
        return
    }
    client.write("hello\nworld\n")
    guard let server = listener.accept() else {
        fail("setup")
        return
    }
    #expect(server.readLine() == "hello")
    #expect(server.readLine() == "world")
    server.write("bye\r\n")
    server.close()
    #expect(client.readLine() == "bye")
    #expect(client.readLine() == nil)
    client.close()
    listener.close()
}

/// A line that arrives in parts, the first with the end of another line.
@Test func readsLinesInParts() {
    guard let listener = freePort(23600),
        let client = TCPConnection.connect(host: "127.0.0.1", port: listener.port)
    else {
        fail("setup")
        return
    }
    client.write("one\ntw")
    guard let server = listener.accept() else {
        fail("setup")
        return
    }
    #expect(server.readLine() == "one")
    client.write("o\r\nthree")
    #expect(server.readLine() == "two")
    client.close()
    #expect(server.readLine() == "three")
    #expect(server.readLine() == nil)
    server.close()
    listener.close()
}

@Test func servesConnectionsConcurrently() {
    guard let listener = freePort(23400) else {
        fail("setup")
        return
    }
    // The server: a task per connection.
    Task {
        while true {
            guard let c = listener.accept() else {
                break
            }
            Task {
                let line = c.readLine() ?? ""
                c.write("echo \(line)\n")
                c.close()
            }
        }
    }
    // A client that connects and stays silent doesn't hold up the next.
    guard let idle = TCPConnection.connect(host: "localhost", port: listener.port),
        let busy = TCPConnection.connect(host: "localhost", port: listener.port)
    else {
        fail("setup")
        return
    }
    busy.write("hi\n")
    #expect(busy.readLine() == "echo hi")
    idle.write("late\n")
    #expect(idle.readLine() == "echo late")
    busy.close()
    idle.close()
    listener.close()
}

@Test func servesHTTP() {
    guard let listener = freePort(23200) else {
        fail("setup")
        return
    }
    guard let client = TCPConnection.connect(host: "127.0.0.1", port: listener.port) else {
        fail("setup")
        return
    }
    client.write("POST /echo HTTP/1.1\r\nHost: x\r\nContent-Length: 5\r\nX-Name:  tiny \r\n\r\nabcde")
    guard let c = listener.accept(), let request = readRequest(c) else {
        fail("setup")
        return
    }
    #expect(request.method == "POST")
    #expect(request.path == "/echo")
    #expect(request.headers["x-name"] == "tiny")
    #expect(request.text == "abcde")
    writeResponse(c, HTTPResponse(status: 201, text: "got \(request.text)"))
    c.close()
    let response = String(decoding: client.readAll(), as: UTF8.self)
    #expect(response.hasPrefix("HTTP/1.1 201 Created\r\n"))
    #expect(response.hasSuffix("\r\n\r\ngot abcde"))
    client.close()
    listener.close()
}

/// Two tasks waiting for connections to one listener: a single client wakes
/// both, and the one that gets nothing waits on, without holding up the rest.
@Test func sharesAListener() {
    guard let listener = freePort(24000) else {
        fail("setup")
        return
    }
    for _ in 0..<2 {
        Task {
            guard let c = listener.accept() else {
                return
            }
            c.write("echo \(c.readLine() ?? "")\n")
            c.close()
        }
    }
    for name in ["one", "two"] {
        guard let client = TCPConnection.connect(host: "127.0.0.1", port: listener.port) else {
            fail("setup")
            return
        }
        client.write("\(name)\n")
        #expect(client.readLine() == "echo \(name)")
        client.close()
    }
    listener.close()
}

/// Writes until it fails. The first writes may still succeed: the other
/// end's system answers them with a reset.
func expectWritesFail(_ c: TCPConnection) {
    let big = [UInt8](repeating: 120, count: 1 << 16)
    var writes = 0
    while writes < 1000 && c.write(bytes: big) {
        writes += 1
    }
    #expect(writes < 1000)
    #expect(!c.write("more"))
}

/// A client that hangs up before it has the whole response: writing to it
/// fails, and the program goes on.
@Test func survivesClientsThatHangUp() {
    guard let listener = freePort(24400) else {
        fail("setup")
        return
    }
    for _ in 0..<3 {
        guard let client = TCPConnection.connect(host: "127.0.0.1", port: listener.port), let c = listener.accept() else {
            fail("setup")
            return
        }
        client.close()
        expectWritesFail(c)
        c.close()
    }
    // Gone before it is accepted.
    if let client = TCPConnection.connect(host: "127.0.0.1", port: listener.port) {
        client.close()
        if let c = listener.accept() {
            expectWritesFail(c)
            c.close()
        }
    }
    // The other end too: a server that hangs up on a client.
    guard let client = TCPConnection.connect(host: "127.0.0.1", port: listener.port), let c = listener.accept() else {
        fail("setup")
        return
    }
    c.close()
    expectWritesFail(client)
    client.close()
    listener.close()
}

/// Closing a listener or a connection wakes the tasks that wait for it, and
/// they leave alone whatever gets its descriptor next.
@Test func closingEndsWaits() {
    guard let listener = freePort(24800) else {
        fail("setup")
        return
    }
    let ended = Ended()
    for _ in 0..<2 {
        Task {
            #expect(listener.accept() == nil)
            ended.count += 1
        }
    }
    listener.close()
    #expect(listener.accept() == nil)
    // Very likely with the same descriptor.
    guard let next = freePort(24800),
        let client = TCPConnection.connect(host: "127.0.0.1", port: next.port),
        let server = next.accept()
    else {
        fail("setup")
        return
    }
    while ended.count < 2 && ts_co_run() > 0 {}
    #expect(ended.count == 2)

    Task {
        #expect(server.readLine() == nil)
        ended.count += 1
    }
    Task {
        // Nobody reads this, so it waits for room.
        #expect(!server.write(bytes: [UInt8](repeating: 120, count: 1 << 24)))
        ended.count += 1
    }
    server.close()
    #expect(server.read() == [])
    #expect(!server.write("more"))
    while ended.count < 4 && ts_co_run() > 0 {}
    #expect(ended.count == 4)
    client.close()
    next.close()
}

final class Ended {
    var count = 0
}
