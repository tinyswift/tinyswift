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
