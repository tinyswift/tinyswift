// Tasks that wait for WASI sockets let the others run.
import Net

func listen(from base: Int) -> TCPListener? {
    for port in base..<(base + 200) {
        if let l = TCPListener.listen(port: port, address: "127.0.0.1") {
            return l
        }
    }
    return nil
}

func connect(_ l: TCPListener) -> TCPConnection {
    return TCPConnection.connect(host: "127.0.0.1", port: l.port)!
}

let listener = listen(from: 24300)!

/// Echoes lines, with a task for each connection.
func serve(_ connections: Int) async {
    for _ in 0..<connections {
        guard let c = listener.accept() else {
            print("accept failed")
            return
        }
        Task {
            while let line = c.readLine() {
                c.write("echo \(line)\n")
            }
            c.close()
        }
    }
}

// Every client is connected before any says something, and they speak in the
// opposite order.
let server = Task { await serve(40) }
var clients: [TCPConnection] = []
for _ in 0..<40 {
    clients.append(connect(listener))
}
await server.value
var right = 0
for i in 0..<40 {
    clients[39 - i].write("\(i)\n")
    if clients[39 - i].readLine() == "echo \(i)" {
        right += 1
    }
}
for c in clients {
    c.close()
}
print("clients:", right)

// Timers and tasks that keep the processor busy go on while others wait.
let quiet = Task { await serve(1) }
let client = connect(listener)
var log: [String] = []
let reader = Task {
    log.append(client.readLine() ?? "end")
}
let sleeper = Task {
    try? await Task.sleep(nanoseconds: 30_000_000)
    log.append("slept")
    client.write("late\n")
}
var turns = 0
let busy = Task {
    while log.count < 2 {
        turns += 1
        await Task.yield()
    }
}
await reader.value
await sleeper.value
await busy.value
print(log, turns > 1)

// More than the buffers on the way hold: the writer waits for the reader.
let big = Task { () -> Int in
    let c = listener.accept()!
    try? await Task.sleep(nanoseconds: 10_000_000)
    let bytes = c.readAll()
    c.close()
    return bytes.count
}
let sender = connect(listener)
print(sender.write(bytes: [UInt8](repeating: 7, count: 8_000_000)))
sender.close()
print("received:", await big.value)

// Closing a socket ends the waits for it.
let other = connect(listener)
let ends = Task { other.readLine() == nil }
let accepts = Task { () -> Bool in
    let first = listener.accept()
    let second = listener.accept()
    first?.close()
    return first != nil && second == nil
}
try? await Task.sleep(nanoseconds: 10_000_000)
other.close()
other.close()
listener.close()
print("closed:", await ends.value, await accepts.value)
client.close()
await quiet.value
print("done")
