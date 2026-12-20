// Noncopyable types: `~Copyable` structs with `deinit`, borrowing and
// consuming parameters and methods, `consume`, and `discard self`.

struct FileHandle: ~Copyable {
    let fd: Int
    var writes: Int = 0

    init(fd: Int) {
        self.fd = fd
        print("open \(fd)")
    }

    borrowing func describe() -> String {
        return "fd \(fd) after \(writes) writes"
    }

    mutating func write(_ text: String) {
        writes += 1
        print("write \(fd): \(text)")
    }

    // Ends the handle's lifetime without running `deinit`.
    consuming func close() {
        print("close \(fd)")
        discard self
    }

    // Takes ownership of `self`: `deinit` runs when it returns.
    consuming func finish() -> Int {
        print("finish \(fd)")
        return writes
    }

    deinit {
        print("deinit \(fd)")
    }
}

struct Logger: ~Copyable {
    var handle: FileHandle
    let name: String

    mutating func log(_ message: String) {
        handle.write("[\(name)] \(message)")
    }
}

func show(_ h: borrowing FileHandle) {
    print("show \(h.describe())")
}

func take(_ h: consuming FileHandle) {
    print("take \(h.fd)")
}

func forward(_ h: consuming FileHandle) {
    take(h)
    print("forwarded")
}

func make(_ fd: Int) -> FileHandle {
    let h = FileHandle(fd: fd)
    return h
}

func replace(_ h: inout FileHandle) {
    h.write("before replace")
    h = FileHandle(fd: h.fd + 100)
}

func closing() {
    var a = FileHandle(fd: 1)
    a.write("hello")
    show(a)
    a.close()
    print("after close")
}

func moving() {
    let b = make(2)
    take(b)
    print("after take")
    let c = FileHandle(fd: 3)
    let d = consume c
    show(d)
    forward(d)
    print("after forward")
}

func finishing() {
    var h = FileHandle(fd: 4)
    h.write("a")
    h.write("b")
    let n = h.finish()
    print("wrote \(n)")
}

func reassigning() {
    var e = FileHandle(fd: 5)
    e.write("x")
    e = FileHandle(fd: 6)
    replace(&e)
    print(e.describe())
}

func maybe(_ flag: Bool) {
    let h = FileHandle(fd: flag ? 7 : 8)
    if flag {
        take(h)
    } else {
        print("kept \(h.fd)")
    }
}

func looping() {
    for i in 0..<2 {
        let h = FileHandle(fd: 10 + i)
        take(h)
    }
    print("loop done")
}

func logging() {
    var log = Logger(handle: FileHandle(fd: 20), name: "app")
    log.log("started")
    log.log("stopped")
    print("logged \(log.handle.writes)")
}

func copyable() {
    let s = "moved string"
    let t = consume s
    print(t)
}

closing()
moving()
finishing()
reassigning()
maybe(true)
maybe(false)
looping()
logging()
copyable()
print("done")
