// References to objects that are passed around as plain pointers.

final class Session {
    var count = 1

    deinit {
        print("gone", count)
    }
}

func callback(_ context: UnsafeMutableRawPointer?) {
    guard let context else {
        return
    }
    let session = Unmanaged<Session>.fromOpaque(context).takeUnretainedValue()
    session.count += 1
}

func run() {
    let session = Session()
    let kept = Unmanaged.passRetained(session)
    let context = kept.toOpaque()
    callback(context)
    callback(context)
    callback(nil)
    print(session.count)
    let back = Unmanaged<Session>.fromOpaque(context).takeRetainedValue()
    print(back === session, Unmanaged.passUnretained(session).toOpaque() == context)
}

run()

func leave() -> Unmanaged<Session> {
    let session = Session()
    session.count = 7
    return Unmanaged.passRetained(session)
}

let left = leave()
print("still there")
left.retain().release()
left.release()
print("end")
