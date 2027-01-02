// Foundation's `Timer`, for the programs that name one. Its run loop
// (`threads.swift`) fires it.

class Timer: _RunLoopTimer, @unchecked Sendable {
    let timeInterval: Double
    let _repeats: Bool
    let _block: (Timer) -> Void
    var tolerance: Double = 0
    var userInfo: Any? { nil }
    var isValid: Bool { _valid }
    var fireDate: Date {
        get { Date(timeIntervalSince1970: _next) }
        set { _next = newValue.timeIntervalSince1970 }
    }
    init(fire date: Date, interval: Double, repeats: Bool, block: @escaping (Timer) -> Void) {
        timeInterval = repeats ? max(interval, 0.0001) : 0
        _repeats = repeats
        _block = block
        super.init(date.timeIntervalSince1970)
    }
    init(timeInterval interval: Double, repeats: Bool, block: @escaping (Timer) -> Void) {
        timeInterval = repeats ? max(interval, 0.0001) : 0
        _repeats = repeats
        _block = block
        super.init(Date(timeIntervalSinceNow: interval).timeIntervalSince1970)
    }
    @discardableResult
    static func scheduledTimer(
        withTimeInterval interval: Double, repeats: Bool, block: @escaping (Timer) -> Void
    ) -> Timer {
        let timer = Timer(timeInterval: interval, repeats: repeats, block: block)
        RunLoop.current._add(timer)
        return timer
    }
    func fire() {
        if !_valid { return }
        _block(self)
        if !_repeats { invalidate() }
    }
    func invalidate() {
        _valid = false
    }
    override func _due(_ now: Double) {
        if _repeats {
            // (Times that are over are left out.)
            _next += (((now - _next) / timeInterval).rounded(.down) + 1) * timeInterval
        }
        fire()
    }
}
extension RunLoop {
    func add(_ timer: Timer, forMode mode: RunLoop.Mode) {
        _add(timer)
    }
}
