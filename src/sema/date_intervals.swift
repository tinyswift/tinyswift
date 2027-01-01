// Foundation's `DateInterval`.
struct DateInterval: Comparable, Hashable, Sendable, CustomStringConvertible {
    var start: Date
    var duration: Double
    var end: Date {
        get { return start.addingTimeInterval(duration) }
        set { duration = newValue.timeIntervalSince(start) }
    }
    init() {
        start = Date()
        duration = 0
    }
    init(start: Date, end: Date) {
        precondition(end >= start, "Reverse intervals are not allowed")
        self.start = start
        duration = end.timeIntervalSince(start)
    }
    init(start: Date, duration: Double) {
        precondition(duration >= 0, "Negative durations are not allowed")
        self.start = start
        self.duration = duration
    }
    func contains(_ date: Date) -> Bool { return date >= start && date <= end }
    func intersects(_ other: DateInterval) -> Bool { return start <= other.end && other.start <= end }
    func intersection(with other: DateInterval) -> DateInterval? {
        if !intersects(other) {
            return nil
        }
        return DateInterval(start: max(start, other.start), end: min(end, other.end))
    }
    func compare(_ other: DateInterval) -> ComparisonResult {
        return self < other ? .orderedAscending : other < self ? .orderedDescending : .orderedSame
    }
    static func < (a: DateInterval, b: DateInterval) -> Bool {
        return a.start != b.start ? a.start < b.start : a.duration < b.duration
    }
    var description: String { return "\(start) to \(end)" }
}
