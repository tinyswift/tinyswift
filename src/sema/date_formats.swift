// Foundation's `formatted()` of a `Date`, as in American English.
extension Date {
    struct ISO8601FormatStyle: Sendable {
        enum DateSeparator: Sendable { case dash, omitted }
        enum DateTimeSeparator: Sendable { case space, standard }
        enum TimeSeparator: Sendable { case colon, omitted }
        enum TimeZoneSeparator: Sendable { case colon, omitted }
        var timeZone = TimeZone(secondsFromGMT: 0)!
        var __fields = 0
        var __fraction = false
        var __dash = "-"
        var __between = "T"
        var __colon = ":"
        var __zoneColon = ""
        init() {}
        static var iso8601: ISO8601FormatStyle { return ISO8601FormatStyle() }
        func __with(_ field: Int) -> ISO8601FormatStyle { var s = self; s.__fields |= field; return s }
        func year() -> ISO8601FormatStyle { return __with(1) }
        func month() -> ISO8601FormatStyle { return __with(2) }
        func day() -> ISO8601FormatStyle { return __with(4) }
        func time(includingFractionalSeconds: Bool) -> ISO8601FormatStyle {
            var s = __with(8)
            s.__fraction = includingFractionalSeconds
            return s
        }
        func timeZone(separator: TimeZoneSeparator) -> ISO8601FormatStyle {
            var s = __with(16)
            s.__zoneColon = separator == .colon ? ":" : ""
            return s
        }
        func dateSeparator(_ separator: DateSeparator) -> ISO8601FormatStyle {
            var s = self
            s.__dash = separator == .dash ? "-" : ""
            return s
        }
        func dateTimeSeparator(_ separator: DateTimeSeparator) -> ISO8601FormatStyle {
            var s = self
            s.__between = separator == .space ? " " : "T"
            return s
        }
        func timeSeparator(_ separator: TimeSeparator) -> ISO8601FormatStyle {
            var s = self
            s.__colon = separator == .colon ? ":" : ""
            return s
        }
        func format(_ value: Date) -> String {
            let shown = __fields == 0 ? 31 : __fields
            let offset = timeZone.secondsFromGMT(for: value)
            let all = (value + Double(offset)).ISO8601Format().dropLast().split(separator: "T").map { String($0) }
            let parts = all[0].split(separator: "-").map { String($0) }
            var date: [String] = []
            for k in 0..<3 where shown & (1 << k) != 0 {
                date.append(parts[k])
            }
            var text = date.joined(separator: __dash)
            if shown & 8 != 0 {
                text += text.isEmpty ? "" : __between
                text += all[1].split(separator: ":").map { String($0) }.joined(separator: __colon)
                if __fraction {
                    let seconds = value.timeIntervalSince1970
                    let part = Int((seconds - seconds.rounded(.down)) * 1000)
                    text += "." + String(String(1000 + part).dropFirst())
                }
            }
            if shown & 16 != 0 {
                if offset == 0 {
                    return text + "Z"
                }
                let minutes = abs(offset) / 60
                text += (offset < 0 ? "-" : "+") + String(String(100 + minutes / 60).dropFirst()) + __zoneColon
                text += String(String(100 + minutes % 60).dropFirst())
            }
            return text
        }
    }
    struct FormatStyle: Sendable {
        enum DateStyle: Int, Sendable { case omitted, numeric, abbreviated, long, complete }
        enum TimeStyle: Int, Sendable { case omitted, shortened, standard, complete }
        enum __Width: Int, Sendable { case none, numeric, twoDigits, abbreviated, wide, narrow }
        struct Symbol {
            struct Width: Sendable {
                let __w: __Width
                static var defaultDigits: Width { Width(__w: .numeric) }
                static var twoDigits: Width { Width(__w: .twoDigits) }
                static var abbreviated: Width { Width(__w: .abbreviated) }
                static var wide: Width { Width(__w: .wide) }
            }
        }
        var timeZone = TimeZone.current
        var __year = __Width.none
        var __month = __Width.none
        var __day = __Width.none
        var __weekday = __Width.none
        var __time = TimeStyle.omitted
        var __hour = false
        var __minute = false
        var __second = false
        init() {}
        init(
            date: DateStyle? = nil, time: TimeStyle? = nil, locale: Locale = .current,
            calendar: Calendar = .current, timeZone: TimeZone = .current
        ) {
            self.timeZone = timeZone
            __set(date ?? (time == nil ? .numeric : .omitted), time ?? (date == nil ? .shortened : .omitted))
        }
        mutating func __set(_ date: DateStyle, _ time: TimeStyle) {
            if date != .omitted {
                __year = .numeric
                __day = .numeric
                __month = date == .numeric ? .numeric : date == .abbreviated ? .abbreviated : .wide
                __weekday = date == .complete ? .wide : .none
            }
            __time = time
            __hour = time != .omitted
            __minute = __hour
            __second = time == .standard || time == .complete
        }
        static var dateTime: FormatStyle { return FormatStyle() }
        // (There are only American texts.)
        func locale(_ locale: Locale) -> FormatStyle { return self }
        func year() -> FormatStyle { var s = self; s.__year = .numeric; return s }
        func month(_ w: Symbol.Width = .abbreviated) -> FormatStyle { var s = self; s.__month = w.__w; return s }
        func day(_ w: Symbol.Width = .defaultDigits) -> FormatStyle { var s = self; s.__day = w.__w; return s }
        func weekday(_ w: Symbol.Width = .abbreviated) -> FormatStyle { var s = self; s.__weekday = w.__w; return s }
        func hour() -> FormatStyle { var s = self; s.__hour = true; return s }
        func minute() -> FormatStyle { var s = self; s.__minute = true; return s }
        func second() -> FormatStyle { var s = self; s.__second = true; return s }
        func format(_ value: Date) -> String {
            var style = self
            let nothing = __year == .none && __month == .none && __day == .none && __weekday == .none
            if nothing && !__hour && !__minute && !__second {
                style.__set(.numeric, .shortened)
            }
            return style.__text(value)
        }
        func __text(_ value: Date) -> String {
            let named = __month == .abbreviated || __month == .wide
            var parts: [String] = []
            if __month != .none {
                parts.append(__month == .wide ? "MMMM" : __month == .abbreviated ? "MMM" : __month == .twoDigits ? "MM" : "M")
            }
            if __day != .none {
                parts.append(__day == .twoDigits ? "dd" : "d")
            }
            var date = parts.joined(separator: named ? " " : "/")
            if __year != .none {
                date += date.isEmpty ? "y" : named && __day != .none ? ", y" : named ? " y" : "/y"
            }
            if __weekday != .none {
                date = (__weekday == .wide ? "EEEE" : "EEE") + (date.isEmpty ? "" : ", ") + date
            }
            var time = __hour ? "h" : ""
            if __minute {
                time += time.isEmpty ? "m" : ":mm"
            }
            if __second {
                time += time.isEmpty ? "s" : ":ss"
            }
            if __hour {
                time += "\u{202F}a"
            }
            if __time == .complete {
                time += " z"
            }
            let f = DateFormatter()
            f.locale = Locale(identifier: "en_US_POSIX")
            f.timeZone = timeZone
            let join = date.isEmpty || time.isEmpty ? "" : named ? " 'at' " : ", "
            f.dateFormat = date + join + time
            return f.string(from: value)
        }
    }
    func formatted() -> String { return FormatStyle().format(self) }
    func formatted(date: FormatStyle.DateStyle, time: FormatStyle.TimeStyle) -> String {
        return FormatStyle(date: date, time: time).format(self)
    }
    func formatted(_ style: FormatStyle) -> String { return style.format(self) }
    func formatted(_ style: ISO8601FormatStyle) -> String { return style.format(self) }
}
extension Date {
    init(_ value: String, strategy: ISO8601FormatStyle) throws {
        self = try strategy.parse(value)
    }
}
extension Date.ISO8601FormatStyle {
    func parse(_ value: String) throws -> Date {
        let f = ISO8601DateFormatter()
        if __fraction {
            f.formatOptions.insert(.withFractionalSeconds)
        }
        guard let d = f.date(from: value) else {
            throw __FoundationError(path: value)
        }
        return d
    }
}
