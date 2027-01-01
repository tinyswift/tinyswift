// Foundation's `formatted()` of a `Date`, as in American English.
extension Date {
    struct ISO8601FormatStyle: Sendable {
        static var iso8601: ISO8601FormatStyle { return ISO8601FormatStyle() }
        func format(_ value: Date) -> String { return ISO8601DateFormatter().string(from: value) }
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
