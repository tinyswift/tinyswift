// Foundation's calendar, time zones and formatters of dates, for programs
// that name one (`DATE_NAMES` in more.rs, `dateNames` in the port).

// Days from 1970-01-01 to a civil date, and back (Howard Hinnant's
// algorithms).
func __tsDaysFrom(_ year: Int, _ month: Int, _ day: Int) -> Int {
    let y = month <= 2 ? year - 1 : year
    let era = (y >= 0 ? y : y - 399) / 400
    let yoe = y - era * 400
    let doy = (153 * (month > 2 ? month - 3 : month + 9) + 2) / 5 + day - 1
    return era * 146097 + yoe * 365 + yoe / 4 - yoe / 100 + doy - 719468
}
func __tsCivil(_ days: Int) -> (Int, Int, Int) {
    let z = days + 719468
    let era = (z >= 0 ? z : z - 146096) / 146097
    let doe = z - era * 146097
    let yoe = (doe - doe / 1460 + doe / 36524 - doe / 146096) / 365
    let doy = doe - (365 * yoe + yoe / 4 - yoe / 100)
    let mp = (5 * doy + 2) / 153
    let month = mp < 10 ? mp + 3 : mp - 9
    return (yoe + era * 400 + (month <= 2 ? 1 : 0), month, doy - (153 * mp + 2) / 5 + 1)
}
func __tsFloorDiv(_ a: Int, _ b: Int) -> Int {
    return a >= 0 ? a / b : -((b - 1 - a) / b)
}
func __tsDaysIn(_ year: Int, _ month: Int) -> Int {
    let next = month == 12 ? (year + 1, 1) : (year, month + 1)
    return __tsDaysFrom(next.0, next.1, 1) - __tsDaysFrom(year, month, 1)
}
// `n` in decimal, with at least `width` digits.
func __tsPadded(_ n: Int, _ width: Int) -> String {
    let digits = String(n < 0 ? -n : n)
    let zeros = String(repeating: "0", count: max(0, width - digits.count))
    return (n < 0 ? "-" : "") + zeros + digits
}

// When the clocks of a place change: from each second on, how far they are
// ahead of UTC, whether it is summer time, and what it is called.
struct __Zone: Sendable {
    var starts: [Int] = []
    var kinds: [Int] = []
    var offsets: [Int] = [0]
    var summer: [Bool] = [false]
    var names: [String] = ["GMT"]
    // The rule after the last change, such as `CET-1CEST,M3.5.0,M10.5.0/3`.
    var rule = ""

    init(offset: Int, name: String) {
        offsets = [offset]
        names = [name]
    }
    // The contents of a file of the zone database.
    init?(_ file: String) {
        let b = Array(file.utf8)
        func number(_ at: Int, _ size: Int) -> Int {
            var n = b[at] > 127 ? -1 : 0
            for i in at..<at + size {
                n = n << 8 | Int(b[i])
            }
            return n
        }
        if b.count < 44 || b[0] != 84 || b[1] != 90 || b[2] != 105 || b[3] != 102 {
            return nil
        }
        // The first part has times of 32 bits, and the second of 64.
        let first = 44 + number(32, 4) * 5 + number(36, 4) * 6 + number(40, 4) + number(28, 4) * 8 + number(24, 4) + number(20, 4)
        let at = b[4] == 0 ? 0 : first
        let size = b[4] == 0 ? 4 : 8
        if b.count < at + 44 {
            return nil
        }
        let (times, types, letters) = (number(at + 32, 4), number(at + 36, 4), number(at + 40, 4))
        var p = at + 44
        for i in 0..<times {
            starts.append(number(p + i * size, size))
            kinds.append(Int(b[p + times * size + i]))
        }
        p += times * (size + 1)
        let text = p + types * 6
        offsets = []
        summer = []
        names = []
        for i in 0..<types {
            offsets.append(number(p + i * 6, 4))
            summer.append(b[p + i * 6 + 4] != 0)
            var name: [UInt8] = []
            var c = text + Int(b[p + i * 6 + 5])
            while b[c] != 0 {
                name.append(b[c])
                c += 1
            }
            names.append(String(decoding: name, as: UTF8.self))
        }
        if size == 8 {
            var c = text + letters + number(at + 28, 4) * 12 + number(at + 24, 4) + number(at + 20, 4) + 1
            var all: [UInt8] = []
            while c < b.count && b[c] != 10 {
                all.append(b[c])
                c += 1
            }
            rule = String(decoding: all, as: UTF8.self)
        }
    }
    // What holds at `time`, in seconds since 1970.
    func at(_ time: Int) -> (offset: Int, summer: Bool, name: String) {
        if starts.isEmpty || time < starts[0] {
            var k = 0
            while k < summer.count - 1 && summer[k] {
                k += 1
            }
            return rule.contains(",") && starts.isEmpty ? after(time) : (offsets[k], summer[k], names[k])
        }
        if time >= starts[starts.count - 1] && !rule.isEmpty {
            return after(time)
        }
        var low = 0
        var high = starts.count
        while high - low > 1 {
            let middle = (low + high) / 2
            if starts[middle] <= time {
                low = middle
            } else {
                high = middle
            }
        }
        let k = kinds[low]
        return (offsets[k], summer[k], names[k])
    }
    // What the rule says.
    func after(_ time: Int) -> (offset: Int, summer: Bool, name: String) {
        let b = Array(rule.utf8)
        var p = 0
        func name() -> String {
            var out: [UInt8] = []
            if p < b.count && b[p] == 60 {
                p += 1
                while b[p] != 62 {
                    out.append(b[p])
                    p += 1
                }
                p += 1
            } else {
                while p < b.count && b[p] >= 65 {
                    out.append(b[p])
                    p += 1
                }
            }
            return String(decoding: out, as: UTF8.self)
        }
        func number() -> Int {
            var n = 0
            while p < b.count && b[p] >= 48 && b[p] <= 57 {
                n = n * 10 + Int(b[p]) - 48
                p += 1
            }
            return n
        }
        func clock() -> Int {
            var sign = 1
            if p < b.count && (b[p] == 45 || b[p] == 43) {
                sign = b[p] == 45 ? -1 : 1
                p += 1
            }
            var n = number() * 3600
            var unit = 60
            while p < b.count && b[p] == 58 {
                p += 1
                n += number() * unit
                unit = 1
            }
            return sign * n
        }
        // The second at which a rule such as `M3.5.0/2` changes the clocks.
        func change(_ year: Int) -> Int {
            p += 1
            var day = 0
            if p < b.count && b[p] == 77 {
                p += 1
                let month = number()
                p += 1
                let week = number()
                p += 1
                let weekday = number()
                let start = __tsDaysFrom(year, month, 1)
                var n = (weekday - (start + 4) % 7 + 7) % 7 + (week - 1) * 7
                while n >= __tsDaysIn(year, month) {
                    n -= 7
                }
                day = start + n
            } else {
                let julian = p < b.count && b[p] == 74
                if julian {
                    p += 1
                }
                let n = number()
                let leap = __tsDaysIn(year, 2) == 29
                day = __tsDaysFrom(year, 1, 1) + (julian ? n - 1 + (leap && n > 59 ? 1 : 0) : n)
            }
            var seconds = 7200
            if p < b.count && b[p] == 47 {
                p += 1
                seconds = clock()
            }
            return day * 86400 + seconds
        }
        let standard = name()
        let offset = -clock()
        if p >= b.count {
            return (offset, false, standard)
        }
        let other = name()
        var ahead = offset + 3600
        if p < b.count && b[p] != 44 {
            ahead = -clock()
        }
        let year = __tsCivil(__tsFloorDiv(time + offset, 86400)).0
        let start = change(year) - offset
        let end = change(year) - ahead
        let summer = start < end ? time >= start && time < end : time >= start || time < end
        return summer ? (ahead, true, other) : (offset, false, standard)
    }
}

struct TimeZone: Hashable, CustomStringConvertible, Sendable {
    let identifier: String
    let __zone: __Zone
    init(__name: String, _ zone: __Zone) {
        identifier = __name
        __zone = zone
    }
    init?(identifier: String) {
        if identifier == "GMT" || identifier == "UTC" {
            self.init(__name: "GMT", __Zone(offset: 0, name: "GMT"))
            return
        }
        if identifier.isEmpty || identifier.hasPrefix("/") || identifier.contains("..") {
            return nil
        }
        guard let file = __tsReadFile("/usr/share/zoneinfo/" + identifier), let zone = __Zone(file) else {
            return nil
        }
        self.init(__name: identifier, zone)
    }
    init?(secondsFromGMT seconds: Int) {
        if seconds < -64800 || seconds > 64800 {
            return nil
        }
        let minutes = (seconds < 0 ? -seconds : seconds) / 60
        let name = minutes == 0 ? "GMT" : "GMT\(seconds < 0 ? "-" : "+")\(__tsTwoDigits(minutes / 60))\(__tsTwoDigits(minutes % 60))"
        self.init(__name: name, __Zone(offset: seconds, name: name))
    }
    init?(abbreviation: String) {
        if abbreviation != "GMT" && abbreviation != "UTC" {
            return nil
        }
        self.init(identifier: "GMT")
    }
    static var gmt: TimeZone {
        return TimeZone(__name: "GMT", __Zone(offset: 0, name: "GMT"))
    }
    static var current: TimeZone {
        if let file = __tsReadFile("/etc/localtime"), let zone = __Zone(file) {
            return TimeZone(__name: zone.starts.isEmpty && zone.offsets[0] == 0 ? "GMT" : "Current", zone)
        }
        return gmt
    }
    static var autoupdatingCurrent: TimeZone {
        return current
    }
    func secondsFromGMT(for date: Date = Date()) -> Int {
        return __zone.at(date.__seconds).offset
    }
    func isDaylightSavingTime(for date: Date = Date()) -> Bool {
        return __zone.at(date.__seconds).summer
    }
    func abbreviation(for date: Date = Date()) -> String? {
        let name = __zone.at(date.__seconds).name
        return name == "UTC" ? "GMT" : name
    }
    // The offset where the clocks show `local`, in seconds.
    func __offset(local: Int) -> Int {
        let before = __zone.at(local - __zone.at(local - 86400).offset).offset
        let later = __zone.at(local - __zone.at(local + 86400).offset).offset
        if before == later {
            return before
        }
        // Clocks show some times twice, of which the first counts, and skip
        // others.
        return max(before, later) == __zone.at(local - 86400).offset ? max(before, later) : before
    }
    var description: String {
        return "\(identifier) (fixed (equal to current))"
    }
    static func == (a: TimeZone, b: TimeZone) -> Bool {
        return a.identifier == b.identifier
    }
    func hash(into hasher: inout Hasher) {
        hasher.combine(identifier)
    }
}
extension Date {
    // Whole seconds since 1970, rounded down.
    var __seconds: Int {
        return Int(timeIntervalSince1970.rounded(.down))
    }
}

struct Locale: Hashable, Sendable {
    let identifier: String
    init(identifier: String) {
        self.identifier = identifier
    }
    static var current: Locale {
        return Locale(identifier: "en_US")
    }
}

struct DateComponents: Hashable, Sendable, CustomStringConvertible {
    var calendar: Calendar?
    var timeZone: TimeZone?
    var era: Int?
    var year: Int?
    var month: Int?
    var day: Int?
    var hour: Int?
    var minute: Int?
    var second: Int?
    var nanosecond: Int?
    var weekday: Int?
    var weekdayOrdinal: Int?
    var quarter: Int?
    var weekOfMonth: Int?
    var weekOfYear: Int?
    var dayOfYear: Int?
    var yearForWeekOfYear: Int?
    var isLeapMonth: Bool?
    init(
        calendar: Calendar? = nil, timeZone: TimeZone? = nil, era: Int? = nil, year: Int? = nil, month: Int? = nil,
        day: Int? = nil, hour: Int? = nil, minute: Int? = nil, second: Int? = nil, nanosecond: Int? = nil,
        weekday: Int? = nil, weekdayOrdinal: Int? = nil, quarter: Int? = nil, weekOfMonth: Int? = nil,
        weekOfYear: Int? = nil, yearForWeekOfYear: Int? = nil
    ) {
        self.calendar = calendar
        self.timeZone = timeZone
        self.era = era
        self.year = year
        self.month = month
        self.day = day
        self.hour = hour
        self.minute = minute
        self.second = second
        self.nanosecond = nanosecond
        self.weekday = weekday
        self.weekdayOrdinal = weekdayOrdinal
        self.quarter = quarter
        self.weekOfMonth = weekOfMonth
        self.weekOfYear = weekOfYear
        self.yearForWeekOfYear = yearForWeekOfYear
    }
    var description: String {
        var out = ""
        if let c = calendar {
            out += "calendar: \(c.identifier) "
        }
        if let zone = timeZone {
            out += "timeZone: \(zone) "
        }
        let all: [(String, Int?)] = [
            ("era", era), ("year", year), ("month", month), ("day", day), ("hour", hour), ("minute", minute),
            ("second", second), ("nanosecond", nanosecond), ("weekday", weekday), ("weekdayOrdinal", weekdayOrdinal),
            ("quarter", quarter), ("weekOfMonth", weekOfMonth), ("weekOfYear", weekOfYear), ("dayOfYear", dayOfYear),
            ("yearForWeekOfYear", yearForWeekOfYear),
        ]
        for (name, value) in all {
            if let n = value {
                out += "\(name): \(n) "
            }
        }
        if let leap = isLeapMonth {
            out += "isLeapMonth: \(leap) "
        }
        return out
    }
    var date: Date? {
        guard let c = calendar else {
            return nil
        }
        return c.date(from: self)
    }
    func value(for component: Calendar.Component) -> Int? {
        switch component {
        case .era: return era
        case .year: return year
        case .month: return month
        case .day: return day
        case .hour: return hour
        case .minute: return minute
        case .second: return second
        case .nanosecond: return nanosecond
        case .weekday: return weekday
        case .weekdayOrdinal: return weekdayOrdinal
        case .quarter: return quarter
        case .weekOfMonth: return weekOfMonth
        case .weekOfYear: return weekOfYear
        case .dayOfYear: return dayOfYear
        case .yearForWeekOfYear: return yearForWeekOfYear
        }
    }
    mutating func setValue(_ value: Int?, for component: Calendar.Component) {
        switch component {
        case .era: era = value
        case .year: year = value
        case .month: month = value
        case .day: day = value
        case .hour: hour = value
        case .minute: minute = value
        case .second: second = value
        case .nanosecond: nanosecond = value
        case .weekday: weekday = value
        case .weekdayOrdinal: weekdayOrdinal = value
        case .quarter: quarter = value
        case .weekOfMonth: weekOfMonth = value
        case .weekOfYear: weekOfYear = value
        case .dayOfYear: dayOfYear = value
        case .yearForWeekOfYear: yearForWeekOfYear = value
        }
    }
}

// The region of a locale, or the one where its language comes from.
func __tsRegion(_ locale: String) -> String? {
    let parts = locale.replacingOccurrences(of: "-", with: "_").split(separator: "_").map { String($0) }
    for p in parts.dropFirst() where p.count == 2 {
        return p.uppercased()
    }
    let homes = ["en": "US", "ja": "JP", "ko": "KR", "zh": "CN", "sv": "SE", "da": "DK", "cs": "CZ", "el": "GR"]
    return parts.first.flatMap { $0.count == 2 ? homes[$0] ?? $0.uppercased() : nil }
}
struct Calendar: Hashable, Sendable {
    enum Identifier: Sendable {
        case gregorian, iso8601
    }
    enum Component: Hashable, Sendable {
        case era, year, month, day, hour, minute, second, nanosecond, weekday, weekdayOrdinal, quarter, weekOfMonth,
            weekOfYear, dayOfYear, yearForWeekOfYear
    }
    let identifier: Calendar.Identifier
    var timeZone = TimeZone.current
    var firstWeekday: Int
    var minimumDaysInFirstWeek: Int
    // Its region says when weeks start.
    var locale: Locale? {
        didSet {
            if identifier == .gregorian, let region = locale.flatMap({ __tsRegion($0.identifier) }) {
                let sunday = "US CA MX BR CO PE VE JP KR TW HK SG IN IL ZA PH TH ID PK KE SA "
                let four = "AT BE BG CH CZ DE DK ES FI FR GB GR HU IE IS IT LI LT LU MC NL NO PL PT RU SE SK "
                firstWeekday = sunday.contains(region + " ") ? 1 : 2
                minimumDaysInFirstWeek = four.contains(region + " ") ? 4 : 1
            }
        }
    }
    init(identifier: Calendar.Identifier) {
        self.identifier = identifier
        firstWeekday = identifier == .iso8601 ? 2 : 1
        minimumDaysInFirstWeek = identifier == .iso8601 ? 4 : 1
    }
    static var current: Calendar {
        return Calendar(identifier: .gregorian)
    }
    static var autoupdatingCurrent: Calendar {
        return current
    }
    // Seconds since 1970 that the clocks show at `date`.
    func __local(_ date: Date) -> Int {
        return date.__seconds + timeZone.secondsFromGMT(for: date)
    }
    // The date at which they show `local` seconds, and `part` of one more.
    func __date(_ local: Int, _ part: Double = 0) -> Date {
        return Date(timeIntervalSince1970: Double(local - timeZone.__offset(local: local)) + part)
    }
    // The first day of the first week of `year`, in days since 1970.
    func __firstWeek(_ year: Int) -> Int {
        let start = __tsDaysFrom(year, 1, 1)
        let ahead = (__weekday(start) - firstWeekday + 7) % 7
        return 7 - ahead >= minimumDaysInFirstWeek ? start - ahead : start - ahead + 7
    }
    func __weekday(_ days: Int) -> Int {
        return ((days + 4) % 7 + 7) % 7 + 1
    }
    func component(_ component: Calendar.Component, from date: Date) -> Int {
        return dateComponents([component], from: date).value(for: component)!
    }
    func dateComponents(_ components: Set<Calendar.Component>, from date: Date) -> DateComponents {
        let local = __local(date)
        let days = __tsFloorDiv(local, 86400)
        let rest = local - days * 86400
        let (year, month, day) = __tsCivil(days)
        var weekYear = year
        if days < __firstWeek(year) {
            weekYear -= 1
        } else if days >= __firstWeek(year + 1) {
            weekYear += 1
        }
        var all = DateComponents()
        for c in components {
            switch c {
            case .era: all.era = year > 0 ? 1 : 0
            case .year: all.year = year > 0 ? year : 1 - year
            case .month:
                all.month = month
                all.isLeapMonth = false
            case .day: all.day = day
            case .hour: all.hour = rest / 3600
            case .minute: all.minute = rest / 60 % 60
            case .second: all.second = rest % 60
            case .nanosecond:
                let part = date.timeIntervalSinceReferenceDate - date.timeIntervalSinceReferenceDate.rounded(.down)
                all.nanosecond = Int(part * 1_000_000_000)
            case .weekday: all.weekday = __weekday(days)
            case .weekdayOrdinal: all.weekdayOrdinal = (day - 1) / 7 + 1
            case .quarter: all.quarter = (month - 1) / 3 + 1
            case .weekOfMonth:
                let ahead = (__weekday(days - day + 1) - firstWeekday + 7) % 7
                all.weekOfMonth = (day + ahead - 1) / 7 + (7 - ahead >= minimumDaysInFirstWeek ? 1 : 0)
            case .dayOfYear: all.dayOfYear = days - __tsDaysFrom(year, 1, 1) + 1
            case .weekOfYear: all.weekOfYear = (days - __firstWeek(weekYear)) / 7 + 1
            case .yearForWeekOfYear: all.yearForWeekOfYear = weekYear
            }
        }
        return all
    }
    func dateComponents(in zone: TimeZone, from date: Date) -> DateComponents {
        var c = self
        c.timeZone = zone
        var all = c.dateComponents(
            [
                    .era, .year, .month, .day, .hour, .minute, .second, .nanosecond, .weekday, .weekdayOrdinal, .quarter,
                    .weekOfMonth, .weekOfYear, .dayOfYear, .yearForWeekOfYear,
            ],
            from: date)
        all.calendar = c
        all.timeZone = zone
        return all
    }
    func date(from components: DateComponents) -> Date? {
        var c = self
        if let zone = components.timeZone {
            c.timeZone = zone
        }
        var days = 0
        if let week = components.weekOfYear, let year = components.yearForWeekOfYear {
            let weekday = components.weekday ?? firstWeekday
            days = __firstWeek(year) + (week - 1) * 7 + (weekday - firstWeekday + 7) % 7
        } else {
            let months = (components.month ?? 1) - 1
            let year = (components.year ?? 1) + __tsFloorDiv(months, 12)
            days = __tsDaysFrom(year, months - __tsFloorDiv(months, 12) * 12 + 1, 1) + (components.day ?? 1) - 1
        }
        let clock = (components.hour ?? 0) * 3600 + (components.minute ?? 0) * 60 + (components.second ?? 0)
        return c.__date(days * 86400 + clock, Double(components.nanosecond ?? 0) / 1_000_000_000)
    }
    func date(byAdding component: Calendar.Component, value: Int, to date: Date, wrappingComponents: Bool = false) -> Date? {
        if component == .hour || component == .minute || component == .second || component == .nanosecond {
            let unit = component == .hour ? 3600.0 : component == .minute ? 60.0 : component == .second ? 1.0 : 1e-9
            return date + Double(value) * unit
        }
        let part = date.timeIntervalSince1970 - Double(date.__seconds)
        let local = __local(date)
        var days = __tsFloorDiv(local, 86400)
        let rest = local - days * 86400
        switch component {
        case .day, .weekday, .dayOfYear:
            days += value
        case .weekOfYear, .weekOfMonth, .weekdayOrdinal:
            days += value * 7
        case .quarter:
            // (As in Foundation.)
            return date
        case .month, .year, .yearForWeekOfYear:
            let (year, month, day) = __tsCivil(days)
            let months = year * 12 + month - 1 + (component == .month ? value : value * 12)
            let y = __tsFloorDiv(months, 12)
            let m = months - y * 12 + 1
            days = __tsDaysFrom(y, m, min(day, __tsDaysIn(y, m)))
        default:
            return nil
        }
        return __date(days * 86400 + rest, part)
    }
    func date(byAdding components: DateComponents, to date: Date, wrappingComponents: Bool = false) -> Date? {
        let units: [Calendar.Component] = [.year, .month, .weekOfYear, .day, .hour, .minute, .second, .nanosecond]
        var result = date
        for unit in units {
            if let n = components.value(for: unit), n != 0 {
                guard let next = self.date(byAdding: unit, value: n, to: result) else {
                    return nil
                }
                result = next
            }
        }
        return result
    }
    func dateComponents(_ components: Set<Calendar.Component>, from start: Date, to end: Date) -> DateComponents {
        let units: [(Calendar.Component, Double)] = [
            (.year, 31_556_952), (.month, 2_629_746), (.weekOfYear, 604_800), (.day, 86400), (.hour, 3600), (.minute, 60),
            (.second, 1),
        ]
        let sign = start <= end ? 1 : -1
        var all = DateComponents()
        var from = start
        for (unit, seconds) in units where components.contains(unit) {
            // About as many as fit, and then exactly.
            var n = max(0, Int((end.timeIntervalSince(from) * Double(sign) / seconds).rounded(.down)) - 2)
            func reaches(_ n: Int) -> Bool {
                let d = date(byAdding: unit, value: n * sign, to: from)!
                return sign > 0 ? d <= end : d >= end
            }
            while n > 0 && !reaches(n) {
                n -= 1
            }
            while reaches(n + 1) {
                n += 1
            }
            all.setValue(n * sign, for: unit)
            from = date(byAdding: unit, value: n * sign, to: from)!
        }
        if components.contains(.nanosecond) {
            all.nanosecond = Int((end.timeIntervalSince(from) * 1_000_000_000).rounded())
        }
        return all
    }
    func startOfDay(for date: Date) -> Date {
        return __date(__tsFloorDiv(__local(date), 86400) * 86400)
    }
    func isDate(_ a: Date, inSameDayAs b: Date) -> Bool {
        return __tsFloorDiv(__local(a), 86400) == __tsFloorDiv(__local(b), 86400)
    }
    func isDateInToday(_ date: Date) -> Bool {
        return isDate(date, inSameDayAs: Date())
    }
    func isDateInYesterday(_ date: Date) -> Bool {
        return isDate(date + 86400, inSameDayAs: Date())
    }
    func isDateInTomorrow(_ date: Date) -> Bool {
        return isDate(date - 86400, inSameDayAs: Date())
    }
    func isDateInWeekend(_ date: Date) -> Bool {
        let day = component(.weekday, from: date)
        return day == 1 || day == 7
    }
    func date(bySettingHour hour: Int, minute: Int, second: Int, of date: Date) -> Date? {
        if hour < 0 || hour > 23 || minute < 0 || minute > 59 || second < 0 || second > 59 {
            return nil
        }
        return __date(__tsFloorDiv(__local(date), 86400) * 86400 + hour * 3600 + minute * 60 + second)
    }
    func range(of smaller: Calendar.Component, in larger: Calendar.Component, for date: Date) -> Range<Int>? {
        let (year, month, _) = __tsCivil(__tsFloorDiv(__local(date), 86400))
        if smaller == .day && larger == .month {
            return 1..<__tsDaysIn(year, month) + 1
        }
        if smaller == .month && larger == .year {
            return 1..<13
        }
        if smaller == .hour && larger == .day {
            return 0..<24
        }
        return nil
    }
    func compare(_ a: Date, to b: Date, toGranularity unit: Calendar.Component) -> ComparisonResult {
        let units: [Calendar.Component] = [.year, .month, .day, .hour, .minute, .second]
        for u in units {
            let (x, y) = (component(u, from: a), component(u, from: b))
            if x != y {
                return x < y ? .orderedAscending : .orderedDescending
            }
            if u == unit {
                break
            }
        }
        return .orderedSame
    }
    func isDate(_ a: Date, equalTo b: Date, toGranularity unit: Calendar.Component) -> Bool {
        return compare(a, to: b, toGranularity: unit) == .orderedSame
    }
    var monthSymbols: [String] {
        return [
            "January", "February", "March", "April", "May", "June", "July", "August", "September", "October", "November",
            "December",
        ]
    }
    var shortMonthSymbols: [String] {
        return monthSymbols.map { String($0.prefix(3)) }
    }
    var weekdaySymbols: [String] {
        return ["Sunday", "Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday"]
    }
    var shortWeekdaySymbols: [String] {
        return weekdaySymbols.map { String($0.prefix(3)) }
    }
}

class DateFormatter {
    enum Style: RawRepresentable, Sendable {
        case none, short, medium, long, full
        typealias RawValue = UInt

        var rawValue: UInt {
            switch self {
            case .none: return 0
            case .short: return 1
            case .medium: return 2
            case .long: return 3
            case .full: return 4
            }
        }

        init?(rawValue: UInt) {
            switch rawValue {
            case 0: self = .none
            case 1: self = .short
            case 2: self = .medium
            case 3: self = .long
            case 4: self = .full
            default: return nil
            }
        }
    }

    var __format: String? = nil
    var dateFormat: String! {
        get { return __format ?? __styled }
        set { __format = newValue }
    }
    var dateStyle = Style.none {
        didSet { __format = nil }
    }
    var timeStyle = Style.none {
        didSet { __format = nil }
    }
    // (As in American English.)
    var __styled: String {
        let date = ["", "M/d/yy", "MMM d, y", "MMMM d, y", "EEEE, MMMM d, y"][Int(dateStyle.rawValue)]
        let time = ["", "h:mm\u{202f}a", "h:mm:ss\u{202f}a", "h:mm:ss\u{202f}a z", "h:mm:ss\u{202f}a zzzz"][
            Int(timeStyle.rawValue)]
        if date.isEmpty || time.isEmpty {
            return date + time
        }
        return date + (dateStyle == .long || dateStyle == .full ? " 'at' " : ", ") + time
    }
    class func localizedString(from date: Date, dateStyle: Style, timeStyle: Style) -> String {
        let f = DateFormatter()
        f.dateStyle = dateStyle
        f.timeStyle = timeStyle
        return f.string(from: date)
    }
    var timeZone: TimeZone! = TimeZone.current
    var locale: Locale! = Locale(identifier: "en_US")
    var calendar: Calendar! = Calendar(identifier: .gregorian)
    var isLenient = false
    init() {}
    // The parts of `dateFormat`: a letter and how often it comes, or text.
    func __parts() -> [(Character, Int, String)] {
        var out: [(Character, Int, String)] = []
        let all = Array(dateFormat!)
        var i = 0
        while i < all.count {
            let c = all[i]
            if c == "'" {
                var text = ""
                i += 1
                if i < all.count && all[i] == "'" {
                    text = "'"
                } else {
                    while i < all.count && (all[i] != "'" || (i + 1 < all.count && all[i + 1] == "'")) {
                        if all[i] == "'" {
                            i += 1
                        }
                        text.append(all[i])
                        i += 1
                    }
                }
                i += 1
                out.append((" ", 0, text))
            } else if c.isLetter && c.isASCII {
                var n = 0
                while i < all.count && all[i] == c {
                    n += 1
                    i += 1
                }
                out.append((c, n, ""))
            } else {
                out.append((" ", 0, String(c)))
                i += 1
            }
        }
        return out
    }
    func string(from date: Date) -> String {
        var c = calendar!
        c.timeZone = timeZone!
        let d = c.dateComponents(in: timeZone!, from: date)
        let offset = timeZone!.secondsFromGMT(for: date)
        let hour = d.hour!
        var out = ""
        for (letter, n, text) in __parts() {
            switch letter {
            case " ": out += text
            case "y", "u": out += n == 2 ? __tsTwoDigits(d.year! % 100) : __tsPadded(d.year!, n)
            case "Y": out += n == 2 ? __tsTwoDigits(d.yearForWeekOfYear! % 100) : __tsPadded(d.yearForWeekOfYear!, n)
            case "M", "L":
                let name = c.monthSymbols[d.month! - 1]
                out += n < 3 ? __tsPadded(d.month!, n) : n == 3 ? String(name.prefix(3)) : n == 4 ? name : String(name.prefix(1))
            case "d": out += __tsPadded(d.day!, n)
            case "E":
                let name = c.weekdaySymbols[d.weekday! - 1]
                out += n < 4 ? String(name.prefix(3)) : n == 4 ? name : String(name.prefix(n == 5 ? 1 : 2))
            case "H": out += __tsPadded(hour, n)
            case "k": out += __tsPadded(hour == 0 ? 24 : hour, n)
            case "h": out += __tsPadded(hour % 12 == 0 ? 12 : hour % 12, n)
            case "K": out += __tsPadded(hour % 12, n)
            case "m": out += __tsPadded(d.minute!, n)
            case "s": out += __tsPadded(d.second!, n)
            case "S":
                let digits = __tsPadded(d.nanosecond! / 1_000_000, 3) + "000000"
                out += String(digits.prefix(n))
            case "a": out += hour < 12 ? "AM" : "PM"
            case "w": out += __tsPadded(d.weekOfYear!, n)
            case "Q", "q": out += __tsPadded((d.month! + 2) / 3, n)
            case "Z", "X", "x": out += __offset(letter, n, offset)
            case "z":
                let short = timeZone!.abbreviation(for: date)!
                out += n == 4 && short == "GMT" ? "Greenwich Mean Time" : short
            default: fatalError("DateFormatter: '\(letter)' in 'dateFormat' is not supported yet")
            }
        }
        return out
    }
    func __offset(_ letter: Character, _ n: Int, _ offset: Int) -> String {
        if offset == 0 && (letter == "X" || (letter == "Z" && n == 5)) {
            return "Z"
        }
        let minutes = (offset < 0 ? -offset : offset) / 60
        let sign = offset < 0 ? "-" : "+"
        let (h, m) = (__tsTwoDigits(minutes / 60), __tsTwoDigits(minutes % 60))
        if letter == "Z" && n == 4 {
            return offset == 0 ? "GMT" : "GMT\(sign)\(h):\(m)"
        }
        if letter != "Z" && n == 1 && minutes % 60 == 0 {
            return sign + h
        }
        return n == 5 || (letter != "Z" && n == 3) ? "\(sign)\(h):\(m)" : sign + h + m
    }
    func date(from string: String) -> Date? {
        let all = Array(string)
        var p = 0
        var c = calendar!
        c.timeZone = timeZone!
        var d = DateComponents(year: 2000)
        var afternoon: Bool? = nil
        var offset: Int? = nil
        func number(_ most: Int) -> Int? {
            var n = 0
            let start = p
            while p < all.count, p - start < most, let digit = all[p].wholeNumberValue, all[p].isASCII {
                n = n * 10 + digit
                p += 1
            }
            return p == start ? nil : n
        }
        // The first of `names` that the text goes on with.
        func name(_ names: [String]) -> Int? {
            for (k, name) in names.enumerated() {
                let letters = Array(name.lowercased())
                if p + letters.count <= all.count && Array(String(all[p..<p + letters.count]).lowercased()) == letters {
                    p += letters.count
                    return k
                }
            }
            return nil
        }
        let parts = __parts()
        for (k, (letter, n, text)) in parts.enumerated() {
            // Digits that belong to the next number: `yyyyMMdd`.
            let packed = k + 1 < parts.count && parts[k + 1].1 > 0
            let most = packed ? n : 9
            var value: Int? = 0
            switch letter {
            case " ":
                for x in text {
                    if p >= all.count || all[p] != x {
                        return nil
                    }
                    p += 1
                }
            case "y", "u":
                let start = p
                value = number(most)
                if n == 2, p - start == 2, let y = value {
                    value = y + (y < 50 ? 2000 : 1900)
                }
                d.year = value
            case "M", "L":
                if n < 3 {
                    value = number(most)
                } else {
                    let found = name(c.monthSymbols) ?? name(c.shortMonthSymbols)
                    value = found.map { $0 + 1 }
                }
                d.month = value
                if let m = value, m < 1 || m > 12 {
                    return nil
                }
            case "d":
                value = number(most)
                d.day = value
            case "E": value = name(c.weekdaySymbols) ?? name(c.shortWeekdaySymbols)
            case "H", "h", "k", "K":
                value = number(most)
                d.hour = value
                if let h = value, h > (letter == "H" || letter == "k" ? 23 : 12) {
                    return nil
                }
            case "m":
                value = number(most)
                d.minute = value
                if let m = value, m > 59 {
                    return nil
                }
            case "s":
                value = number(most)
                d.second = value
                if let s = value, s > 59 {
                    return nil
                }
            case "S":
                let start = p
                value = number(9)
                var part = value ?? 0
                for _ in 0..<max(0, 9 - (p - start)) {
                    part *= 10
                }
                d.nanosecond = part
            case "a":
                value = name(["AM", "PM"])
                afternoon = value == 1
            case "Z", "X", "x", "z":
                if name(["GMT", "UTC", "Z"]) != nil && (p >= all.count || (all[p] != "+" && all[p] != "-")) {
                    offset = 0
                } else if p < all.count && (all[p] == "+" || all[p] == "-") {
                    let sign = all[p] == "+" ? 60 : -60
                    p += 1
                    guard let h = number(2) else {
                        return nil
                    }
                    if p < all.count && all[p] == ":" {
                        p += 1
                    }
                    offset = (h * 60 + (number(2) ?? 0)) * sign
                } else {
                    value = nil
                }
            default: fatalError("DateFormatter: '\(letter)' in 'dateFormat' is not supported yet")
            }
            if value == nil {
                return nil
            }
        }
        if p < all.count {
            return nil
        }
        if let later = afternoon, let h = d.hour {
            d.hour = h % 12 + (later ? 12 : 0)
        }
        if let day = d.day, day < 1 || day > __tsDaysIn(d.year!, d.month ?? 1) {
            return nil
        }
        if let o = offset {
            d.timeZone = TimeZone(secondsFromGMT: o)
        }
        return c.date(from: d)
    }
}
