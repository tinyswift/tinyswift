// Searches for the dates that match components.
extension Calendar {
    enum MatchingPolicy: Hashable, Sendable {
        case nextTime, nextTimePreservingSmallerComponents, previousTimePreservingSmallerComponents, strict
    }
    enum RepeatedTimePolicy: Hashable, Sendable {
        case first, last
    }
    enum SearchDirection: Hashable, Sendable {
        case forward, backward
    }
    // Whether the day that starts at `day` is one of those asked for.
    func __matches(_ day: Date, _ c: DateComponents) -> Bool {
        let all: [(Calendar.Component, Int?)] = [
            (.era, c.era), (.year, c.year), (.month, c.month), (.day, c.day), (.weekday, c.weekday),
            (.weekdayOrdinal, c.weekdayOrdinal), (.weekOfMonth, c.weekOfMonth), (.weekOfYear, c.weekOfYear),
            (.yearForWeekOfYear, c.yearForWeekOfYear), (.quarter, c.quarter), (.dayOfYear, c.dayOfYear),
        ]
        for (unit, value) in all {
            if let value, component(unit, from: day) != value {
                return false
            }
        }
        return true
    }
    // Whether the day that starts at `day` stands for one that its month
    // lacks: March 1 for February 29.
    func __replaces(_ day: Date, _ c: DateComponents, _ policy: MatchingPolicy) -> Bool {
        guard let wanted = c.day, policy != .strict, c.weekday == nil && c.weekdayOrdinal == nil && c.weekOfMonth == nil else {
            return false
        }
        let last = policy == .previousTimePreservingSmallerComponents
        let after = self.date(byAdding: .day, value: 1, to: day)!
        let before = last ? day : self.date(byAdding: .day, value: -1, to: day)!
        let length = component(.day, from: before)
        if component(.day, from: last ? after : day) != 1 || wanted <= length || wanted > 31 {
            return false
        }
        var rest = c
        rest.day = nil
        return __matches(before, rest)
    }
    func date(_ date: Date, matchesComponents c: DateComponents) -> Bool {
        let time = dateComponents([.hour, .minute, .second, .nanosecond], from: date)
        return __matches(date, c) && (c.hour == nil || c.hour == time.hour) && (c.minute == nil || c.minute == time.minute)
            && (c.second == nil || c.second == time.second) && (c.nanosecond == nil || c.nanosecond == time.nanosecond)
    }
    func nextDate(
        after date: Date, matching c: DateComponents, matchingPolicy: MatchingPolicy,
        repeatedTimePolicy: RepeatedTimePolicy = .first, direction: SearchDirection = .forward
    ) -> Date? {
        let month = c.month != nil || c.quarter != nil || c.weekOfYear != nil || c.year != nil || c.yearForWeekOfYear != nil
        var wanted = c
        if month && c.day == nil && c.weekday == nil && c.weekOfMonth == nil && c.dayOfYear == nil && c.weekOfYear == nil {
            wanted.day = 1
            if c.month == nil && c.quarter == nil {
                wanted.month = 1
            }
        }
        let byDay = month || wanted.day != nil || c.weekday != nil || c.weekOfMonth != nil || c.dayOfYear != nil || c.weekdayOrdinal != nil
        if !byDay && c.hour == nil && c.minute == nil && c.second == nil {
            return nil
        }
        // The times of a day that match, as steps of the clock.
        let hours = c.hour.map { $0...$0 } ?? (byDay ? 0...0 : 0...23)
        let minutes = c.minute.map { $0...$0 } ?? (byDay || c.hour != nil ? 0...0 : 0...59)
        let second = c.second ?? 0
        let forward = direction == .forward
        var day = startOfDay(for: date)
        // (No day of the year comes again later than after 40 years.)
        for _ in 0..<14700 {
            let replaces = wanted.day ?? 0 > 28 && __replaces(day, wanted, matchingPolicy)
            if replaces || __matches(day, wanted) {
                let (hours, minutes) = replaces && matchingPolicy == .nextTime ? (0...0, 0...0) : (hours, minutes)
                let second = replaces && matchingPolicy == .nextTime ? 0 : second
                var found: Date? = nil
                let local = __local(day)
                for hour in hours {
                    for minute in minutes {
                        let at = __date(local + hour * 3600 + minute * 60 + second)
                        if forward ? at > date : at < date {
                            if forward {
                                return at
                            }
                            found = at
                        }
                    }
                }
                if let found {
                    return found
                }
            }
            day = self.date(byAdding: .day, value: forward ? 1 : -1, to: day)!
        }
        return nil
    }
    func enumerateDates(
        startingAfter start: Date, matching c: DateComponents, matchingPolicy: MatchingPolicy,
        repeatedTimePolicy: RepeatedTimePolicy = .first, direction: SearchDirection = .forward,
        using block: (Date?, Bool, inout Bool) -> Void
    ) {
        var at = start
        var stop = false
        while !stop,
            let next = nextDate(
            after: at, matching: c, matchingPolicy: matchingPolicy, repeatedTimePolicy: repeatedTimePolicy,
            direction: direction)
        {
            block(next, true, &stop)
            at = next
        }
    }
    func date(bySetting unit: Calendar.Component, value: Int, of date: Date) -> Date? {
        if component(unit, from: date) == value {
            return date
        }
        var c = DateComponents()
        switch unit {
        case .year: c.year = value
        case .month: c.month = value
        case .day: c.day = value
        case .weekday: c.weekday = value
        case .hour: c.hour = value
        case .minute: c.minute = value
        case .second: c.second = value
        default: return nil
        }
        return nextDate(after: date, matching: c, matchingPolicy: .nextTime)
    }
}
