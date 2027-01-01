// Foundation's texts for a `Duration`, as in English.
extension Duration {
    struct TimeFormatStyle: Sendable {
        struct Pattern: Sendable {
            let __hours: Bool
            let __seconds: Bool
            let __pad: Int
            let __fraction: Int
            static var hourMinute: Pattern { Pattern(__hours: true, __seconds: false, __pad: 1, __fraction: 0) }
            static var hourMinuteSecond: Pattern { Pattern(__hours: true, __seconds: true, __pad: 1, __fraction: 0) }
            static var minuteSecond: Pattern { Pattern(__hours: false, __seconds: true, __pad: 1, __fraction: 0) }
            static func hourMinute(padHourToLength: Int) -> Pattern {
                return Pattern(__hours: true, __seconds: false, __pad: padHourToLength, __fraction: 0)
            }
            static func hourMinuteSecond(padHourToLength: Int, fractionalSecondsLength: Int = 0) -> Pattern {
                return Pattern(__hours: true, __seconds: true, __pad: padHourToLength, __fraction: fractionalSecondsLength)
            }
            static func minuteSecond(padMinuteToLength: Int, fractionalSecondsLength: Int = 0) -> Pattern {
                return Pattern(__hours: false, __seconds: true, __pad: padMinuteToLength, __fraction: fractionalSecondsLength)
            }
        }
        var pattern: Pattern
        init(pattern: Pattern) { self.pattern = pattern }
        static func time(pattern: Pattern) -> TimeFormatStyle { return TimeFormatStyle(pattern: pattern) }
        func format(_ value: Duration) -> String {
            let p = pattern
            var unit = p.__seconds ? 1_000_000_000 : 60_000_000_000
            for _ in 0..<p.__fraction { unit /= 10 }
            let all = value.components
            let count = __tsDurationRounded(Int(all.seconds) * 1_000_000_000 + Int(all.attoseconds) / 1_000_000_000, unit)
            let sign = count < 0 ? "-" : ""
            var rest = count.magnitude
            var parts: [String] = []
            if p.__seconds {
                var scale: UInt = 1
                for _ in 0..<p.__fraction { scale *= 10 }
                var text = __tsDurationPadded(rest / scale % 60, 2)
                if p.__fraction > 0 {
                    text += "." + __tsDurationPadded(rest % scale, p.__fraction)
                }
                parts.append(text)
                rest = rest / scale / 60
            }
            if p.__hours {
                parts.append(__tsDurationPadded(rest % 60, 2))
                rest /= 60
            }
            parts.append(__tsDurationPadded(rest, p.__pad))
            return sign + parts.reversed().joined(separator: ":")
        }
    }
    struct UnitsFormatStyle: Sendable {
        struct Unit: Hashable, Sendable {
            let __rank: Int
            static var weeks: Unit { Unit(__rank: 0) }
            static var days: Unit { Unit(__rank: 1) }
            static var hours: Unit { Unit(__rank: 2) }
            static var minutes: Unit { Unit(__rank: 3) }
            static var seconds: Unit { Unit(__rank: 4) }
            static var milliseconds: Unit { Unit(__rank: 5) }
            static var microseconds: Unit { Unit(__rank: 6) }
            static var nanoseconds: Unit { Unit(__rank: 7) }
        }
        enum UnitWidth: Sendable { case wide, abbreviated, condensedAbbreviated, narrow }
        let __units: [Bool]
        var unitWidth: UnitWidth
        var maximumUnitCount: Int?
        init(allowedUnits: Set<Unit>, width: UnitWidth, maximumUnitCount: Int? = nil) {
            __units = (0..<8).map { allowedUnits.contains(Unit(__rank: $0)) }
            unitWidth = width
            self.maximumUnitCount = maximumUnitCount
        }
        static func units(
            allowed units: Set<Unit> = [.hours, .minutes, .seconds], width: UnitWidth = .abbreviated, maximumUnitCount: Int? = nil
        ) -> UnitsFormatStyle {
            return UnitsFormatStyle(allowedUnits: units, width: width, maximumUnitCount: maximumUnitCount)
        }
        func format(_ value: Duration) -> String {
            let sizes = [
                604_800_000_000_000, 86_400_000_000_000, 3_600_000_000_000, 60_000_000_000, 1_000_000_000, 1_000_000, 1000, 1,
            ]
            let all = value.components
            let count = Int(all.seconds) * 1_000_000_000 + Int(all.attoseconds) / 1_000_000_000
            var ranks = (0..<8).filter { __units[$0] }
            if let most = maximumUnitCount, ranks.count > most {
                // The first ones that are not zero.
                let first = ranks.firstIndex { sizes[$0] <= abs(count) } ?? ranks.count - 1
                ranks = Array(ranks[first...].prefix(most))
            }
            guard let last = ranks.last else { return "" }
            var rest = abs(__tsDurationRounded(count, sizes[last])) * sizes[last]
            var parts: [String] = []
            for r in ranks {
                let n = rest / sizes[r]
                rest %= sizes[r]
                if n != 0 || (r == last && parts.isEmpty) {
                    parts.append((count < 0 && parts.isEmpty ? "-" : "") + n.formatted() + __tsDurationUnit(r, n, unitWidth))
                }
            }
            return parts.joined(separator: unitWidth == .narrow || unitWidth == .condensedAbbreviated ? " " : ", ")
        }
    }
    func formatted() -> String { return TimeFormatStyle(pattern: .hourMinuteSecond).format(self) }
    func formatted(_ style: TimeFormatStyle) -> String { return style.format(self) }
    func formatted(_ style: UnitsFormatStyle) -> String { return style.format(self) }
}
// `n` units of `size`, to the nearest even one.
func __tsDurationRounded(_ n: Int, _ size: Int) -> Int {
    let q = n / size
    let r = abs(n % size)
    let up = r * 2 > size || (r * 2 == size && q % 2 != 0)
    return up ? q + (n < 0 ? -1 : 1) : q
}
func __tsDurationPadded(_ n: UInt, _ length: Int) -> String {
    let s = String(n)
    return String(repeating: "0", count: max(0, length - s.count)) + s
}
func __tsDurationUnit(_ rank: Int, _ n: Int, _ width: Duration.UnitsFormatStyle.UnitWidth) -> String {
    switch width {
    case .wide:
        let names = ["week", "day", "hour", "minute", "second", "millisecond", "microsecond", "nanosecond"]
        return " " + names[rank] + (n == 1 ? "" : "s")
    case .abbreviated:
        let plural = n == 1 ? ["wk", "day", "hr", "min", "sec", "ms", "μs", "ns"] : ["wks", "days", "hr", "min", "sec", "ms", "μs", "ns"]
        return " " + plural[rank]
    default:
        return ["w", "d", "h", "m", "s", "ms", "μs", "ns"][rank]
    }
}
