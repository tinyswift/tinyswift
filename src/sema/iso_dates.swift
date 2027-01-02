// Foundation's `ISO8601DateFormatter`.
class ISO8601DateFormatter: @unchecked Sendable {
    struct Options: OptionSet, Sendable {
        let rawValue: UInt
        init(rawValue: UInt) { self.rawValue = rawValue }
        static let withYear = Options(rawValue: 1)
        static let withMonth = Options(rawValue: 2)
        static let withDay = Options(rawValue: 16)
        static let withTime = Options(rawValue: 32)
        static let withTimeZone = Options(rawValue: 64)
        static let withSpaceBetweenDateAndTime = Options(rawValue: 128)
        static let withDashSeparatorInDate = Options(rawValue: 256)
        static let withColonSeparatorInTime = Options(rawValue: 512)
        static let withColonSeparatorInTimeZone = Options(rawValue: 1024)
        static let withFractionalSeconds = Options(rawValue: 2048)
        static let withFullDate = Options(rawValue: 275)
        static let withFullTime = Options(rawValue: 1632)
        static let withInternetDateTime = Options(rawValue: 1907)
    }

    var formatOptions: Options = .withInternetDateTime
    var timeZone: TimeZone! = TimeZone(secondsFromGMT: 0)

    init() {}

    class func string(from date: Date, timeZone: TimeZone, formatOptions: Options = []) -> String {
        let f = ISO8601DateFormatter()
        f.timeZone = timeZone
        f.formatOptions = formatOptions
        return f.string(from: date)
    }

    func string(from date: Date) -> String {
        let options = formatOptions
        let offset = timeZone!.secondsFromGMT(for: date)
        let all = Array((date + Double(offset)).__text("T", "Z"))
        var parts: [String] = []
        if options.contains(.withYear) {
            parts.append(String(all[0..<4]))
        }
        if options.contains(.withMonth) {
            parts.append(String(all[5..<7]))
        }
        if options.contains(.withDay) {
            parts.append(String(all[8..<10]))
        }
        var text = parts.joined(separator: options.contains(.withDashSeparatorInDate) ? "-" : "")
        if options.contains(.withTime) {
            if !text.isEmpty {
                text += options.contains(.withSpaceBetweenDateAndTime) ? " " : "T"
            }
            let colon = options.contains(.withColonSeparatorInTime) ? ":" : ""
            text += String(all[11..<13]) + colon + String(all[14..<16]) + colon + String(all[17..<19])
            if options.contains(.withFractionalSeconds) {
                let seconds = date.timeIntervalSince1970
                let part = min(Int(((seconds - seconds.rounded(.down)) * 1000).rounded()), 999)
                text += "." + String(String(1000 + part).dropFirst())
            }
        }
        if options.contains(.withTimeZone) {
            if offset == 0 {
                return text + "Z"
            }
            let minutes = abs(offset) / 60
            let colon = options.contains(.withColonSeparatorInTimeZone) ? ":" : ""
            text += (offset < 0 ? "-" : "+") + __tsTwoDigits(minutes / 60) + colon + __tsTwoDigits(minutes % 60)
        }
        return text
    }

    func date(from string: String) -> Date? {
        let options = formatOptions
        var rest = Array(string)
        // The next `count` digits.
        func digits(_ count: Int) -> Int? {
            guard rest.count >= count, let n = Int(String(rest[0..<count])), rest[0].isNumber else {
                return nil
            }
            rest.removeFirst(count)
            return n
        }
        func skip(_ c: Character) -> Bool {
            if rest.first != c {
                return false
            }
            rest.removeFirst()
            return true
        }
        let dash = options.contains(.withDashSeparatorInDate)
        var fields = [1970, 1, 1, 0, 0, 0]
        var any = false
        for (k, option) in [Options.withYear, .withMonth, .withDay].enumerated() where options.contains(option) {
            if any && dash && !skip("-") {
                return nil
            }
            guard let n = digits(k == 0 ? 4 : 2) else {
                return nil
            }
            fields[k] = n
            any = true
        }
        var fraction = 0.0
        if options.contains(.withTime) {
            if any && !skip(options.contains(.withSpaceBetweenDateAndTime) ? " " : "T") {
                return nil
            }
            for k in 3..<6 {
                if k > 3 && options.contains(.withColonSeparatorInTime) && !skip(":") {
                    return nil
                }
                guard let n = digits(2) else {
                    return nil
                }
                fields[k] = n
            }
            if options.contains(.withFractionalSeconds) {
                if !skip(".") {
                    return nil
                }
                var scale = 0.1
                while let n = digits(1) {
                    fraction += Double(n) * scale
                    scale /= 10
                }
            }
        }
        var zone = "Z"
        if options.contains(.withTimeZone) {
            zone = String(rest)
        } else if !rest.isEmpty {
            return nil
        }
        let day = [String(10000 + fields[0]), String(100 + fields[1]), String(100 + fields[2])]
        let time = fields[3...].map { __tsTwoDigits($0) }.joined(separator: ":")
        let text = day.map { String($0.dropFirst()) }.joined(separator: "-") + "T" + time + zone
        guard let date = __tsParseDate(text) else {
            return nil
        }
        let offset = options.contains(.withTimeZone) ? 0 : timeZone!.secondsFromGMT(for: date)
        return date + (fraction - Double(offset))
    }
}
