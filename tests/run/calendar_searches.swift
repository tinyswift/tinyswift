// component-error: files in WASI 0.2 components
import Foundation
// Dates that match components.
var calendar = Calendar(identifier: .gregorian)
calendar.timeZone = TimeZone(identifier: "UTC")!
calendar.locale = Locale(identifier: "en_US")
func date(_ y: Int, _ m: Int, _ d: Int, _ h: Int = 0, _ min: Int = 0) -> Date {
    return calendar.date(from: DateComponents(year: y, month: m, day: d, hour: h, minute: min))!
}
func show(_ d: Date?) -> String {
    return d.map { $0.formatted(.iso8601) } ?? "none"
}
let start = date(2024, 2, 28, 23, 30)
func next(_ c: DateComponents, _ direction: Calendar.SearchDirection = .forward) -> String {
    return show(calendar.nextDate(after: start, matching: c, matchingPolicy: .nextTime, direction: direction))
}
print(next(DateComponents(weekday: 2)))
print(next(DateComponents(hour: 9, minute: 15)))
print(next(DateComponents(minute: 45)))
print(next(DateComponents(day: 29)))
print(next(DateComponents(month: 2, day: 29)), next(DateComponents(month: 2, day: 29), .backward))
print(next(DateComponents(month: 12, day: 25, hour: 8)))
print(next(DateComponents(hour: 9), .backward))
var fridays: [String] = []
calendar.enumerateDates(
    startingAfter: start, matching: DateComponents(day: 13, weekday: 6), matchingPolicy: .nextTime
) { found, _, stop in
    fridays.append(show(found))
    stop = fridays.count == 3
}
print(fridays)
print(show(calendar.date(bySetting: .hour, value: 6, of: start)))
print(calendar.date(start, matchesComponents: DateComponents(day: 28, hour: 23)))
