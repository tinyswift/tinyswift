// component-error: files in WASI 0.2 components
// The parts of a date: how they are printed, and those that few ask for.
import Foundation

var calendar = Calendar(identifier: .gregorian)
calendar.timeZone = TimeZone(identifier: "UTC")!
calendar.firstWeekday = 1
calendar.minimumDaysInFirstWeek = 1
let leapDay = Date(timeIntervalSince1970: 1_709_164_800)

print(DateComponents(year: 2024, month: 2, day: 29))
print(DateComponents(hour: 1, minute: 30), DateComponents().description.isEmpty)
var parts = DateComponents(day: 3)
parts.weekdayOrdinal = 2
parts.quarter = 4
parts.weekOfMonth = 1
print(parts, parts == DateComponents(day: 3))

for days in [0, 1, 2, 15, 200, 306] {
    let day = calendar.date(byAdding: .day, value: days, to: leapDay)!
    let found = calendar.dateComponents([.month, .day, .weekdayOrdinal, .weekOfMonth, .dayOfYear], from: day)
    print(found.month!, found.day!, found.weekdayOrdinal!, found.weekOfMonth!, found.dayOfYear!)
}
print(calendar.component(.weekOfMonth, from: leapDay), calendar.component(.dayOfYear, from: leapDay))
