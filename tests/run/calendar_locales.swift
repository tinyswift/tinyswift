// component-error: files in WASI 0.2 components
import Foundation
// The locale of a calendar says when its weeks start.
var calendar = Calendar(identifier: .gregorian)
calendar.timeZone = TimeZone(identifier: "UTC")!
let parts = DateComponents(calendar: calendar, timeZone: calendar.timeZone, year: 2023, month: 1, day: 1, hour: 23)
let day = parts.date!
for name in ["en_US", "de_DE", "fr_FR", "en_GB", "ja_JP"] {
    calendar.locale = Locale(identifier: name)
    print(
        name, calendar.firstWeekday, calendar.minimumDaysInFirstWeek, calendar.component(.weekOfYear, from: day),
        calendar.component(.yearForWeekOfYear, from: day))
}
print(day.formatted(.iso8601), calendar.locale?.identifier ?? "none")
