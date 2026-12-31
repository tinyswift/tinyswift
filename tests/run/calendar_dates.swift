// component-error: files in WASI 0.2 components
// Foundation's calendar, time zones and formatters of dates.
import Foundation

func show(_ c: DateComponents) -> String {
    "\(c.year ?? -1) \(c.month ?? -1) \(c.day ?? -1) \(c.hour ?? -1) \(c.minute ?? -1) \(c.weekday ?? -1)"
}

var calendar = Calendar(identifier: .gregorian)
calendar.timeZone = TimeZone(secondsFromGMT: 0)!
let start = Date(timeIntervalSince1970: 1_709_164_800)
print(show(calendar.dateComponents([.year, .month, .day, .hour, .minute, .weekday], from: start)))
let next = calendar.date(byAdding: .month, value: 1, to: start)!
print(next.timeIntervalSince1970, calendar.component(.day, from: next))
let made = calendar.date(from: DateComponents(year: 2024, month: 12, day: 25, hour: 8))!
print(calendar.dateComponents([.day], from: start, to: made).day!)
print(calendar.isDate(start, inSameDayAs: start.addingTimeInterval(3600)), calendar.startOfDay(for: made).timeIntervalSince1970)

let f = DateFormatter()
f.locale = Locale(identifier: "en_US_POSIX")
f.timeZone = TimeZone(secondsFromGMT: 3600)
f.dateFormat = "yyyy-MM-dd'T'HH:mm:ss EEEE, MMM d h:mm a"
print(f.string(from: start), f.string(from: made))
f.timeZone = TimeZone(secondsFromGMT: -5 * 3600)
f.dateFormat = "dd/MM/yyyy HH:mm"
print(f.string(from: start))
print(f.date(from: "04/01/2024 12:30")!.timeIntervalSince1970, f.date(from: "x") == nil)
let iso = ISO8601DateFormatter()
print(iso.string(from: made), iso.date(from: "2024-02-29T00:00:00Z") == start)
