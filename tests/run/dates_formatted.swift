// component-error: files in WASI 0.2 components
// Foundation's `formatted()` of a `Date`.
import Foundation
let d = Date(timeIntervalSince1970: 1_709_287_265)
let us = Locale(identifier: "en_US")
func text(_ date: Date.FormatStyle.DateStyle) -> String {
    d.formatted(Date.FormatStyle(date: date, time: .omitted, locale: us))
}
print(d.formatted(.iso8601))
print(text(.abbreviated), "|", text(.numeric))
print(text(.complete), "|", text(.long))
print(d.formatted(.dateTime.year().month(.wide).locale(us)), "|", d.formatted(.dateTime.month().day().locale(us)))
print(d.formatted(.dateTime.weekday(.wide)), "|", d.formatted(.dateTime.day().month(.abbreviated).year().locale(us)))
print(d.formatted(date: .omitted, time: .standard).contains(":01:05"), d.formatted(date: .abbreviated, time: .omitted).contains("2024"))
