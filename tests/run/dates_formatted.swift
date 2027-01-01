// component-error: files in WASI 0.2 components
// Foundation's `formatted()` of a `Date`.
import Foundation
let d = Date(timeIntervalSince1970: 1_709_287_265)
print(d.formatted(.iso8601))
print(d.formatted(date: .abbreviated, time: .omitted), "|", d.formatted(date: .numeric, time: .omitted))
print(d.formatted(date: .complete, time: .omitted), "|", d.formatted(date: .long, time: .omitted))
print(d.formatted(.dateTime.year().month(.wide)), "|", d.formatted(.dateTime.month().day()))
print(d.formatted(.dateTime.weekday(.wide)), "|", d.formatted(.dateTime.day().month(.abbreviated).year()))
print(d.formatted(date: .omitted, time: .standard).contains(":01:05"))
