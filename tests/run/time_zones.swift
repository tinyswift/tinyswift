// flags: -lc
// Places whose clocks change, from the system's database of time zones.
import Foundation

let start = Date(timeIntervalSince1970: 1_709_164_800)
let next = Date(timeIntervalSince1970: 1_711_670_400)
let summer = Date(timeIntervalSince1970: 1_720_000_000)
let paris = TimeZone(identifier: "Europe/Paris")!
print(paris.identifier, paris.secondsFromGMT(for: start), paris.secondsFromGMT(for: next))
print(paris.secondsFromGMT(for: summer), paris.isDaylightSavingTime(for: summer), paris.isDaylightSavingTime(for: next))
let f = DateFormatter()
f.locale = Locale(identifier: "en_US_POSIX")
f.dateFormat = "dd/MM/yyyy HH:mm"
f.timeZone = paris
print(f.string(from: start), f.string(from: summer))
f.timeZone = TimeZone(identifier: "America/New_York")
print(f.string(from: start), f.string(from: summer))
print(f.date(from: "04/07/2024 12:30")!.timeIntervalSince1970)
print(TimeZone(identifier: "Nowhere/Town") == nil)
