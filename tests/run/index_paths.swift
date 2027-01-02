// Foundation's `IndexPath`, and C's functions that round to integers.
import Foundation

var path = IndexPath(indexes: [1, 4])
path.append(2)
print(path.count, path[0], path, path == [1, 4, 2], path.dropLast())
print(path < IndexPath(indexes: [1, 5]), path.appending(7).map { $0 * 2 })
print([IndexPath(index: 3), IndexPath(indexes: [1, 2]), IndexPath(index: 1)].sorted().map(\.count))
print(lround(2.5), lround(-2.5), lrint(2.5), llround(7.4))
let day = try Date("1970-01-02T00:00:30Z", strategy: .iso8601)
print(day.timeIntervalSince1970)

let iso = ISO8601DateFormatter()
let moment = Date(timeIntervalSince1970: 1_709_164_800.25)
print(iso.string(from: moment), iso.date(from: "2024-02-29T05:30:00+05:30")!.timeIntervalSince1970)
iso.formatOptions = [.withInternetDateTime, .withFractionalSeconds]
print(iso.string(from: moment), iso.date(from: "2024-02-29T00:00:00.500Z")!.timeIntervalSince1970)
print(iso.date(from: "2024-02-29T00:00:00Z") == nil, iso.date(from: "nonsense") == nil)
iso.formatOptions = .withFullDate
print(iso.string(from: moment), iso.date(from: "1970-01-03")!.timeIntervalSince1970)
iso.formatOptions = [.withYear, .withMonth, .withDay, .withTime, .withTimeZone]
iso.timeZone = TimeZone(secondsFromGMT: 19800)
print(iso.string(from: moment))
