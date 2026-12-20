// Foundation's Date: fixed instants print the same everywhere; the
// current time only by comparison.
import Foundation

let epoch = Date(timeIntervalSince1970: 0)
print(epoch)
let d = Date(timeIntervalSince1970: 1_700_000_000.5)
print(d, d.timeIntervalSince1970)
print(d.addingTimeInterval(86_400 * 366))
print(Date(timeIntervalSince1970: -1))
print(Date(timeIntervalSince1970: 951_782_400))
print(d.timeIntervalSince(epoch), epoch < d, epoch == Date(timeIntervalSince1970: 0))
let now = Date()
print(now > d, now.timeIntervalSince(d) > 0, d.timeIntervalSinceNow < 0)
let soon = Date(timeIntervalSinceNow: 60)
print(soon > now)
