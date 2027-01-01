// Foundation's texts for a `Duration`.
import Foundation
let us = Locale(identifier: "en_US")
let d: Duration = .milliseconds(12_345)
print(d.formatted(), d.formatted(.time(pattern: .minuteSecond)))
print(d.formatted(.units(allowed: [.seconds, .milliseconds]).locale(us)))
let long: Duration = .seconds(3 * 3600 + 62)
print(long.formatted(), long.formatted(.units().locale(us)))
print(long.formatted(.units(width: .wide)), long.formatted(.units(allowed: [.minutes, .seconds], width: .narrow)))
print(d.formatted(.time(pattern: .minuteSecond(padMinuteToLength: 2, fractionalSecondsLength: 1))))
print(long.formatted(.units(allowed: [.days, .hours, .minutes, .seconds], width: .wide, maximumUnitCount: 2)))
print(Duration.seconds(75).formatted(.time(pattern: .hourMinuteSecond(padHourToLength: 2))))
