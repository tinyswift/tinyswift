// `DateInterval` and `SortDescriptor`.
import Foundation

func show(_ x: Any) { print(x) }
// Intervals.
let start = Date(timeIntervalSince1970: 1000)
let first = DateInterval(start: start, duration: 100)
let second = DateInterval(start: start.addingTimeInterval(60), end: start.addingTimeInterval(200))
show(first.duration)
show(first.contains(start.addingTimeInterval(100)))
show(first.intersects(second))
show(first.intersection(with: second)!.duration)
show(first < second)
show(first.compare(second) == .orderedAscending)

// Sorting.
struct Song { let name: String; let plays: Int }
let songs = [Song(name: "b", plays: 2), Song(name: "a", plays: 2), Song(name: "c", plays: 9)]
show(songs.sorted(using: SortDescriptor(\.name)).map { $0.name })
show(songs.sorted(using: [SortDescriptor(\Song.plays, order: .reverse), SortDescriptor(\Song.name)]).map { $0.name })
