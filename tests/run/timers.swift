// Foundation's `Timer`, which a run loop fires, and `NSCache`.
import Foundation

var ticks = 0
let clock = Timer.scheduledTimer(withTimeInterval: 0.02, repeats: true) { timer in
    ticks += 1
    print("tick", ticks)
    if ticks == 3 { timer.invalidate() }
}
Timer.scheduledTimer(withTimeInterval: 0.01, repeats: false) { _ in print("once") }
let soon = Date(timeIntervalSinceNow: 0.1)
let late = Timer(fire: soon, interval: 0, repeats: false) { timer in print("late", timer.isValid) }
RunLoop.main.add(late, forMode: .common)
// Nothing fires before the run loop runs.
Thread.sleep(forTimeInterval: 0.005)
print("waiting", clock.isValid, clock.timeInterval)
RunLoop.main.run(until: Date(timeIntervalSinceNow: 0.3))
print(clock.isValid, late.isValid, ticks)
// The main queue's jobs run while it does.
DispatchQueue.main.async { print("queued") }
print("not yet")
RunLoop.main.run(until: Date(timeIntervalSinceNow: 0.05))

final class Picture {
    let id: Int
    init(_ id: Int) { self.id = id }
}
let cache = NSCache<NSString, Picture>()
cache.countLimit = 2
for i in 1...2 { cache.setObject(Picture(i), forKey: "p\(i)" as NSString) }
print(cache.object(forKey: "p2")!.id, cache.object(forKey: "p9") == nil)
cache.removeObject(forKey: "p2")
print(cache.object(forKey: "p2") == nil)
cache.removeAllObjects()
print(cache.object(forKey: "p1") == nil)
