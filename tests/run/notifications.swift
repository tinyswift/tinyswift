import Foundation

extension Notification.Name {
    static let saved = Notification.Name("saved")
    static let closed = Notification.Name("closed")
}

final class Document {}

let center = NotificationCenter.default
let first = Document()

let a = center.addObserver(forName: .saved, object: nil, queue: nil) { n in
    print("saved", n.userInfo?["count"] as? Int ?? -1)
}
let b = center.addObserver(forName: .closed, object: first, queue: nil) { n in
    print("closed", n.name.rawValue, n.object is Document)
}
center.post(name: .saved, object: nil, userInfo: ["count": 3])
center.post(name: .saved, object: first)
center.post(name: .closed, object: first)
center.post(name: .closed, object: Document())
center.removeObserver(a)
center.post(name: .saved, object: nil)
center.post(Notification(name: .closed, object: first))
print(Notification.Name("saved") == .saved, Notification.Name.closed.rawValue)
