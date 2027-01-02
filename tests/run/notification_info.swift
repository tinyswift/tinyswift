import Foundation
let name = Notification.Name("x")
let token = NotificationCenter.default.addObserver(forName: name, object: nil, queue: nil) { note in
    print(note.userInfo?["k"] ?? "none")
}
NotificationCenter.default.post(name: name, object: nil, userInfo: ["k": 5])
NotificationCenter.default.post(name: name, object: nil, userInfo: ["k": 2.5])
NotificationCenter.default.removeObserver(token)
