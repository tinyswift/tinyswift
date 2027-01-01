// Foundation's notifications, for the programs that name one.

struct Notification: CustomStringConvertible {
    struct Name: Hashable, Sendable, RawRepresentable, CustomStringConvertible {
        let rawValue: String
        init(_ rawValue: String) { self.rawValue = rawValue }
        init(rawValue: String) { self.rawValue = rawValue }
        var description: String { rawValue }
    }

    var name: Name
    var object: Any?
    var userInfo: [AnyHashable: Any]?

    init(name: Name, object: Any? = nil, userInfo: [AnyHashable: Any]? = nil) {
        self.name = name
        self.object = object
        self.userInfo = userInfo
    }

    var description: String {
        "name = \(name.rawValue), object = \(object.map { "\($0)" } ?? "nil"), userInfo = \(userInfo.map { "\($0)" } ?? "nil")"
    }
}

protocol NSObjectProtocol: AnyObject {}

final class __Observer: NSObjectProtocol {
    let name: Notification.Name?
    let object: AnyObject?
    let queue: OperationQueue?
    let block: (Notification) -> Void

    init(_ name: Notification.Name?, _ object: AnyObject?, _ queue: OperationQueue?, _ block: @escaping (Notification) -> Void) {
        self.name = name
        self.object = object
        self.queue = queue
        self.block = block
    }
}

final class NotificationCenter: @unchecked Sendable {
    static let `default` = NotificationCenter()
    var __observers: [__Observer] = []

    init() {}

    @discardableResult
    func addObserver(
        forName name: Notification.Name?, object obj: Any?, queue: OperationQueue?,
        using block: @escaping @Sendable (Notification) -> Void
    ) -> any NSObjectProtocol {
        let made = __Observer(name, obj.flatMap { $0 as? AnyObject }, queue, block)
        __observers.append(made)
        return made
    }

    func removeObserver(_ observer: Any) {
        guard let o = observer as? __Observer else { return }
        __observers.removeAll { $0 === o }
    }

    func post(name: Notification.Name, object: Any?, userInfo: [AnyHashable: Any]? = nil) {
        post(Notification(name: name, object: object, userInfo: userInfo))
    }

    func post(_ notification: Notification) {
        let sender = notification.object.flatMap { $0 as? AnyObject }
        for o in __observers {
            if let n = o.name, n != notification.name {
                continue
            }
            if let want = o.object, want !== sender {
                continue
            }
            if let q = o.queue {
                let block = o.block
                q.addOperation { block(notification) }
                q.waitUntilAllOperationsAreFinished()
            } else {
                o.block(notification)
            }
        }
    }
}
