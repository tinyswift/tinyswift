// Foundation's `NSCache`, for the programs that name one. It drops its oldest
// objects past its limits.

class NSCache<KeyType: Hashable, ObjectType>: @unchecked Sendable {
    var name = ""
    var countLimit = 0 { didSet { __trim() } }
    var totalCostLimit = 0 { didSet { __trim() } }
    var evictsObjectsWithDiscardedContent = true
    var __objects: [KeyType: (object: ObjectType, cost: Int)] = [:]
    var __order: [KeyType] = []
    var __cost = 0
    init() {}
    func object(forKey key: KeyType) -> ObjectType? { __objects[key]?.object }
    func setObject(_ object: ObjectType, forKey key: KeyType) {
        setObject(object, forKey: key, cost: 0)
    }
    func setObject(_ object: ObjectType, forKey key: KeyType, cost: Int) {
        removeObject(forKey: key)
        __objects[key] = (object, cost)
        __order.append(key)
        __cost += cost
        __trim()
    }
    func removeObject(forKey key: KeyType) {
        if let old = __objects.removeValue(forKey: key) {
            __cost -= old.cost
            __order.removeAll(where: { $0 == key })
        }
    }
    func removeAllObjects() {
        __objects = [:]
        __order = []
        __cost = 0
    }
    func __trim() {
        while let first = __order.first,
            countLimit > 0 && __order.count > countLimit || totalCostLimit > 0 && __cost > totalCostLimit
        {
            removeObject(forKey: first)
        }
    }
}
