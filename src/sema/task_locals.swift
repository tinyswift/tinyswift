// `@TaskLocal static var id = 0`: the variable reads the latest value that a
// `withValue` around it (or around what started its task) gave.
final class TaskLocal<Value>: CustomStringConvertible {
    let __key: Int
    let __default: Value
    // Where `__TaskLocals.__give` puts its value.
    var __given: Value? = nil
    init(wrappedValue: Value) {
        __TopLocals.__keys += 1
        __key = __TopLocals.__keys
        __default = wrappedValue
    }
    func get() -> Value {
        var at = __tsLocals()
        while let l = at {
            if l.__key == __key {
                l.__give()
                let value = __given!
                __given = nil
                return value
            }
            at = l.__before
        }
        return __default
    }
    var wrappedValue: Value {
        return get()
    }
    var projectedValue: TaskLocal<Value> {
        return self
    }
    var description: String {
        return "TaskLocal<\(Value.self)>(defaultValue: \(__default))"
    }
    func withValue<R>(_ value: Value, operation: () throws -> R) rethrows -> R {
        let before = __tsLocals()
        __tsSetLocals(__TaskLocals(__key, before, { self.__given = value }))
        defer {
            __tsSetLocals(before)
        }
        return try operation()
    }
    func __withValue<R>(_ value: Value, operation: () async throws -> R) async rethrows -> R {
        let before = __tsLocals()
        __tsSetLocals(__TaskLocals(__key, before, { self.__given = value }))
        defer {
            __tsSetLocals(before)
        }
        return try await operation()
    }
}
