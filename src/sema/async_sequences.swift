// The methods of `AsyncSequence`: `s.map { ... }` is `__tsAsyncPipe(s).map { ... }`,
// or `__tsAsyncThrowingPipe(s)` if `s` or the closure may throw. A pipe makes
// its next element when it is asked for one.
struct __AsyncPipe<Element>: AsyncSequence, AsyncIteratorProtocol {
    let __next: () async -> Element?
    func next() async -> Element? {
        return await __next()
    }
    func makeAsyncIterator() -> __AsyncPipe<Element> {
        return self
    }
    func map<U>(_ transform: @escaping (Element) async -> U) -> __AsyncPipe<U> {
        let next = __next
        return __AsyncPipe<U>(__next: {
            guard let x = await next() else {
                return nil
            }
            return await transform(x)
        })
    }
    func compactMap<U>(_ transform: @escaping (Element) async -> U?) -> __AsyncPipe<U> {
        let next = __next
        return __AsyncPipe<U>(__next: {
            while let x = await next() {
                if let y = await transform(x) {
                    return y
                }
            }
            return nil
        })
    }
    func flatMap<S: AsyncSequence>(_ transform: @escaping (Element) async -> S) -> __AsyncPipe<S.Element> {
        let next = __next
        var inner: __AsyncPipe<S.Element>? = nil
        return __AsyncPipe<S.Element>(__next: {
            while true {
                if let i = inner {
                    if let y = await i.next() {
                        return y
                    }
                    inner = nil
                }
                guard let x = await next() else {
                    return nil
                }
                inner = __tsAsyncPipe(await transform(x))
            }
        })
    }
    func filter(_ isIncluded: @escaping (Element) async -> Bool) -> __AsyncPipe<Element> {
        let next = __next
        return __AsyncPipe<Element>(__next: {
            while let x = await next() {
                if await isIncluded(x) {
                    return x
                }
            }
            return nil
        })
    }
    func prefix(_ count: Int) -> __AsyncPipe<Element> {
        precondition(count >= 0, "Can't prefix a negative number of elements from an async sequence")
        let next = __next
        var left = count
        return __AsyncPipe<Element>(__next: {
            if left == 0 {
                return nil
            }
            left -= 1
            return await next()
        })
    }
    func prefix(while predicate: @escaping (Element) async -> Bool) -> __AsyncPipe<Element> {
        let next = __next
        var ended = false
        return __AsyncPipe<Element>(__next: {
            if ended {
                return nil
            }
            if let x = await next() {
                if await predicate(x) {
                    return x
                }
            }
            ended = true
            return nil
        })
    }
    func dropFirst(_ count: Int = 1) -> __AsyncPipe<Element> {
        precondition(count >= 0, "Can't drop a negative number of elements from an async sequence")
        let next = __next
        var left = count
        return __AsyncPipe<Element>(__next: {
            while left > 0 {
                left -= 1
                if await next() == nil {
                    left = 0
                    return nil
                }
            }
            return await next()
        })
    }
    func drop(while predicate: @escaping (Element) async -> Bool) -> __AsyncPipe<Element> {
        let next = __next
        var dropping = true
        return __AsyncPipe<Element>(__next: {
            while dropping {
                guard let x = await next() else {
                    return nil
                }
                if await !predicate(x) {
                    dropping = false
                    return x
                }
            }
            return await next()
        })
    }
    func first(where predicate: (Element) async -> Bool) async -> Element? {
        while let x = await __next() {
            if await predicate(x) {
                return x
            }
        }
        return nil
    }
    func contains(where predicate: (Element) async -> Bool) async -> Bool {
        while let x = await __next() {
            if await predicate(x) {
                return true
            }
        }
        return false
    }
    func allSatisfy(_ predicate: (Element) async -> Bool) async -> Bool {
        while let x = await __next() {
            if await !predicate(x) {
                return false
            }
        }
        return true
    }
    func reduce<R>(_ initial: R, _ combine: (R, Element) async -> R) async -> R {
        var result = initial
        while let x = await __next() {
            result = await combine(result, x)
        }
        return result
    }
    func reduce<R>(into initial: R, _ update: (inout R, Element) async -> Void) async -> R {
        var result = initial
        while let x = await __next() {
            await update(&result, x)
        }
        return result
    }
    func min(by comesFirst: (Element, Element) async -> Bool) async -> Element? {
        guard var best = await __next() else {
            return nil
        }
        while let x = await __next() {
            if await comesFirst(x, best) {
                best = x
            }
        }
        return best
    }
    func max(by comesFirst: (Element, Element) async -> Bool) async -> Element? {
        guard var best = await __next() else {
            return nil
        }
        while let x = await __next() {
            if await comesFirst(best, x) {
                best = x
            }
        }
        return best
    }
}
extension __AsyncPipe where Element: Equatable {
    func contains(_ element: Element) async -> Bool {
        while let x = await __next() {
            if x == element {
                return true
            }
        }
        return false
    }
}
extension __AsyncPipe where Element: Comparable {
    func min() async -> Element? {
        return await self.min(by: { $0 < $1 })
    }
    func max() async -> Element? {
        return await self.max(by: { $0 < $1 })
    }
}
func __tsAsyncPipe<S: AsyncSequence>(_ base: S) -> __AsyncPipe<S.Element> {
    var it = base.makeAsyncIterator()
    return __AsyncPipe<S.Element>(__next: { await it.next() })
}
struct __AsyncThrowingPipe<Element>: AsyncSequence, AsyncIteratorProtocol {
    let __next: () async throws -> Element?
    func next() async throws -> Element? {
        return try await __next()
    }
    func makeAsyncIterator() -> __AsyncThrowingPipe<Element> {
        return self
    }
    func map<U>(_ transform: @escaping (Element) async throws -> U) -> __AsyncThrowingPipe<U> {
        let next = __next
        return __AsyncThrowingPipe<U>(__next: {
            guard let x = try await next() else {
                return nil
            }
            return try await transform(x)
        })
    }
    func compactMap<U>(_ transform: @escaping (Element) async throws -> U?) -> __AsyncThrowingPipe<U> {
        let next = __next
        return __AsyncThrowingPipe<U>(__next: {
            while let x = try await next() {
                if let y = try await transform(x) {
                    return y
                }
            }
            return nil
        })
    }
    func flatMap<S: AsyncSequence>(_ transform: @escaping (Element) async throws -> S) -> __AsyncThrowingPipe<S.Element> {
        let next = __next
        var inner: __AsyncThrowingPipe<S.Element>? = nil
        return __AsyncThrowingPipe<S.Element>(__next: {
            while true {
                if let i = inner {
                    if let y = try await i.next() {
                        return y
                    }
                    inner = nil
                }
                guard let x = try await next() else {
                    return nil
                }
                inner = __tsAsyncThrowingPipe(try await transform(x))
            }
        })
    }
    func filter(_ isIncluded: @escaping (Element) async throws -> Bool) -> __AsyncThrowingPipe<Element> {
        let next = __next
        return __AsyncThrowingPipe<Element>(__next: {
            while let x = try await next() {
                if try await isIncluded(x) {
                    return x
                }
            }
            return nil
        })
    }
    func prefix(_ count: Int) -> __AsyncThrowingPipe<Element> {
        precondition(count >= 0, "Can't prefix a negative number of elements from an async sequence")
        let next = __next
        var left = count
        return __AsyncThrowingPipe<Element>(__next: {
            if left == 0 {
                return nil
            }
            left -= 1
            return try await next()
        })
    }
    func prefix(while predicate: @escaping (Element) async throws -> Bool) -> __AsyncThrowingPipe<Element> {
        let next = __next
        var ended = false
        return __AsyncThrowingPipe<Element>(__next: {
            if ended {
                return nil
            }
            if let x = try await next() {
                if try await predicate(x) {
                    return x
                }
            }
            ended = true
            return nil
        })
    }
    func dropFirst(_ count: Int = 1) -> __AsyncThrowingPipe<Element> {
        precondition(count >= 0, "Can't drop a negative number of elements from an async sequence")
        let next = __next
        var left = count
        return __AsyncThrowingPipe<Element>(__next: {
            while left > 0 {
                left -= 1
                if try await next() == nil {
                    left = 0
                    return nil
                }
            }
            return try await next()
        })
    }
    func drop(while predicate: @escaping (Element) async throws -> Bool) -> __AsyncThrowingPipe<Element> {
        let next = __next
        var dropping = true
        return __AsyncThrowingPipe<Element>(__next: {
            while dropping {
                guard let x = try await next() else {
                    return nil
                }
                if try await !predicate(x) {
                    dropping = false
                    return x
                }
            }
            return try await next()
        })
    }
    func first(where predicate: (Element) async throws -> Bool) async throws -> Element? {
        while let x = try await __next() {
            if try await predicate(x) {
                return x
            }
        }
        return nil
    }
    func contains(where predicate: (Element) async throws -> Bool) async throws -> Bool {
        while let x = try await __next() {
            if try await predicate(x) {
                return true
            }
        }
        return false
    }
    func allSatisfy(_ predicate: (Element) async throws -> Bool) async throws -> Bool {
        while let x = try await __next() {
            if try await !predicate(x) {
                return false
            }
        }
        return true
    }
    func reduce<R>(_ initial: R, _ combine: (R, Element) async throws -> R) async throws -> R {
        var result = initial
        while let x = try await __next() {
            result = try await combine(result, x)
        }
        return result
    }
    func reduce<R>(into initial: R, _ update: (inout R, Element) async throws -> Void) async throws -> R {
        var result = initial
        while let x = try await __next() {
            try await update(&result, x)
        }
        return result
    }
    func min(by comesFirst: (Element, Element) async throws -> Bool) async throws -> Element? {
        guard var best = try await __next() else {
            return nil
        }
        while let x = try await __next() {
            if try await comesFirst(x, best) {
                best = x
            }
        }
        return best
    }
    func max(by comesFirst: (Element, Element) async throws -> Bool) async throws -> Element? {
        guard var best = try await __next() else {
            return nil
        }
        while let x = try await __next() {
            if try await comesFirst(best, x) {
                best = x
            }
        }
        return best
    }
}
extension __AsyncThrowingPipe where Element: Equatable {
    func contains(_ element: Element) async throws -> Bool {
        while let x = try await __next() {
            if x == element {
                return true
            }
        }
        return false
    }
}
extension __AsyncThrowingPipe where Element: Comparable {
    func min() async throws -> Element? {
        return try await self.min(by: { $0 < $1 })
    }
    func max() async throws -> Element? {
        return try await self.max(by: { $0 < $1 })
    }
}
func __tsAsyncThrowingPipe<S: AsyncSequence>(_ base: S) -> __AsyncThrowingPipe<S.Element> {
    var it = base.makeAsyncIterator()
    return __AsyncThrowingPipe<S.Element>(__next: { try await it.next() })
}
