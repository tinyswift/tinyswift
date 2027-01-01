// Key paths that do not say what type of value they lead to, made and cast in
// `sema/key_paths.rs`. `__path` holds the `KeyPath<Root, Value>`.
struct PartialKeyPath<Root>: Hashable {
    let __get: (Root) -> Any
    let __id: String
    let __path: Any
    func __read(_ root: Root) -> Any {
        return __get(root)
    }
    static func == (a: PartialKeyPath<Root>, b: PartialKeyPath<Root>) -> Bool {
        return a.__id == b.__id
    }
    func hash(into hasher: inout Hasher) {
        hasher.combine(__id)
    }
    var debugDescription: String {
        return __tsPathText(Root.self, __id)
    }
}
struct AnyKeyPath: Hashable {
    let __get: (Any) -> Any?
    // With the root.
    let __id: String
    let __path: Any
    let __partial: Any
    func __read(_ root: Any) -> Any? {
        return __get(root)
    }
    static func == (a: AnyKeyPath, b: AnyKeyPath) -> Bool {
        return a.__id == b.__id
    }
    func hash(into hasher: inout Hasher) {
        hasher.combine(__id)
    }
    var debugDescription: String {
        return __id
    }
}
func __tsPartialKeyPath<Root, Value>(
    _ path: KeyPath<Root, Value>, _ value: @escaping (Value) -> Any, _ whole: (KeyPath<Root, Value>) -> Any
) -> PartialKeyPath<Root> {
    let get = path.__get
    return PartialKeyPath<Root>(__get: { (root: Root) in value(get(root)) }, __id: path.__id, __path: whole(path))
}
func __tsAnyKeyPath<Root>(
    _ path: PartialKeyPath<Root>, _ root: @escaping (Any) -> Root?, _ whole: (PartialKeyPath<Root>) -> Any
) -> AnyKeyPath {
    let get = path.__get
    return AnyKeyPath(
        __get: { (from: Any) in
            guard let from = root(from) else { return nil }
            return get(from)
        }, __id: __tsPathText(Root.self, path.__id), __path: path.__path, __partial: whole(path))
}
