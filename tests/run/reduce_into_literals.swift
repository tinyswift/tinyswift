let text = "a b a"
let c = text.split(separator: " ").reduce(into: [:]) { $0[$1, default: 0] += 1 }
print(c.sorted { $0.key < $1.key }.map { "\($0.key)\($0.value)" })
let evens = [1, 2, 3].reduce(into: []) { if $1 % 2 == 0 { $0.append($1) } }; print(evens)
let ix = ["a", "b"].enumerated().reduce(into: [:]) { $0[$1.element] = $1.offset }; print(ix["b"]!)
let g = ["x", "yy", "z"].reduce(into: [:]) { d, w in d[w.count, default: []].append(w) }; print(g[1]!)
indirect enum Tree<T: Comparable> { case empty, node(Tree, T, Tree)
    func inserting(_ x: T) -> Tree { switch self { case .empty: return .node(.empty, x, .empty)
    case let .node(l, v, r) where x < v: return .node(l.inserting(x), v, r)
    case let .node(l, v, r): return .node(l, v, r.inserting(x)) } }
    var sorted: [T] { if case let .node(l, v, r) = self { return l.sorted + [v] + r.sorted }; return [] } }
let tree: Tree<Int> = [5, 2, 8, 1].reduce(.empty) { $0.inserting($1) }; print(tree.sorted)
let u = [5, 2].reduce(Tree<Int>.empty) { $0.inserting($1) }; print(u.sorted)
extension Sequence { func partitioned(_ p: (Element) -> Bool) -> (yes: [Element], no: [Element]) { reduce(into: ([], [])) { if p($1) { $0.0.append($1) } else { $0.1.append($1) } } } }
let parts = [1, 2, 3].partitioned { $0 > 1 }; print(parts.yes, parts.no)
func fetch(_ n: Int) async throws -> Int { n * 2 }
let all = try await withThrowingTaskGroup(of: (Int, Int).self) { g in
    for i in 0..<3 { g.addTask { (i, try await fetch(i)) } }
    var d: [Int: Int] = [:]; for try await (k, v) in g { d[k] = v }; return d }
print(all.sorted { $0.key < $1.key }.map { "\($0.key)=\($0.value)" })
let both: (a: [Int], b: String) = [4, 5].reduce(into: ([], "")) { $0.0.append($1); $0.1 += "\($1)" }; print(both)
