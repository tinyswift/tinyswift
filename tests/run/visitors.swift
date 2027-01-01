import Foundation
// A small expression evaluator with protocols, generics and errors.
protocol Visitor { associatedtype Output; func visit(_ n: Num) throws -> Output; func visit(_ b: Bin) throws -> Output }
protocol Node: CustomStringConvertible { func accept<V: Visitor>(_ v: V) throws -> V.Output }
struct Num: Node { let value: Double; func accept<V: Visitor>(_ v: V) throws -> V.Output { try v.visit(self) }; var description: String { value.formatted() } }
struct Bin: Node { let op: Character, l: any Node, r: any Node
    func accept<V: Visitor>(_ v: V) throws -> V.Output { try v.visit(self) }
    var description: String { "(\(l) \(op) \(r))" } }
enum MathError: LocalizedError { case zero, unknown(Character)
    var errorDescription: String? { switch self { case .zero: "division by zero"; case .unknown(let c): "unknown operator \(c)" } } }
struct Eval: Visitor {
    static let ops: [Character: (Double, Double) throws -> Double] = ["+": (+), "-": (-), "*": (*), "/": { guard $1 != 0 else { throw MathError.zero }; return $0 / $1 }]
    func visit(_ n: Num) -> Double { n.value }
    func visit(_ b: Bin) throws -> Double {
        guard let f = Self.ops[b.op] else { throw MathError.unknown(b.op) }
        return try f(b.l.accept(self), b.r.accept(self))
    }
}
struct Depth: Visitor { func visit(_ n: Num) -> Int { 1 }; func visit(_ b: Bin) throws -> Int { try 1 + max(b.l.accept(self), b.r.accept(self)) } }
let tree = Bin(op: "+", l: Num(value: 1.5), r: Bin(op: "*", l: Num(value: 2), r: Num(value: 4)))
print(tree, try tree.accept(Eval()), try tree.accept(Depth()))
for bad in [Bin(op: "/", l: Num(value: 1), r: Num(value: 0)), Bin(op: "^", l: tree, r: tree)] {
    do { print(try bad.accept(Eval())) } catch { print("error:", error.localizedDescription) }
}
