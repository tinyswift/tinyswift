import Foundation
// A small spreadsheet: parsing formulas, dependency order, errors as values.
enum CellError: Error, CustomStringConvertible { case cycle([String]), badReference(String), divideByZero, syntax(String, at: Int)
    var description: String { switch self { case .cycle(let path): "cycle: " + path.joined(separator: " -> "); case .badReference(let r): "no cell \(r)"; case .divideByZero: "divide by zero"; case let .syntax(what, at: i): "syntax: \(what) at \(i)" } } }
indirect enum Formula { case number(Double), ref(String), op(Character, Formula, Formula), call(String, [Formula]), negate(Formula) }
struct Parser { private let chars: [Character]; private var i = 0; init(_ s: String) { chars = Array(s.filter { !$0.isWhitespace }) }
    private var peek: Character? { i < chars.count ? chars[i] : nil }
    private mutating func eat(_ c: Character) -> Bool { guard peek == c else { return false }; i += 1; return true }
    mutating func parse() throws(CellError) -> Formula { let f = try sum(); if let c = peek { throw .syntax("unexpected '\(c)'", at: i) }; return f }
    private mutating func sum() throws(CellError) -> Formula { var left = try product(); while let c = peek, c == "+" || c == "-" { i += 1; left = .op(c, left, try product()) }; return left }
    private mutating func product() throws(CellError) -> Formula { var left = try atom(); while let c = peek, "*/".contains(c) { i += 1; left = .op(c, left, try atom()) }; return left }
    private mutating func atom() throws(CellError) -> Formula {
        if eat("-") { return .negate(try atom()) }
        if eat("(") { let f = try sum(); guard eat(")") else { throw .syntax("expected ')'", at: i) }; return f }
        let start = i; while let c = peek, c.isNumber || c == "." { i += 1 }
        if start < i { guard let n = Double(String(chars[start..<i])) else { throw .syntax("bad number", at: start) }; return .number(n) }
        while let c = peek, c.isLetter || (i > start && c.isNumber) { i += 1 }
        guard start < i else { throw .syntax("expected a value", at: i) }
        let name = String(chars[start..<i]); guard eat("(") else { return .ref(name.uppercased()) }
        var args: [Formula] = []; if !eat(")") { repeat { args.append(try sum()) } while eat(","); guard eat(")") else { throw .syntax("expected ')'", at: i) } }
        return .call(name.lowercased(), args) } }
final class Sheet { private var formulas: [String: String] = [:]; private var cache: [String: Result<Double, CellError>] = [:]; private var visiting: [String] = []; private(set) var evaluations = 0
    static let functions: [String: ([Double]) -> Double] = ["sum": { $0.reduce(0, +) }, "max": { $0.max() ?? 0 }, "avg": { $0.isEmpty ? 0 : $0.reduce(0, +) / Double($0.count) }, "sqrt": { sqrt($0[0]) }]
    subscript(_ cell: String) -> String? { get { formulas[cell] } set { formulas[cell] = newValue; cache.removeAll(keepingCapacity: true) } }
    func value(_ cell: String) -> Result<Double, CellError> { if let known = cache[cell] { return known }
        let r = Result { () throws(CellError) -> Double in if let k = visiting.firstIndex(of: cell) { throw .cycle(Array(visiting[k...]) + [cell]) }
            guard let text = formulas[cell] else { throw .badReference(cell) }; visiting.append(cell); defer { visiting.removeLast() }; evaluations += 1
            var p = Parser(text); return try evaluate(try p.parse()) }
        if visiting.isEmpty || (try? r.get()) != nil { cache[cell] = r }; return r }
    private func evaluate(_ f: Formula) throws(CellError) -> Double { switch f { case .number(let n): return n; case .ref(let c): return try value(c).get(); case .negate(let x): return -(try evaluate(x))
    case .op("+", let a, let b): return try evaluate(a) + evaluate(b); case .op("-", let a, let b): return try evaluate(a) - evaluate(b); case .op("*", let a, let b): return try evaluate(a) * evaluate(b)
    case .op(_, let a, let b): let d = try evaluate(b); guard d != 0 else { throw .divideByZero }; return try evaluate(a) / d
    case .call(let name, let args): guard let fn = Self.functions[name] else { throw .badReference(name + "()") }; var values: [Double] = []; for a in args { values.append(try evaluate(a)) }; return fn(values) } } }
let s = Sheet(); s["A1"] = "3"; s["A2"] = "A1 * 2 + 1"; s["A3"] = "sum(A1, A2, -(4 - 1)) / 2"; s["B1"] = "A3 / (A1 - 3)"; s["C1"] = "C2 + 1"; s["C2"] = "c1"; s["D1"] = "2 * (3 + "; s["D2"] = "nope(1)"; s["D3"] = "sqrt(16) + avg(1,2,3) 5"
for c in ["A1", "A2", "A3", "B1", "C1", "D1", "D2", "D3", "Z9"] { switch s.value(c) { case .success(let v): print(c, "=", String(format: "%.2f", v)); case .failure(let e): print(c, "!", e) } }
print(s.evaluations); s["A1"] = "10"; print((try? s.value("A3").get()) ?? .nan, s.evaluations); s["A1"] = nil; print(s.value("A2"))
