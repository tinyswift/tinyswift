// A small virtual machine, a type checker for lambda calculus and pretty printing.
indirect enum Type: Hashable, CustomStringConvertible { case int, bool, fn(Type, Type), v(Int)
    var description: String { switch self { case .int: "Int"; case .bool: "Bool"; case .fn(let a, let b): if case .fn = a { "(\(a)) -> \(b)" } else { "\(a) -> \(b)" }; case .v(let n): "t\(n)" } } }
indirect enum Term { case lit(Int), flag(Bool), name(String), fn(String, Term), call(Term, Term), when(Term, then: Term, else: Term), bind(String, Term, in: Term) }
extension Term: ExpressibleByIntegerLiteral, ExpressibleByStringLiteral, ExpressibleByBooleanLiteral { init(integerLiteral n: Int) { self = .lit(n) }; init(stringLiteral s: String) { self = .name(s) }; init(booleanLiteral b: Bool) { self = .flag(b) }
    func callAsFunction(_ x: Term) -> Term { .call(self, x) } }
enum TypeError: Error, Equatable { case mismatch(Type, Type), infinite(Int, Type), unbound(String) }
struct Infer { private var subst: [Int: Type] = [:]; private var next = 0
    private mutating func fresh() -> Type { defer { next += 1 }; return .v(next) }
    func resolve(_ t: Type) -> Type { switch t { case .v(let n): subst[n].map(resolve) ?? t; case let .fn(a, b): .fn(resolve(a), resolve(b)); default: t } }
    private func occurs(_ n: Int, in t: Type) -> Bool { switch resolve(t) { case .v(n): true; case let .fn(a, b): occurs(n, in: a) || occurs(n, in: b); default: false } }
    mutating func unify(_ a: Type, _ b: Type) throws(TypeError) { switch (resolve(a), resolve(b)) {
    case let (x, y) where x == y: break
    case (.v(let n), let t), (let t, .v(let n)): if occurs(n, in: t) { throw .infinite(n, t) }; subst[n] = t
    case let (.fn(a1, r1), .fn(a2, r2)): try unify(a1, a2); try unify(r1, r2)
    case let (x, y): throw .mismatch(x, y) } }
    mutating func type(_ e: Term, _ env: [String: Type] = [:]) throws(TypeError) -> Type { switch e {
    case .lit: return .int
    case .flag: return .bool
    case .name(let n): guard let t = env[n] else { throw .unbound(n) }; return t
    case let .fn(x, body): let a = fresh(); let r = try type(body, env.merging([x: a]) { $1 }); return .fn(a, r)
    case let .call(f, x): let tf = try type(f, env), tx = try type(x, env), r = fresh(); try unify(tf, .fn(tx, r)); return r
    case .when(let c, then: let a, else: let b): try unify(type(c, env), .bool); let t = try type(a, env); try unify(t, type(b, env)); return t
    case .bind(let x, let v, in: let body): return try type(body, env.merging([x: type(v, env)], uniquingKeysWith: { _, new in new })) } }
    static func of(_ e: Term) -> Result<Type, TypeError> { var i = Infer(); do { let t = try i.type(e, ["add": .fn(.int, .fn(.int, .int)), "zero": .fn(.int, .bool)]); return .success(i.resolve(t)) } catch { return .failure(error) } } }
let add: Term = "add"
let programs: [Term] = [add(1)(2), .fn("x", "x"), .fn("f", .fn("x", ("f" as Term)(("f" as Term)("x")))), .fn("x", ("x" as Term)("x")), .when(true, then: 1, else: false), .bind("inc", add(1), in: ("inc" as Term)("y")), .fn("n", .when(("zero" as Term)("n"), then: "n", else: add("n")(1)))]
for p in programs { switch Infer.of(p) { case .success(let t): print(t); case .failure(let e): print("error:", e) } }
enum Op { case push(Int), add, mul, dup, swap, jump(Int), jumpZero(Int), print, halt }
struct VM { var stack: [Int] = [], pc = 0, output: [String] = [], steps = 0
    enum Fault: Error { case underflow(at: Int), limit }
    mutating func pop() throws -> Int { guard let x = stack.popLast() else { throw Fault.underflow(at: pc) }; return x }
    mutating func run(_ code: [Op], limit: Int = 1000) throws { loop: while code.indices.contains(pc) { steps += 1; guard steps <= limit else { throw Fault.limit }; defer { pc += 1 }
        switch code[pc] { case .push(let n): stack.append(n); case .add: try stack.append(pop() + pop()); case .mul: try stack.append(pop() * pop()); case .dup: guard let t = stack.last else { throw Fault.underflow(at: pc) }; stack.append(t); case .swap: let (b, a) = (try pop(), try pop()); stack += [b, a]; case .jump(let t): pc = t - 1; case .jumpZero(let t): if try pop() == 0 { pc = t - 1 }; case .print: output.append("\(try pop())"); case .halt: break loop } } } }
var vm = VM(); try vm.run([.push(5), .dup, .print, .push(-1), .add, .dup, .jumpZero(8), .jump(1), .halt]); print(vm.output, vm.steps, vm.pc, vm.stack)
for code in [[.add], [.jump(0)]] as [[Op]] { var m = VM(); do { try m.run(code) } catch let f as VM.Fault { print(f) } }
