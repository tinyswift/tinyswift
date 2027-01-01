// Tasks on several threads, like src/sema/parallel.rs: which child tasks
// may run on any thread, and the locks of actors.
//
// Whether a task may move to another thread shows only once everything it
// can reach has been lowered. So a program that starts child tasks is
// lowered once with all tasks on one thread, noting what each function
// does that belongs to the main thread, and again if a task may move:
// then references are counted atomically (parallel.tir instead of
// one.tir), actors have locks, and `$error` is one for each thread.

// What the first lowering finds out for the second, by the names of
// closures' functions.
struct Moves {
    // The tasks that may run on any thread.
    var movable: [String: Bool] = [:]
    // The tasks that start on the actor that is their `self`.
    var onActor: [String: Bool] = [:]
}

// How the closure lowered next runs.
enum TaskKind {
    case none
    // Takes turns with the code that starts it.
    case stays
    // On any thread, if it may.
    case child
}

// Where the library's runtime keeps the thread's thrown error (`ERROR_SLOT`
// in src/ir/rt.rs) and accesses in progress (`ACCESSES`).
let errorSlot = 5120
let accessSlot = 5136

// The offset of an actor's lock, in programs with several threads.
let actorLock = 24

// The program `items` as tinyIR text, without the runtime. `threads`: its
// child tasks may run on several. `exports`: what a library exports to C.
// `noAlloc`: it must not have a heap.
// `registers`: the back end has memory-mapped registers.
func lowered(
    _ checker: Checker, _ module: String, _ items: [Item], _ threads: Bool, _ forced: Bool, _ library: Library,
    _ exports: [CExport], _ noAlloc: Bool, _ registers: Bool
) throws -> String {
    let first = Lower(checker, module)
    first.flat = noAlloc
    first.registers = registers
    first.exports = exports
    let text = try first.program(items)
    if threads && !noAlloc {
        let moves = first.moves()
        if !moves.movable.isEmpty || forced {
            let second = Lower(checker, module)
            second.parallel = true
            second.registers = registers
            second.exports = exports
            second.found = moves
            return "parallel\n" + (try second.program(items)) + "\n" + library.runtimeParallel + "\n" + library.runtime
        }
    }
    return text + "\n" + library.runtimeOne + "\n" + library.runtime
}

// Whether `@MainActor` marks something other than the functions, types and
// closures that the parser keeps it for (see `mainActorMarks`): then all
// tasks stay on one thread.
func marksOthers(_ tokens: [Token]) -> Bool {
    return mainActorMarks(tokens).others
}

extension Lower {
    // ---- what needs the main thread --------------------------------------

    func isActor(_ n: String) -> Bool {
        return c.structs[n]?.isActor ?? false
    }

    // Whether `v` is the `self` of the function (or of the one around the
    // closure) being lowered.
    func isSelf(_ v: Val) -> Bool {
        guard let uid = localNamed("self") else {
            return false
        }
        let l = locals[uid]
        return (l.frame == f.id ? f.env[l.index] : f.captures[uid] ?? -1) == v.id
    }

    // Notes that the global `name`, of type `t`, is used. Tasks on other
    // threads may use constants that are `Sendable`. (Random numbers come
    // from elsewhere there.)
    func usesGlobal(_ name: String, _ mutable: Bool, _ t: Ty) {
        if mutable ? !name.hasPrefix("__Random.") && name != "__TopLocals.__values" : !sendable(t) {
            f.needsMain = true
        }
    }

    // Whether `t` is `Sendable`, without functions: what those use isn't
    // known.
    func sendable(_ t: Ty) -> Bool {
        return c.isSendable(t, []) && !c.functionsIn(t, [])
    }

    // Notes a read of `field`, of type `t`, of the object `v` of class `n`.
    // A closure kept in an object may come from anywhere.
    func usesProperty(_ v: Val, _ n: String, _ field: String, _ t: Ty) {
        if !holdsTask(n) && c.functionsIn(t, []) {
            f.needsMain = true
        }
        if isActor(n) {
            if !isSelf(v) {
                if !sendable(t) {
                    leaky[n] = true
                }
            } else if let x = fieldNamed(info(n), field), x.mutable {
                f.usesState = true
            }
        }
    }

    // Notes a call of `sig`, a member of `n`, on an object other than
    // `self`. An actor that shares values that aren't `Sendable` with others
    // stays on the main thread.
    func outsideCall(_ n: String, _ sig: Sig) {
        if !isActor(n) {
            return
        }
        for t in sig.params where !sendable(t) {
            leaky[n] = true
        }
        if !isNamed(sig.name, "init") && !sendable(sig.ret) {
            leaky[n] = true
        }
    }

    // Whether objects of class `n` hold what a task runs, which is judged
    // where the task starts.
    func holdsTask(_ n: String) -> Bool {
        let names = [
            "__Coroutine", "__Children", "__CancelHandler", "__TaskBox", "__OutcomeBox", "__AsyncLet", "__VoidAsyncLet", "__ThrowingAsyncLet",
            "__ThrowingVoidAsyncLet", "__Child", "__VoidChild", "__ThrowingChild", "__ThrowingVoidChild",
        ]
        return names.contains(c.genericBase(n))
    }

    // Whether type `n`, or a class it inherits from, is marked `@MainActor`.
    func onMainActor(_ n: String) -> Bool {
        var from: String? = n
        while let o = from {
            if mainTypes[c.genericBase(o)] != nil {
                return true
            }
            from = c.structs[o]?.superclass
        }
        return false
    }

    // Once the program is lowered: what to do with its closures.
    func moves() -> Moves {
        var found = Moves(movable: [:], onActor: onActor)
        if candidates.isEmpty {
            return found
        }
        var number: [String: Int] = [:]
        for k in 0..<out.count {
            number[out[k].name] = k
        }
        let input = ["@rt:_tsReadLine", "@rt:_tsArg", "@rt:_tsArgCount"]
        var callers = Array(repeating: [Int](), count: out.count)
        var work: [Int] = []
        for k in 0..<out.count {
            let code = out[k]
            var needsMain = code.needsMain
            if let n = code.actor, leaky[n] != nil {
                needsMain = true
            }
            for (n, _) in code.calls {
                if let to = number[n] {
                    callers[to].append(k)
                }
                needsMain = needsMain || input.contains(n)
            }
            for (n, _) in code.takes {
                if let to = number[n] {
                    callers[to].append(k)
                }
            }
            if needsMain {
                work.append(k)
            }
        }
        let main = reachable(work, callers)
        // Objects may be destroyed anywhere.
        for (n, _) in addressed where n.contains("$destroy") {
            if let k = number[n], main[k] {
                return found
            }
        }
        for name in candidates {
            if let k = number[irName(name)], !main[k] {
                found.movable[name] = true
            }
        }
        return found
    }

    // ---- starting tasks --------------------------------------------------

    // The name of the closure lowered next.
    var nextClosure: String {
        return "\(f.name) closure \(f.closures + 1)"
    }

    // Whether `x`, lowered next, is a task that may run on any thread.
    func mayMove(_ x: Closure) -> Bool {
        for v in x.captureValues {
            switch v.kind {
            case .name, .selfRef:
                break
            default:
                return false
            }
        }
        nextTask = .child
        return found.movable[nextClosure] ?? false
    }

    // Sets the library's flag for a child task, the hidden first argument
    // `__parallel` of the functions that start them.
    func flagTask(_ args: [Arg], _ sig: Sig) -> [Arg] {
        guard args.count == 2, sig.labels.first == "__parallel", case .bool(false) = args[0].value.kind,
            case .closure(let x) = args[1].value.kind
        else {
            return args
        }
        return [Arg(label: args[0].label, value: .bool(mayMove(x))), args[1]]
    }

    // Notes what the closure `name`, just lowered, needs as a task.
    func noteTask(_ name: String, _ kind: TaskKind, _ usesState: Bool) {
        var shared = true
        for uid in lastCaptured {
            let l = locals[uid]
            if l.cell || !sendable(l.ty) {
                shared = false
            }
            if l.name == "self", case .named(let n) = l.ty, isActor(n) {
                switch kind {
                case .none:
                    break
                case .stays:
                    onActor[name] = true
                case .child:
                    if usesState {
                        onActor[name] = true
                    }
                }
            }
        }
        if case .child = kind, shared {
            candidates.append(name)
        }
    }

    // ---- actors ----------------------------------------------------------

    // `body`, whose result has type `ret`, run on the actor `self`.
    func locked(_ body: [Stmt], _ ret: Ty) -> [Stmt] {
        var rest = body
        if rest.count == 1, case .expr(let e) = rest[0].kind {
            if case .void = ret {
            } else {
                rest = [Stmt(kind: .returnStmt(e), at: rest[0].at)]
            }
        }
        let enter = Expr.call(.name("__tsActorEnter"), [unlabeled(.selfRef)])
        let leave = Expr.call(.name("__tsActorLeave"), [unlabeled(.selfRef), unlabeled(.name("$before"))])
        return [
            Stmt(kind: .varDecl(false, "$before", nil, enter)), Stmt(kind: .deferStmt([Stmt(kind: .expr(leave))])),
        ] + rest
    }

    // `v.field`, a variable of actor `n`, read from outside.
    func lockedRead(_ v: Val, _ n: String, _ field: String, _ t: Ty) -> Val {
        let x = hold(v)
        let lock = binary("Int", "wadd", x.id, int(actorLock))
        let before = switchCall("c:ts_co_actor_enter#p.", [lock], ["Int"])[0]
        let r = own(Val(id: load(t, x.id, offset(n, field)), ty: t))
        _ = callRaw("c:ts_co_actor_leave#p..", [lock, before], [])
        drop(x)
        return r
    }

    // ---- each thread's own -----------------------------------------------

    // The address of the thread's word at `slot`.
    func threadSlot(_ slot: Int) -> Int {
        return parallel ? binary("Int", "wadd", op("Int", "thread.base"), int(slot)) : int(slot)
    }

    // The error on its way, or 0.
    func loadError() -> Int {
        return parallel ? op("Int", "load [%\(threadSlot(errorSlot))]") : op("Int", "load @$error")
    }

    func storeError(_ v: Int) {
        emit(parallel ? "store [%\(threadSlot(errorSlot))], %\(v)" : "store @$error, %\(v)")
    }
}
