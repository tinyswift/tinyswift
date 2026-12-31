struct X: Error {}
func fetch(_ n: Int) async throws -> Int { if n == 3 { throw X() }; return n }
let r0 = await Task { try await fetch(3) }.result; switch r0 { case .success(let v): print(v); case .failure(let e): print(type(of: e)) }
let t = Task { 5 }; print(await t.result.get())
let r2 = await Task<Int, any Error> { try await fetch(2) }.result; print(try r2.get())
