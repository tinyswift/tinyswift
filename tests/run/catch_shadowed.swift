// A variable in a `catch` clause with the name of the error.
struct Broken: Error { let code: Int }
func run(_ n: Int) throws { throw Broken(code: n) }
func typed(_ n: Int) throws(Broken) { throw Broken(code: n) }
do { try run(1) } catch {
    let error = error as! Broken
    print(error.code)
}
func inside() {
    do { try run(2) } catch {
        guard let error = error as? Broken else { return }
        print(error.code)
    }
    do { try typed(3) } catch {
        let error = error.code * 10
        print(error)
    }
    do { try run(4) } catch let e as Broken {
        var e = e.code
        e += 1
        print(e)
    } catch {
        let error = "\(error)"
        print(error)
    }
}
inside()
