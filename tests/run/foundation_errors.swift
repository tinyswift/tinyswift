// `NSError`: made by programs, and of other errors.
import Foundation
enum Refused: LocalizedError { case door(Int); var errorDescription: String? { "the door is shut" } }
struct Coded: CustomNSError {
    static var errorDomain: String { "coded" }
    let errorCode: Int
    var errorUserInfo: [String: Any] { ["key": "value"] }
}
func fail(_ n: Int) throws {
    switch n {
    case 0: throw NSError(domain: "first", code: 7, userInfo: [NSLocalizedDescriptionKey: "no value"])
    case 1: throw NSError(domain: "second", code: 8)
    case 2: throw Refused.door(2)
    default: throw Coded(errorCode: 3)
    }
}
for n in 0..<4 {
    do { try fail(n) } catch let e as NSError where e.domain == "first" && e.code > 1 {
        print("first:", e.localizedDescription, e.userInfo.count)
    } catch let error as NSError {
        print(error.domain.hasSuffix("Refused") ? "Refused" : error.domain, error.localizedDescription.prefix(40))
    }
}
do { try fail(3) } catch {
    let e = error as NSError
    print(e.code, e.domain, e.userInfo["key"] as? String ?? "none")
    print((error as? NSError)?.code ?? 0)
}
do { try fail(1) } catch let e as Refused { print("no", e) } catch let e as NSError { print(e.code, e == NSError(domain: "second", code: 8)) }
let plain: any Error = Refused.door(1)
print((plain as NSError).localizedDescription)
do { throw CocoaError(.formatting) } catch let e as CocoaError { print(e.code == .formatting, (e as NSError).code) }
