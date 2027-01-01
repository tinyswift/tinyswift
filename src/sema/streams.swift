// C's streams, for the programs that write to standard error with them.
final class __tsCStream: @unchecked Sendable {
    let __fd: Int
    init(_ fd: Int) { __fd = fd }
}
var stdout: __tsCStream { __tsCStream(1) }
var stderr: __tsCStream { __tsCStream(2) }
@discardableResult func fputs(_ s: String, _ stream: __tsCStream) -> Int32 {
    if stream.__fd == 1 {
        print(s, terminator: "")
        return 1
    }
    return __tsWriteStream(stream.__fd, s) ? 1 : -1
}
@discardableResult func puts(_ s: String) -> Int32 {
    print(s)
    return 1
}
@discardableResult func fflush(_ stream: __tsCStream?) -> Int32 {
    return __tsWriteStream(1, "") ? 0 : -1
}
