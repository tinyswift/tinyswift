// `NSString` as what C's formats take.
extension NSString: CVarArg {
    var __formatArg: __FormatArg { return .string(__text) }
}
