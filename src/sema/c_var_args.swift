// `CVarArg`: what C's formats take, for `String(format:arguments:)` and
// functions that pass such values on.
protocol CVarArg {
    var __formatArg: __FormatArg { get }
}
extension Int: CVarArg {
    var __formatArg: __FormatArg { return __tsFormatArg(self) }
}
extension Int8: CVarArg {
    var __formatArg: __FormatArg { return __tsFormatArg(self) }
}
extension Int16: CVarArg {
    var __formatArg: __FormatArg { return __tsFormatArg(self) }
}
extension Int32: CVarArg {
    var __formatArg: __FormatArg { return __tsFormatArg(self) }
}
extension Int64: CVarArg {
    var __formatArg: __FormatArg { return __tsFormatArg(self) }
}
extension UInt: CVarArg {
    var __formatArg: __FormatArg { return __tsFormatArg(self) }
}
extension UInt8: CVarArg {
    var __formatArg: __FormatArg { return __tsFormatArg(self) }
}
extension UInt16: CVarArg {
    var __formatArg: __FormatArg { return __tsFormatArg(self) }
}
extension UInt32: CVarArg {
    var __formatArg: __FormatArg { return __tsFormatArg(self) }
}
extension UInt64: CVarArg {
    var __formatArg: __FormatArg { return __tsFormatArg(self) }
}
extension Double: CVarArg {
    var __formatArg: __FormatArg { return __tsFormatArg(self) }
}
extension Float: CVarArg {
    var __formatArg: __FormatArg { return __tsFormatArg(self) }
}
extension String: CVarArg {
    var __formatArg: __FormatArg { return __tsFormatArg(self) }
}
func __tsFormatArg(_ value: any CVarArg) -> __FormatArg { return value.__formatArg }
func __tsFormatArgs(_ values: [any CVarArg]) -> [__FormatArg] {
    var all: [__FormatArg] = []
    for v in values {
        all.append(v.__formatArg)
    }
    return all
}
