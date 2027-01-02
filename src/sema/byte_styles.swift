// Foundation's `size.formatted(.byteCount(style: .file))`, as in American
// English.
struct __ByteUnits: OptionSet, Sendable {
    let rawValue: Int
    static let bytes = __ByteUnits(rawValue: 1)
    static let kb = __ByteUnits(rawValue: 2)
    static let mb = __ByteUnits(rawValue: 4)
    static let gb = __ByteUnits(rawValue: 8)
    static let tb = __ByteUnits(rawValue: 16)
    static let pb = __ByteUnits(rawValue: 32)
    static let eb = __ByteUnits(rawValue: 64)
    static let zb = __ByteUnits(rawValue: 128)
    static let ybOrHigher = __ByteUnits(rawValue: 256)
    static let all = __ByteUnits(rawValue: 511)
    static let `default` = __ByteUnits(rawValue: 511)
}
extension __NumberStyle {
    enum __ByteStyle: Int, Sendable { case file, memory, decimal, binary }

    static func byteCount(
        style: __ByteStyle, allowedUnits: __ByteUnits = .all, spellsOutZero: Bool = true,
        includesActualByteCount: Bool = false
    ) -> __NumberStyle {
        let step = style == .file || style == .decimal ? 1000.0 : 1024.0
        let allowed = allowedUnits
        let spelled = spellsOutZero
        let actual = includesActualByteCount
        var s = __NumberStyle()
        s.__other = { __tsByteText($0, step, allowed, spelled, actual) }
        return s
    }
}
func __tsByteText(
    _ count: Double, _ step: Double, _ allowed: __ByteUnits, _ spelled: Bool, _ actual: Bool
) -> String {
    let names = ["byte", "kB", "MB", "GB", "TB", "PB", "EB"]
    let units = (0..<7).filter { allowed.rawValue >> $0 & 1 == 1 }
    let size = abs(count)
    if size == 0 {
        let name = allowed.contains(.kb) ? "kB" : units.first ?? 0 == 0 ? "bytes" : names[units[0]]
        return (spelled ? "Zero " : "0 ") + name
    }
    // The largest unit that there is at least one of, as rounded. (999 bytes
    // are 1 kB for Foundation.)
    var unit = units.first ?? 0
    var scale = (0..<unit).reduce(1.0) { r, _ in r * step }
    for k in units.dropFirst() {
        let next = (0..<k).reduce(1.0) { r, _ in r * step }
        let digits = [1.0, 1, 10, 100][min(unit, 3)]
        if ((size + 1) / scale * digits).rounded() / digits * scale < next {
            break
        }
        unit = k
        scale = next
    }
    let style = __NumberStyle(
        __precision: __NumberStyle.Precision(__low: 0, __high: unit < 2 ? 0 : unit == 2 ? 1 : 2))
    let text = __Double_formatted(count / scale, style)
    let name = unit == 0 && text != "1" ? "bytes" : names[unit]
    let more = actual && unit > 0 ? " (\(__Double_formatted(count, style)) bytes)" : ""
    return "\(text) \(name)\(more)"
}
