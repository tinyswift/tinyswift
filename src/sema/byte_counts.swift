// Foundation's `ByteCountFormatter`, for the programs that name one.

class ByteCountFormatter {
    enum CountStyle: Int, Sendable { case file, memory, decimal, binary }

    struct Units: OptionSet, Sendable {
        let rawValue: UInt
        init(rawValue: UInt) { self.rawValue = rawValue }
        static let useBytes = Units(rawValue: 1)
        static let useKB = Units(rawValue: 2)
        static let useMB = Units(rawValue: 4)
        static let useGB = Units(rawValue: 8)
        static let useTB = Units(rawValue: 16)
        static let usePB = Units(rawValue: 32)
        static let useEB = Units(rawValue: 64)
        static let useZB = Units(rawValue: 128)
        static let useYBOrHigher = Units(rawValue: 0xFF00)
        static let useAll = Units(rawValue: 0xFFFF)
    }

    var allowedUnits: Units = []
    var countStyle: CountStyle = .file
    var allowsNonnumericFormatting = true
    var includesUnit = true
    var includesCount = true
    var includesActualByteCount = false
    var isAdaptive = true
    var zeroPadsFractionDigits = false

    init() {}

    class func string(fromByteCount byteCount: Int64, countStyle: CountStyle) -> String {
        let f = ByteCountFormatter()
        f.countStyle = countStyle
        return f.string(fromByteCount: byteCount)
    }

    func string(fromByteCount byteCount: Int64) -> String {
        let names = ["bytes", "KB", "MB", "GB", "TB", "PB", "EB"]
        let step = countStyle == .file || countStyle == .decimal ? 1000.0 : 1024.0
        let all = allowedUnits.isEmpty ? Units.useAll : allowedUnits
        let allowed = (0..<7).filter { all.rawValue >> UInt($0) & 1 == 1 }
        let size = Double(byteCount.magnitude)
        // The largest unit that there is at least one of.
        var unit = allowed.first ?? 0
        for k in allowed where size / __power(step, k) >= 1 {
            unit = k
        }
        if byteCount == 0 && allowsNonnumericFormatting {
            let name = allowed.contains(1) ? "KB" : names[unit]
            return __joined("Zero", name)
        }
        var digits = unit < 2 ? 0 : unit == 2 ? 1 : 2
        if !isAdaptive {
            // Three digits that matter.
            let v = size / __power(step, unit)
            digits = unit == 0 || v >= 100 ? 0 : v >= 10 ? 1 : 2
        }
        let scale = __power(10, digits)
        var value = (size / __power(step, unit) * scale).rounded() / scale
        // `999,999` bytes are `1 MB`.
        if value >= step, let next = allowed.first(where: { $0 > unit }) {
            unit = next
            value = 1
        }
        let f = NumberFormatter()
        f.numberStyle = .decimal
        f.maximumFractionDigits = digits
        f.minimumFractionDigits = zeroPadsFractionDigits ? digits : 0
        let count = f.string(from: NSNumber(value: byteCount < 0 ? -value : value)) ?? ""
        let name = unit == 0 && value == 1 ? "byte" : names[unit]
        let text = __joined(count, name)
        if includesActualByteCount && unit > 0 {
            f.maximumFractionDigits = 0
            return "\(text) (\(f.string(from: NSNumber(value: Int(byteCount))) ?? "") bytes)"
        }
        return text
    }

    func __joined(_ count: String, _ unit: String) -> String {
        includesCount ? includesUnit ? "\(count) \(unit)" : count : unit
    }

    func __power(_ x: Double, _ n: Int) -> Double { (0..<n).reduce(1.0) { r, _ in r * x } }
}
