// Foundation's `names.formatted(.list(type: .or))`, as in American English.
struct __ListStyle<Element> {
    enum ListType: Int, Sendable { case and, or }
    enum Width: Int, Sendable { case standard, short, narrow }

    let __type: ListType
    let __width: Width
    let __text: (Element) -> String

    func locale(_ locale: Locale) -> __ListStyle<Element> { return self }
    func format(_ xs: [Element]) -> String {
        let all = xs.map { __text($0) }
        if all.count < 2 {
            return all.first ?? ""
        }
        let word = __type == .or ? "or" : __width == .standard ? "and" : __width == .short ? "&" : ""
        let last = word.isEmpty ? "" : " " + word
        if all.count == 2 {
            return all[0] + (word.isEmpty ? "," : last) + " " + all[1]
        }
        return all.dropLast().joined(separator: ", ") + "," + last + " " + all[all.count - 1]
    }
}
extension __ListStyle where Element == String {
    static func list(type: ListType, width: Width = .standard) -> __ListStyle<String> {
        return __ListStyle<String>(__type: type, __width: width, __text: { $0 })
    }
}
extension __ListStyle where Element == Int {
    static func list(memberStyle: __NumberStyle, type: ListType, width: Width = .standard) -> __ListStyle<Int> {
        return __ListStyle<Int>(__type: type, __width: width, __text: { __Integer_formatted($0, memberStyle) })
    }
}
extension __ListStyle where Element == Double {
    static func list(memberStyle: __NumberStyle, type: ListType, width: Width = .standard) -> __ListStyle<Double> {
        return __ListStyle<Double>(__type: type, __width: width, __text: { __Double_formatted($0, memberStyle) })
    }
}
func __Array_formatted<T>(_ xs: [T], _ style: __ListStyle<T>) -> String { return style.format(xs) }
