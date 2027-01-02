// Numbers as in other languages: `x.formatted(.number.locale(l))`.
extension __NumberStyle {
    func locale(_ locale: Locale) -> __NumberStyle {
        var s = self
        s.__places = __Locale_numbers(locale.identifier)
        return s
    }
}
