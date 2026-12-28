// expect-error: 5:20: cannot convert value of type 'String' to specified type 'Int'
extension Optional {
    func or(_ other: Wrapped) -> Wrapped { return self ?? other }
}
print([1].first.or("a"))
