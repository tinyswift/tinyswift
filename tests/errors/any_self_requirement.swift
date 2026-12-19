// expect-error: 5:17: 'any Q' is not supported yet
protocol Q {
    func same(_ other: Self) -> Bool
}
func f(_ q: any Q) {}
