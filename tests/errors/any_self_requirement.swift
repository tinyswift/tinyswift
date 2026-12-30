// expect-error: 5:30: member 'same' cannot be used on value of type 'any Q'; consider using a generic constraint instead
protocol Q {
    func same(_ other: Self) -> Bool
}
func f(_ q: any Q) { print(q.same(q)) }
