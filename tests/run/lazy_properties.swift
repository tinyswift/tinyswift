// `lazy var`: the value is computed the first time it is read, and may
// use `self`.

final class Report {
    let rows: [Int]
    init(rows: [Int]) {
        self.rows = rows
    }
    lazy var total: Int = {
        print("summing")
        var sum = 0
        for r in self.rows {
            sum += r
        }
        return sum
    }()
    lazy var title: String = self.describe()
    func describe() -> String {
        return "report of \(rows.count) rows"
    }
}

let report = Report(rows: [3, 4, 5])
print("created")
print(report.total)
print(report.total)
print(report.title)
report.total = 100
print(report.total)
