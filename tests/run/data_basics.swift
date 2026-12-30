// Foundation's `Data`.
import Foundation

var d = Data()
print(d.isEmpty, d.count)
d = Data("héllo".utf8)
print(d.isEmpty, d.count, String(data: d, encoding: .utf8)!)
print(d == "héllo".data(using: .utf8)!, d == Data())
