// JSON as dictionaries and arrays.
import Foundation
let text = #"{"items":[{"id":1,"title":"Wash","tags":["home"]},{"id":2,"title":"Co/de","w":2.5}],"next":null,"ok":true}"#
guard let any = try JSONSerialization.jsonObject(with: Data(text.utf8)) as? [String: Any] else { fatalError() }
print(any.count, any["ok"] as? Bool ?? false, any["next"] is NSNull)
let items = any["items"] as? [[String: Any]] ?? []
print(items.count, items[0]["title"] as? String ?? "?", items[1]["id"] as? Int ?? -1, items[1]["w"] as? Double ?? -1, items[1]["w"] as? Int ?? -1)
print(items[0]["id"] as! Double, items[0]["tags"] as? [String] ?? [])
let out = try JSONSerialization.data(withJSONObject: ["b": [1, 2.5, true, NSNull()] as [Any], "a": "x/y"] as [String: Any], options: [.sortedKeys])
print(String(decoding: out, as: UTF8.self))
print(String(decoding: try JSONSerialization.data(withJSONObject: any, options: [.sortedKeys, .prettyPrinted, .withoutEscapingSlashes]), as: UTF8.self))
print(JSONSerialization.isValidJSONObject(["a": 1]), JSONSerialization.isValidJSONObject(5))
do { _ = try JSONSerialization.jsonObject(with: Data("{".utf8)) } catch { print("bad") }
let ids = items.compactMap { $0["id"] as? Int }
print(ids)
switch items[1]["w"] { case let d as Double: print("double", d); default: print("other") }
let nums = try JSONSerialization.jsonObject(with: Data("[1, 2, 3]".utf8)) as! [Int]
print(nums.reduce(0, +))
