import Foundation
struct E: Error, LocalizedError { var errorDescription: String? { "bad thing" } }
enum F: LocalizedError { case a, b; var errorDescription: String? { switch self { case .a: "is a"; case .b: nil } } }
for e in [E(), F.a] as [any Error] { print(e.localizedDescription) }
