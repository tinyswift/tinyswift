// expect-error: 5:24: cannot convert value of type 'String' to specified type 'Int'
import Foundation
var x = 1
print(EXIT_FAILURE)
var level: Int { get { "a" } set { x = newValue + 1 } }
