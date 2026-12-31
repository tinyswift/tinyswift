// Computed global variables next to those of the library.
import Foundation
var x = 1
var level: Int { get { x } set { x = newValue + 1 } }
level = 5
print(level, EXIT_FAILURE, EXIT_SUCCESS)
