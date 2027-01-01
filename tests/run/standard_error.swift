// Writing to standard error, and to standard output as C does.
import Foundation

struct Errors: TextOutputStream {
    mutating func write(_ text: String) {
        FileHandle.standardError.write(Data(text.utf8))
    }
}
var errors = Errors()
print("one")
fputs("to standard error\n", stderr)
print("nor this", 1, to: &errors)
fputs("two\n", stdout)
fflush(stdout)
FileHandle.standardOutput.write(Data("three\n".utf8))
print("four", terminator: "")
fflush(stdout)
print()
print(FileHandle.standardError.fileDescriptor)
