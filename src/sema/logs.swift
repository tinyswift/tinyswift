// Foundation's `NSLog`, for the programs that name it.

func NSLog(_ format: String, _ arguments: CVarArg...) {
    let time = DateFormatter()
    time.locale = Locale(identifier: "en_US_POSIX")
    time.dateFormat = "yyyy-MM-dd HH:mm:ss.SSS"
    let process = ProcessInfo.processInfo
    let text = String(format: format, arguments: arguments)
    let start = time.string(from: Date()) + " " + process.processName + "[" + String(process.processIdentifier) + "] "
    _ = __tsWriteStream(2, start + text + (text.hasSuffix("\n") ? "" : "\n"))
}
