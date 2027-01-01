// Default values of the properties of noncopyable types are made once, and
// a value in an object stays there while a method uses it.

func made(_ name: String) -> Int {
    print("made", name)
    return 1
}

struct File: ~Copyable {
    var number: Int
    func show() { print("file", number) }
    deinit { print("close", number) }
}

struct Settings: ~Copyable {
    var limit: Int? = made("limit")
    var size: Int = made("size")
}

struct Held: ~Copyable {
    var file: File? = File(number: 9)
}

final class Folder {
    var first = File(number: 5)
    var second: File?
    init() { second = File(number: 6) }
    func itself() -> Folder { self }
}

func defaults() {
    let all = Settings()
    print(all.limit ?? 0, all.size)
    let some = Settings(limit: 7)
    print(some.limit ?? 0, some.size)
}
defaults()

func held() {
    var held = Held()
    held.file!.show()
    print("shown")
    held.file = nil
    print("dropped")
}
held()

func folders() {
    let folder = Folder()
    folder.itself().first.show()
    folder.itself().second!.show()
    folder.first.show()
    folder.second!.show()
}
folders()
