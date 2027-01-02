// Property wrappers whose getter changes the wrapper, on members and on
// local variables, and calls of what such a getter gives.
@propertyWrapper
struct Lazily<Value> {
    private var make: () -> Value
    private var made: Value?

    init(wrappedValue: @autoclosure @escaping () -> Value) {
        make = wrappedValue
    }

    var wrappedValue: Value {
        mutating get {
            if let made {
                return made
            }
            let value = make()
            made = value
            return value
        }
        set {
            made = newValue
        }
    }
}

func load() -> [Int] {
    print("load")
    return [1, 2]
}

struct Page {
    @Lazily var rows: [Int] = load()
    @Lazily var title = "page"
}

var page = Page()
print("made")
print(page.rows, page.rows.count)
page.rows.append(3)
page.title += "!"
print(page.rows, page.title)

final class Document {
    @Lazily var rows = load()

    func count() -> Int {
        rows.count
    }
}

let document = Document()
print(document.count())
document.rows[0] = 9
print(document.rows)

func local() {
    @Lazily var rows = load()
    print("local")
    rows.append(5)
    print(rows)
}
local()

// Services that are made when they are first asked for.
protocol Service {
    init()
}

final class Container {
    static let shared = Container()
    private var made: [ObjectIdentifier: any Service] = [:]

    func get<S: Service>(_ type: S.Type = S.self) -> S {
        if let service = made[ObjectIdentifier(type)] as? S {
            return service
        }
        let service = type.init()
        made[ObjectIdentifier(type)] = service
        return service
    }
}

@propertyWrapper
struct Inject<S: Service> {
    lazy var service: S = Container.shared.get()
    var wrappedValue: S {
        mutating get { service }
    }
}

final class Log: Service {
    var lines: [String] = []

    func callAsFunction(_ line: String) {
        lines.append(line)
    }
}

final class Clock: Service {
    var now = 0

    func tick() -> Int {
        now += 1
        return now
    }
}

struct Job {
    @Inject var log: Log
    @Inject var clock: Clock

    mutating func run() {
        log("at \(clock.tick())")
    }
}

var job = Job()
job.run()
var other = Job()
other.run()
other.log("last")
print(Container.shared.get(Log.self).lines)

struct Steps {
    var count = 0
    var next: (Int) -> Int {
        mutating get {
            count += 1
            let by = count
            return { $0 + by }
        }
    }

    mutating func run() {
        let first = next(10)
        let second = next(10)
        print(first, second, count)
    }
}

var steps = Steps()
steps.run()

// (A lazy view has a type that only its expression names.)
struct List {
    var items: [Int] = [1, 5, 7]
    var large: Int { items.lazy.filter { $0 > 4 }.count }
}
print(List().large)
