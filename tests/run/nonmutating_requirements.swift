// Requirements with a `nonmutating` setter, which constants can use.

protocol Switch {
    var isOn: Bool { get nonmutating set }
    subscript(i: Int) -> Int { get nonmutating set }
}

final class Box {
    var values = [1, 2]
    var isOn = false
}

struct Lamp: Switch {
    let box = Box()
    var isOn: Bool {
        get { box.isOn }
        nonmutating set { box.isOn = newValue }
    }
    subscript(i: Int) -> Int {
        get { box.values[i] }
        nonmutating set { box.values[i] = newValue }
    }
}

final class Door: Switch {
    var isOn = true
    subscript(i: Int) -> Int {
        get { i }
        set { print("set", i, newValue) }
    }
}

extension Switch {
    func off() {
        isOn = false
    }
    var isOff: Bool {
        get { !isOn }
        nonmutating set { isOn = !newValue }
    }
}

func flip<T: Switch>(_ s: T) {
    s.isOn = !s.isOn
    s.isOn.toggle()
    s.isOn.toggle()
    s[0] += 5
}

let lamp = Lamp()
flip(lamp)
print(lamp.isOn, lamp[0])
lamp.isOff = true
lamp.isOff.toggle()
print(lamp.isOn)
lamp.off()
print(lamp.isOn)

let all: [any Switch] = [lamp, Door()]
for s in all {
    s.isOn = !s.isOn
    s.isOn.toggle()
    s[1] = 9
    print(s.isOn, s[1])
}

// Setters that an extension of the protocol adds.
protocol Level {
    var height: Int { get set }
}

extension Level {
    var depth: Int {
        get { -height }
        set { height = -newValue }
    }
    subscript(above n: Int) -> Int {
        get { height - n }
        set { height = newValue + n }
    }
}

struct Water: Level {
    var height = 3
}

var level: any Level = Water()
level.depth = 5
print(level.height, level.depth, level[above: 1])
level.depth += 2
level[above: 10] = 1
print(level.height)
level[above: 1] *= 2
print(level.height, level.depth)
