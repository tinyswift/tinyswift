// Foundation's measurements with units, for the programs that name one.

class UnitConverter {
    init() {}
    func baseUnitValue(fromValue value: Double) -> Double { value }
    func value(fromBaseUnitValue baseUnitValue: Double) -> Double { baseUnitValue }
}

class UnitConverterLinear: UnitConverter {
    let coefficient: Double
    let constant: Double

    init(coefficient: Double, constant: Double = 0) {
        self.coefficient = coefficient
        self.constant = constant
        super.init()
    }

    override func baseUnitValue(fromValue value: Double) -> Double { value * coefficient + constant }
    override func value(fromBaseUnitValue baseUnitValue: Double) -> Double {
        (baseUnitValue - constant) / coefficient
    }
}

// Miles per gallon and the like.
final class __UnitConverterReciprocal: UnitConverter {
    let reciprocal: Double

    init(_ reciprocal: Double) {
        self.reciprocal = reciprocal
        super.init()
    }

    override func baseUnitValue(fromValue value: Double) -> Double { value == 0 ? 0 : reciprocal / value }
    override func value(fromBaseUnitValue baseUnitValue: Double) -> Double {
        baseUnitValue == 0 ? 0 : reciprocal / baseUnitValue
    }
}

class Unit: Hashable {
    let symbol: String
    init(symbol: String) { self.symbol = symbol }

    static func == (a: Unit, b: Unit) -> Bool { a === b || a.__same(as: b) }
    func hash(into hasher: inout Hasher) { hasher.combine(symbol) }

    func __same(as other: Unit) -> Bool { symbol == other.symbol && type(of: self) == type(of: other) }
}

class Dimension: Unit {
    let converter: UnitConverter

    init(symbol: String, converter: UnitConverter) {
        self.converter = converter
        super.init(symbol: symbol)
    }

    class func baseUnit() -> Self { fatalError("a dimension needs its own 'baseUnit()'") }
}

final class UnitLength: Dimension {
    static let megameters = UnitLength(symbol: "Mm", converter: UnitConverterLinear(coefficient: 1000000))
    static let kilometers = UnitLength(symbol: "km", converter: UnitConverterLinear(coefficient: 1000))
    static let hectometers = UnitLength(symbol: "hm", converter: UnitConverterLinear(coefficient: 100))
    static let decameters = UnitLength(symbol: "dam", converter: UnitConverterLinear(coefficient: 10))
    static let meters = UnitLength(symbol: "m", converter: UnitConverterLinear(coefficient: 1))
    static let decimeters = UnitLength(symbol: "dm", converter: UnitConverterLinear(coefficient: 0.1))
    static let centimeters = UnitLength(symbol: "cm", converter: UnitConverterLinear(coefficient: 0.01))
    static let millimeters = UnitLength(symbol: "mm", converter: UnitConverterLinear(coefficient: 0.001))
    static let micrometers = UnitLength(symbol: "µm", converter: UnitConverterLinear(coefficient: 0.000001))
    static let nanometers = UnitLength(symbol: "nm", converter: UnitConverterLinear(coefficient: 1e-09))
    static let picometers = UnitLength(symbol: "pm", converter: UnitConverterLinear(coefficient: 1e-12))
    static let inches = UnitLength(symbol: "in", converter: UnitConverterLinear(coefficient: 0.0254))
    static let feet = UnitLength(symbol: "ft", converter: UnitConverterLinear(coefficient: 0.3048))
    static let yards = UnitLength(symbol: "yd", converter: UnitConverterLinear(coefficient: 0.9144))
    static let miles = UnitLength(symbol: "mi", converter: UnitConverterLinear(coefficient: 1609.344))
    static let scandinavianMiles = UnitLength(symbol: "smi", converter: UnitConverterLinear(coefficient: 10000))
    static let lightyears = UnitLength(symbol: "ly", converter: UnitConverterLinear(coefficient: 9461000000000000))
    static let nauticalMiles = UnitLength(symbol: "NM", converter: UnitConverterLinear(coefficient: 1852))
    static let fathoms = UnitLength(symbol: "ftm", converter: UnitConverterLinear(coefficient: 1.8288))
    static let furlongs = UnitLength(symbol: "fur", converter: UnitConverterLinear(coefficient: 201.168))
    static let astronomicalUnits = UnitLength(symbol: "ua", converter: UnitConverterLinear(coefficient: 149600000000))
    static let parsecs = UnitLength(symbol: "pc", converter: UnitConverterLinear(coefficient: 3.086e+16))
    override class func baseUnit() -> UnitLength { meters }
}

final class UnitMass: Dimension {
    static let kilograms = UnitMass(symbol: "kg", converter: UnitConverterLinear(coefficient: 1))
    static let grams = UnitMass(symbol: "g", converter: UnitConverterLinear(coefficient: 0.001))
    static let decigrams = UnitMass(symbol: "dg", converter: UnitConverterLinear(coefficient: 0.0001))
    static let centigrams = UnitMass(symbol: "cg", converter: UnitConverterLinear(coefficient: 0.00001))
    static let milligrams = UnitMass(symbol: "mg", converter: UnitConverterLinear(coefficient: 0.000001))
    static let micrograms = UnitMass(symbol: "µg", converter: UnitConverterLinear(coefficient: 1e-09))
    static let nanograms = UnitMass(symbol: "ng", converter: UnitConverterLinear(coefficient: 1e-12))
    static let picograms = UnitMass(symbol: "pg", converter: UnitConverterLinear(coefficient: 1e-15))
    static let ounces = UnitMass(symbol: "oz", converter: UnitConverterLinear(coefficient: 0.0283495))
    static let pounds = UnitMass(symbol: "lb", converter: UnitConverterLinear(coefficient: 0.453592))
    static let stones = UnitMass(symbol: "st", converter: UnitConverterLinear(coefficient: 0.157473))
    static let metricTons = UnitMass(symbol: "t", converter: UnitConverterLinear(coefficient: 1000))
    static let shortTons = UnitMass(symbol: "ton", converter: UnitConverterLinear(coefficient: 907.185))
    static let carats = UnitMass(symbol: "ct", converter: UnitConverterLinear(coefficient: 0.0002))
    static let ouncesTroy = UnitMass(symbol: "oz t", converter: UnitConverterLinear(coefficient: 0.03110348))
    static let slugs = UnitMass(symbol: "slug", converter: UnitConverterLinear(coefficient: 14.5939))
    override class func baseUnit() -> UnitMass { kilograms }
}

final class UnitDuration: Dimension {
    static let hours = UnitDuration(symbol: "hr", converter: UnitConverterLinear(coefficient: 3600))
    static let minutes = UnitDuration(symbol: "min", converter: UnitConverterLinear(coefficient: 60))
    static let seconds = UnitDuration(symbol: "s", converter: UnitConverterLinear(coefficient: 1))
    static let milliseconds = UnitDuration(symbol: "ms", converter: UnitConverterLinear(coefficient: 0.001))
    static let microseconds = UnitDuration(symbol: "µs", converter: UnitConverterLinear(coefficient: 0.000001))
    static let nanoseconds = UnitDuration(symbol: "ns", converter: UnitConverterLinear(coefficient: 1e-09))
    static let picoseconds = UnitDuration(symbol: "ps", converter: UnitConverterLinear(coefficient: 1e-12))
    override class func baseUnit() -> UnitDuration { seconds }
}

final class UnitSpeed: Dimension {
    static let metersPerSecond = UnitSpeed(symbol: "m/s", converter: UnitConverterLinear(coefficient: 1))
    static let kilometersPerHour = UnitSpeed(symbol: "km/h", converter: UnitConverterLinear(coefficient: 0.277778))
    static let milesPerHour = UnitSpeed(symbol: "mph", converter: UnitConverterLinear(coefficient: 0.44704))
    static let knots = UnitSpeed(symbol: "kn", converter: UnitConverterLinear(coefficient: 0.514444))
    override class func baseUnit() -> UnitSpeed { metersPerSecond }
}

final class UnitArea: Dimension {
    static let squareMegameters = UnitArea(symbol: "Mm²", converter: UnitConverterLinear(coefficient: 1000000000000))
    static let squareKilometers = UnitArea(symbol: "km²", converter: UnitConverterLinear(coefficient: 1000000))
    static let squareMeters = UnitArea(symbol: "m²", converter: UnitConverterLinear(coefficient: 1))
    static let squareCentimeters = UnitArea(symbol: "cm²", converter: UnitConverterLinear(coefficient: 0.0001))
    static let squareMillimeters = UnitArea(symbol: "mm²", converter: UnitConverterLinear(coefficient: 0.000001))
    static let squareInches = UnitArea(symbol: "in²", converter: UnitConverterLinear(coefficient: 0.00064516))
    static let squareFeet = UnitArea(symbol: "ft²", converter: UnitConverterLinear(coefficient: 0.092903))
    static let squareYards = UnitArea(symbol: "yd²", converter: UnitConverterLinear(coefficient: 0.836127))
    static let squareMiles = UnitArea(symbol: "mi²", converter: UnitConverterLinear(coefficient: 2590000))
    static let acres = UnitArea(symbol: "ac", converter: UnitConverterLinear(coefficient: 4046.86))
    static let ares = UnitArea(symbol: "a", converter: UnitConverterLinear(coefficient: 100))
    static let hectares = UnitArea(symbol: "ha", converter: UnitConverterLinear(coefficient: 10000))
    override class func baseUnit() -> UnitArea { squareMeters }
}

final class UnitAngle: Dimension {
    static let degrees = UnitAngle(symbol: "°", converter: UnitConverterLinear(coefficient: 1))
    static let arcMinutes = UnitAngle(symbol: "ʹ", converter: UnitConverterLinear(coefficient: 0.016667))
    static let arcSeconds = UnitAngle(symbol: "ʹʹ", converter: UnitConverterLinear(coefficient: 0.00027778))
    static let radians = UnitAngle(symbol: "rad", converter: UnitConverterLinear(coefficient: 57.2958))
    static let gradians = UnitAngle(symbol: "grad", converter: UnitConverterLinear(coefficient: 0.9))
    static let revolutions = UnitAngle(symbol: "rev", converter: UnitConverterLinear(coefficient: 360))
    override class func baseUnit() -> UnitAngle { degrees }
}

final class UnitEnergy: Dimension {
    static let kilojoules = UnitEnergy(symbol: "kJ", converter: UnitConverterLinear(coefficient: 1000))
    static let joules = UnitEnergy(symbol: "J", converter: UnitConverterLinear(coefficient: 1))
    static let kilocalories = UnitEnergy(symbol: "kCal", converter: UnitConverterLinear(coefficient: 4184))
    static let calories = UnitEnergy(symbol: "cal", converter: UnitConverterLinear(coefficient: 4.184))
    static let kilowattHours = UnitEnergy(symbol: "kWh", converter: UnitConverterLinear(coefficient: 3600000))
    override class func baseUnit() -> UnitEnergy { joules }
}

final class UnitPower: Dimension {
    static let megawatts = UnitPower(symbol: "MW", converter: UnitConverterLinear(coefficient: 1000000))
    static let kilowatts = UnitPower(symbol: "kW", converter: UnitConverterLinear(coefficient: 1000))
    static let watts = UnitPower(symbol: "W", converter: UnitConverterLinear(coefficient: 1))
    static let milliwatts = UnitPower(symbol: "mW", converter: UnitConverterLinear(coefficient: 0.001))
    static let horsepower = UnitPower(symbol: "hp", converter: UnitConverterLinear(coefficient: 745.7))
    override class func baseUnit() -> UnitPower { watts }
}

final class UnitPressure: Dimension {
    static let newtonsPerMetersSquared = UnitPressure(symbol: "N/m²", converter: UnitConverterLinear(coefficient: 1))
    static let megapascals = UnitPressure(symbol: "MPa", converter: UnitConverterLinear(coefficient: 1000000))
    static let kilopascals = UnitPressure(symbol: "kPa", converter: UnitConverterLinear(coefficient: 1000))
    static let hectopascals = UnitPressure(symbol: "hPa", converter: UnitConverterLinear(coefficient: 100))
    static let bars = UnitPressure(symbol: "bar", converter: UnitConverterLinear(coefficient: 100000))
    static let millibars = UnitPressure(symbol: "mbar", converter: UnitConverterLinear(coefficient: 100))
    static let poundsForcePerSquareInch = UnitPressure(symbol: "psi", converter: UnitConverterLinear(coefficient: 6894.76))
    override class func baseUnit() -> UnitPressure { newtonsPerMetersSquared }
}

final class UnitFrequency: Dimension {
    static let gigahertz = UnitFrequency(symbol: "GHz", converter: UnitConverterLinear(coefficient: 1000000000))
    static let megahertz = UnitFrequency(symbol: "MHz", converter: UnitConverterLinear(coefficient: 1000000))
    static let kilohertz = UnitFrequency(symbol: "kHz", converter: UnitConverterLinear(coefficient: 1000))
    static let hertz = UnitFrequency(symbol: "Hz", converter: UnitConverterLinear(coefficient: 1))
    static let framesPerSecond = UnitFrequency(symbol: "fps", converter: UnitConverterLinear(coefficient: 1))
    override class func baseUnit() -> UnitFrequency { hertz }
}

final class UnitVolume: Dimension {
    static let kiloliters = UnitVolume(symbol: "kL", converter: UnitConverterLinear(coefficient: 1000))
    static let liters = UnitVolume(symbol: "L", converter: UnitConverterLinear(coefficient: 1))
    static let deciliters = UnitVolume(symbol: "dL", converter: UnitConverterLinear(coefficient: 0.1))
    static let centiliters = UnitVolume(symbol: "cL", converter: UnitConverterLinear(coefficient: 0.01))
    static let milliliters = UnitVolume(symbol: "mL", converter: UnitConverterLinear(coefficient: 0.001))
    static let cubicMeters = UnitVolume(symbol: "m³", converter: UnitConverterLinear(coefficient: 1000))
    static let cubicDecimeters = UnitVolume(symbol: "dm³", converter: UnitConverterLinear(coefficient: 1))
    static let cubicCentimeters = UnitVolume(symbol: "cm³", converter: UnitConverterLinear(coefficient: 0.001))
    static let teaspoons = UnitVolume(symbol: "tsp", converter: UnitConverterLinear(coefficient: 0.00492892))
    static let tablespoons = UnitVolume(symbol: "tbsp", converter: UnitConverterLinear(coefficient: 0.0147868))
    static let fluidOunces = UnitVolume(symbol: "fl oz", converter: UnitConverterLinear(coefficient: 0.0295735))
    static let cups = UnitVolume(symbol: "cup", converter: UnitConverterLinear(coefficient: 0.24))
    static let pints = UnitVolume(symbol: "pt", converter: UnitConverterLinear(coefficient: 0.473176))
    static let quarts = UnitVolume(symbol: "qt", converter: UnitConverterLinear(coefficient: 0.946353))
    static let gallons = UnitVolume(symbol: "gal", converter: UnitConverterLinear(coefficient: 3.78541))
    override class func baseUnit() -> UnitVolume { liters }
}

final class UnitTemperature: Dimension {
    static let kelvin = UnitTemperature(symbol: "K", converter: UnitConverterLinear(coefficient: 1))
    static let celsius = UnitTemperature(symbol: "°C", converter: UnitConverterLinear(coefficient: 1, constant: 273.15))
    static let fahrenheit = UnitTemperature(symbol: "°F", converter: UnitConverterLinear(coefficient: 0.55555555555556, constant: 255.37222222222427))
    override class func baseUnit() -> UnitTemperature { kelvin }
}

final class UnitInformationStorage: Dimension {
    static let bytes = UnitInformationStorage(symbol: "B", converter: UnitConverterLinear(coefficient: 8))
    static let bits = UnitInformationStorage(symbol: "bit", converter: UnitConverterLinear(coefficient: 1))
    static let nibbles = UnitInformationStorage(symbol: "nibble", converter: UnitConverterLinear(coefficient: 4))
    static let kilobytes = UnitInformationStorage(symbol: "kB", converter: UnitConverterLinear(coefficient: 8 * 1000))
    static let kilobits = UnitInformationStorage(symbol: "kb", converter: UnitConverterLinear(coefficient: 1000))
    static let megabytes = UnitInformationStorage(symbol: "MB", converter: UnitConverterLinear(coefficient: 8 * 1000000))
    static let megabits = UnitInformationStorage(symbol: "Mb", converter: UnitConverterLinear(coefficient: 1000000))
    static let gigabytes = UnitInformationStorage(symbol: "GB", converter: UnitConverterLinear(coefficient: 8 * 1000000000))
    static let gigabits = UnitInformationStorage(symbol: "Gb", converter: UnitConverterLinear(coefficient: 1000000000))
    static let terabytes = UnitInformationStorage(symbol: "TB", converter: UnitConverterLinear(coefficient: 8 * 1000000000000))
    static let terabits = UnitInformationStorage(symbol: "Tb", converter: UnitConverterLinear(coefficient: 1000000000000))
    static let petabytes = UnitInformationStorage(symbol: "PB", converter: UnitConverterLinear(coefficient: 8 * 1000000000000000))
    static let petabits = UnitInformationStorage(symbol: "Pb", converter: UnitConverterLinear(coefficient: 1000000000000000))
    static let kibibytes = UnitInformationStorage(symbol: "KiB", converter: UnitConverterLinear(coefficient: 8 * 1024))
    static let kibibits = UnitInformationStorage(symbol: "Kib", converter: UnitConverterLinear(coefficient: 1024))
    static let mebibytes = UnitInformationStorage(symbol: "MiB", converter: UnitConverterLinear(coefficient: 8 * 1048576))
    static let mebibits = UnitInformationStorage(symbol: "Mib", converter: UnitConverterLinear(coefficient: 1048576))
    static let gibibytes = UnitInformationStorage(symbol: "GiB", converter: UnitConverterLinear(coefficient: 8 * 1073741824))
    static let gibibits = UnitInformationStorage(symbol: "Gib", converter: UnitConverterLinear(coefficient: 1073741824))
    static let tebibytes = UnitInformationStorage(symbol: "TiB", converter: UnitConverterLinear(coefficient: 8 * 1099511627776))
    static let tebibits = UnitInformationStorage(symbol: "Tib", converter: UnitConverterLinear(coefficient: 1099511627776))
    static let pebibytes = UnitInformationStorage(symbol: "PiB", converter: UnitConverterLinear(coefficient: 8 * 1125899906842624))
    static let pebibits = UnitInformationStorage(symbol: "Pib", converter: UnitConverterLinear(coefficient: 1125899906842624))
    override class func baseUnit() -> UnitInformationStorage { bits }
}

final class UnitFuelEfficiency: Dimension {
    static let litersPer100Kilometers = UnitFuelEfficiency(
        symbol: "L/100km", converter: UnitConverterLinear(coefficient: 1))
    static let milesPerGallon = UnitFuelEfficiency(symbol: "mpg", converter: __UnitConverterReciprocal(235.215))
    static let milesPerImperialGallon = UnitFuelEfficiency(
        symbol: "mpg", converter: __UnitConverterReciprocal(282.481))
    override class func baseUnit() -> UnitFuelEfficiency { litersPer100Kilometers }
}

struct Measurement<UnitType: Unit>: Hashable, Comparable, CustomStringConvertible {
    let unit: UnitType
    var value: Double

    init(value: Double, unit: UnitType) {
        self.value = value
        self.unit = unit
    }

    var description: String { "\(value) \(unit.symbol)" }

    // In the unit all others of its dimension are measured in.
    var __base: Double {
        if let d = unit as? Dimension {
            return d.converter.baseUnitValue(fromValue: value)
        }
        return value
    }

    static func == (a: Measurement<UnitType>, b: Measurement<UnitType>) -> Bool {
        a.unit == b.unit ? a.value == b.value : a.unit is Dimension && b.unit is Dimension && a.__base == b.__base
    }

    static func < (a: Measurement<UnitType>, b: Measurement<UnitType>) -> Bool {
        if a.unit == b.unit {
            return a.value < b.value
        }
        precondition(a.unit is Dimension && b.unit is Dimension, "attempt to compare measurements with non-equal dimensions")
        return a.__base < b.__base
    }

    func hash(into hasher: inout Hasher) { hasher.combine(__base) }

    static func + (a: Measurement<UnitType>, b: Measurement<UnitType>) -> Measurement<UnitType> {
        a.__combined(b, a.value + b.value, a.__base + b.__base)
    }

    static func - (a: Measurement<UnitType>, b: Measurement<UnitType>) -> Measurement<UnitType> {
        a.__combined(b, a.value - b.value, a.__base - b.__base)
    }

    // The sum or difference of two values, in the unit of both or in the
    // dimension's base unit.
    func __combined(_ other: Measurement<UnitType>, _ same: Double, _ base: Double) -> Measurement<UnitType> {
        if unit == other.unit {
            return Measurement(value: same, unit: unit)
        }
        guard let d = unit as? Dimension, let to = type(of: d).baseUnit() as? UnitType else {
            fatalError("attempt to combine measurements with non-equal units")
        }
        return Measurement(value: base, unit: to)
    }

    static func * (a: Measurement<UnitType>, b: Double) -> Measurement<UnitType> {
        Measurement(value: a.value * b, unit: a.unit)
    }

    static func * (a: Double, b: Measurement<UnitType>) -> Measurement<UnitType> {
        Measurement(value: a * b.value, unit: b.unit)
    }

    static func / (a: Measurement<UnitType>, b: Double) -> Measurement<UnitType> {
        Measurement(value: a.value / b, unit: a.unit)
    }

    static func / (a: Double, b: Measurement<UnitType>) -> Measurement<UnitType> {
        Measurement(value: a / b.value, unit: b.unit)
    }
}

extension Measurement where UnitType: Dimension {
    func converted(to otherUnit: UnitType) -> Measurement<UnitType> {
        if unit == otherUnit {
            return Measurement(value: value, unit: otherUnit)
        }
        let base = unit.converter.baseUnitValue(fromValue: value)
        return Measurement(value: otherUnit.converter.value(fromBaseUnitValue: base), unit: otherUnit)
    }

    mutating func convert(to otherUnit: UnitType) { self = converted(to: otherUnit) }
}
