import Foundation

let km = Measurement(value: 1.5, unit: UnitLength.kilometers)
print(km, km.converted(to: .meters), km.converted(to: .miles).value > 0.93)
let m = Measurement(value: 250, unit: UnitLength.meters)
print(km + m, m + m, km - m, km * 2, km > m, km == Measurement(value: 1500, unit: UnitLength.meters))
var t = Measurement(value: 20, unit: UnitTemperature.celsius); t.convert(to: .kelvin); print(t)
print(Measurement(value: 1, unit: UnitInformationStorage.kibibytes).converted(to: .bytes))
print([m, km].max()!, Measurement(value: 90, unit: UnitDuration.seconds).converted(to: .minutes).value)
print(UnitLength.meters.symbol, UnitLength.baseUnit().symbol, UnitMass.grams == UnitMass.grams)
func total(_ xs: [Measurement<UnitMass>]) -> Measurement<UnitMass> { let z = Measurement(value: 0, unit: UnitMass.grams); return xs.reduce(z, +) }
print(total([.init(value: 5, unit: .grams), .init(value: 1, unit: .grams)]))
extension UnitLength { static let smoots = UnitLength(symbol: "smoot", converter: UnitConverterLinear(coefficient: 1.7018)) }
print(Measurement(value: 2, unit: UnitLength.smoots).converted(to: .meters))
