// Parts of the library that few programs need, like src/sema/extras.rs: a
// program that names one of the `names` of such a part gets it, unless it
// declares one of them itself.

struct Extra {
    let section: String
    // Whether it is Foundation's.
    let foundation: Bool
    let names: [String]
}

let libraryExtras = [
    Extra(
        section: "units", foundation: true,
        names: ["UnitConverterLinear", "UnitLength", "UnitMass", "UnitDuration", "UnitSpeed", "UnitArea", "UnitAngle", "UnitEnergy", "UnitPower", "UnitPressure", "UnitFrequency", "UnitVolume", "UnitTemperature", "UnitInformationStorage", "UnitFuelEfficiency", "UnitConverter", "Dimension", "Measurement"]),
    Extra(section: "indexSets", foundation: true, names: ["IndexSet"]),
    Extra(section: "notifications", foundation: true, names: ["Notification", "NotificationCenter"]),
    Extra(section: "byteCounts", foundation: true, names: ["ByteCountFormatter"]),
    Extra(
        section: "searching", foundation: false,
        names: ["firstRange", "ranges", "trimmingPrefix", "trimPrefix", "replacing", "replace"]),
    Extra(
        section: "files", foundation: true,
        names: ["FileManager", "FileHandle", "FileAttributeKey", "FileAttributeType", "ObjCBool"]),
    Extra(section: "streams", foundation: true, names: ["stdout", "stderr", "fputs", "puts", "fflush"]),
    Extra(section: "processes", foundation: true, names: ["Process", "Pipe"]),
]

// The sections that `tokens` need.
func extraSections(_ tokens: [Token]) -> [String] {
    var words = Set<String>()
    var members = Set<String>()
    collectWords(tokens, &words, &members)
    var out: [String] = []
    // (Many programs have a `Process` of their own.)
    let processes = words.contains("executableURL") || words.contains("Pipe")
    for x in libraryExtras {
        if x.section == "processes" || (x.section == "files" && processes) {
            if processes {
                out.append(x.section)
            }
            continue
        }
        let searching = x.section == "searching"
        if x.names.contains(where: { (searching ? members : words).contains($0) }) || (searching && searches(tokens)) {
            out.append(x.section)
        }
    }
    return out
}

// The names in `tokens`, and in the texts among them, and those after a
// `.`.
func collectWords(_ tokens: [Token], _ words: inout Set<String>, _ members: inout Set<String>) {
    for (i, t) in tokens.enumerated() {
        if case .str(let parts) = t.tok {
            for p in parts {
                if case .interp(let inner) = p {
                    collectWords(inner, &words, &members)
                }
            }
        } else {
            let word = identText(t)
            if !word.isEmpty {
                words.insert(word)
                if i > 0 && isPunctToken(tokens[i - 1], ".") {
                    members.insert(word)
                }
            }
        }
    }
}

// Whether `tokens` have a `split(separator:)` that is for more than one
// element, as far as they tell, or a `contains([...])`.
func searches(_ tokens: [Token]) -> Bool {
    for (i, t) in tokens.enumerated() {
        if case .str(let parts) = t.tok {
            for p in parts {
                if case .interp(let inner) = p, searches(inner) {
                    return true
                }
            }
            continue
        }
        if i + 4 >= tokens.count {
            continue
        }
        let word = identText(t)
        if word == "split" && isPunctToken(tokens[i + 1], "(") && identText(tokens[i + 2]) == "separator" {
            if !isSingle(tokens[i + 4]) {
                return true
            }
        } else if word == "contains" && i > 0 && isPunctToken(tokens[i - 1], ".") && isPunctToken(tokens[i + 1], "(")
            && isPunctToken(tokens[i + 2], "[")
        {
            return true
        }
    }
    return false
}

// Whether `t` is a literal of one character or a number.
func isSingle(_ t: Token) -> Bool {
    switch t.tok {
    case .int:
        return true
    case .str(let parts):
        if parts.count == 1, case .lit(let s) = parts[0] {
            return s.count == 1
        }
        return false
    default:
        return false
    }
}
