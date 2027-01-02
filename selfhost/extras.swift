// Parts of the library that few programs need, like src/sema/extras.rs: a
// program that names one of the `names` of such a part gets it, unless it
// declares one of them itself.

struct Extra {
    let section: String
    // Whether it is Foundation's.
    let foundation: Bool
    let names: [String]
}

// The encodings of strings other than UTF-8.
let encodingNames = [
    "ascii", "isoLatin1", "windowsCP1252", "utf16", "unicode", "utf16BigEndian",
    "utf16LittleEndian", "utf32", "utf32BigEndian", "utf32LittleEndian",
    "allowLossyConversion", "lengthOfBytes", "canBeConverted",
]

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
    Extra(section: "jsonObjects", foundation: true, names: ["JSONSerialization", "NSNull"]),
    Extra(section: "moduleFunctions", foundation: false, names: swiftFunctions),
    Extra(section: "foundationFunctions", foundation: true, names: foundationFunctions),
    Extra(
        section: "nsStrings", foundation: true, names: ["NSString", "NSRange", "NSNotFound", "NSMakeRange", "NSMaxRange"]),
    Extra(section: "nsRegex", foundation: true, names: ["NSRegularExpression", "NSTextCheckingResult"]),
    Extra(section: "dateFormats", foundation: true, names: ["formatted"]),
    Extra(section: "scalarProperties", foundation: false, names: ["properties"]),
    Extra(section: "wasmMath", foundation: true, names: []),
    Extra(section: "moreMath", foundation: true, names: []),
    Extra(section: "cVarArgs", foundation: true, names: ["CVarArg"]),
    Extra(section: "nsStringArgs", foundation: true, names: []),
    Extra(section: "floatMath", foundation: true, names: []),
    Extra(section: "moreFloatMath", foundation: true, names: []),
    Extra(section: "normalForms", foundation: true, names: []),
    Extra(section: "noNormalForms", foundation: true, names: []),
    Extra(section: "patterns", foundation: true, names: []),
    Extra(
        section: "simd", foundation: false, names: ["SIMD", "SIMD2", "SIMD3", "SIMD4", "SIMD8", "SIMD16", "SIMD32", "SIMD64", "SIMDMask", "SIMDScalar"]),
    Extra(section: "scanner", foundation: true, names: ["Scanner"]),
    Extra(section: "valueCounts", foundation: false, names: ["__tsCount", "InlineArray"]),
    Extra(section: "inlineArrays", foundation: false, names: ["InlineArray"]),
    Extra(section: "noPatterns", foundation: true, names: []),
    Extra(section: "dateIntervals", foundation: true, names: ["DateInterval"]),
    Extra(section: "durations", foundation: true, names: ["formatted"]),
    Extra(section: "durationLocales", foundation: true, names: ["formatted"]),
    Extra(
        section: "foundationErrors", foundation: true,
        names: ["NSError", "CustomNSError", "CocoaError", "NSLocalizedDescriptionKey", "NSLocalizedFailureReasonErrorKey", "NSLocalizedRecoverySuggestionErrorKey", "NSUnderlyingErrorKey", "NSCocoaErrorDomain", "NSPOSIXErrorDomain", "NSURLErrorDomain"]),
    Extra(section: "anySequences", foundation: false, names: ["Sequence", "IteratorProtocol", "Collection", "BidirectionalCollection", "RandomAccessCollection"]),
    Extra(section: "anyCollections", foundation: false, names: ["Collection", "BidirectionalCollection", "RandomAccessCollection"]),
    Extra(section: "slots", foundation: false, names: ["UnsafePointer", "UnsafeMutablePointer", "UnsafeBufferPointer", "UnsafeMutableBufferPointer", "withUnsafeBufferPointer", "withUnsafeMutableBufferPointer", "withUnsafePointer", "withUnsafeMutablePointer", "withUnsafeTemporaryAllocation", "withUTF8", "withContiguousStorageIfAvailable", "unsafeUninitializedCapacity"]),
    Extra(section: "cLibrary", foundation: true, names: ["malloc", "free", "realloc", "calloc", "memcpy", "memmove", "memset", "memcmp", "strlen", "strncmp", "strcmp", "strdup", "strncpy", "strcpy", "strcat", "atof", "atol", "atoi", "isupper", "islower", "isalpha", "isdigit", "isalnum", "isspace", "ispunct", "isxdigit", "toupper", "tolower", "qsort"]),
    Extra(section: "cTimes", foundation: true, names: ["time", "difftime", "CLOCKS_PER_SEC"]),
    Extra(section: "cNumbers", foundation: true, names: ["INT8_MAX", "INT8_MIN", "UINT8_MAX", "INT16_MAX", "INT16_MIN", "UINT16_MAX", "INT32_MAX", "INT32_MIN", "UINT32_MAX", "INT64_MAX", "INT64_MIN", "UINT64_MAX", "INT_MAX", "INT_MIN", "UINT_MAX", "LONG_MAX", "LONG_MIN", "DBL_MAX", "DBL_MIN", "DBL_EPSILON", "FLT_MAX", "FLT_MIN", "FLT_EPSILON"]),
    Extra(
        section: "contiguousBuffers", foundation: false, names: ["withUnsafeBufferPointer", "withUnsafeMutableBufferPointer"]),
    Extra(section: "timers", foundation: true, names: ["Timer"]),
    Extra(section: "logs", foundation: true, names: ["NSLog"]),
    Extra(section: "caches", foundation: true, names: ["NSCache"]),
    Extra(section: "int128", foundation: false, names: ["Int128", "UInt128"]),
    Extra(section: "rangeSets", foundation: false, names: ["RangeSet", "DiscontiguousSlice", "removeSubranges", "removingSubranges", "moveSubranges"]),
    Extra(section: "encodings", foundation: true, names: encodingNames),
    Extra(section: "numberLocales", foundation: true, names: []),
    Extra(section: "listStyles", foundation: true, names: ["list"]),
    Extra(section: "byteStyles", foundation: true, names: ["byteCount"]),
    Extra(section: "textSearches", foundation: true, names: ["rangeOfCharacter", "enumerateSubstrings"]),
    Extra(section: "isoDates", foundation: true, names: ["ISO8601DateFormatter"]),
    Extra(section: "objects", foundation: true, names: ["NSObject"]),
    Extra(
        section: "erasedCollections", foundation: false,
        names: ["AnyCollection", "AnyBidirectionalCollection", "AnyRandomAccessCollection", "AnyIndex"]),
    Extra(section: "setAlgebra", foundation: false, names: ["SetAlgebra"]),
    Extra(section: "unsafelyUnwrapped", foundation: false, names: ["unsafelyUnwrapped"]),
    Extra(
        section: "calendarSearches", foundation: true,
        names: ["nextDate", "enumerateDates", "bySetting", "matchesComponents"]),
    Extra(
        section: "stringViews", foundation: false,
        names: [
            "__utf8View", "__utf16View", "__scalarView", "__UTF8View", "__UTF8Part", "__UTF16View", "__ScalarView",
            "__ScalarPart", "samePosition", "within",
    ]),
    Extra(section: "indexPaths", foundation: true, names: ["IndexPath"]),
]

// What programs that need normal forms and text without accents name.
let normalFormNames = [
    "decomposedStringWithCanonicalMapping", "precomposedStringWithCanonicalMapping", "folding", "diacriticInsensitive",
    "localizedStandardContains", "localizedStandardRange", "localizedStandardCompare", "localizedCompare",
]

// C's functions on numbers that are always there, and those that few programs
// need. (A program that declares some of them itself still gets the others.)
let commonMath = ["floor", "ceil", "round", "trunc", "sqrt", "exp", "log", "log2", "log10", "sin", "cos", "tan", "pow", "atan2", "hypot", "fmod"]
let moreMath = ["asin", "acos", "atan", "sinh", "cosh", "tanh", "asinh", "acosh", "atanh", "exp2", "expm1", "log1p", "cbrt", "fabs", "lround", "llround", "lrint", "llrint", "rint", "nearbyint", "fmin", "fmax", "fdim", "copysign", "remainder", "scalbn", "ldexp", "logb", "ilogb", "modf", "frexp", "M_E", "M_LOG2E", "M_LOG10E", "M_LN2", "M_LN10", "M_PI", "M_PI_2", "M_PI_4", "M_1_PI", "M_2_PI", "M_2_SQRTPI", "M_SQRT2", "M_SQRT1_2"]

// What programs that ask for the properties of a scalar name.
let scalarNames = ["unicodeScalars", "Unicode", "UnicodeScalar"]

// What programs that format a `Date` or a `Duration` name.
let datedNames = ["Date", "Calendar", "DateFormatter", "ISO8601DateFormatter"]
let durationNames = ["Duration", "ContinuousClock", "SuspendingClock", "measure", "minuteSecond", "hourMinuteSecond"]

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
        if x.section == "durationLocales" {
            if out.contains("durations") && words.contains("Locale") {
                out.append(x.section)
            }
            continue
        }
        if x.section == "durations" || x.section == "dateFormats" || x.section == "scalarProperties" {
            let scalars = x.section == "scalarProperties"
            let types = scalars ? scalarNames : x.section == "durations" ? durationNames : datedNames
            let parses = x.section == "dateFormats" && words.contains("strategy")
            if (parses || members.contains(scalars ? "properties" : "formatted")) && types.contains(where: { words.contains($0) }) {
                out.append(x.section)
            }
            continue
        }
        if x.section == "contiguousBuffers" {
            if words.contains("ContiguousArray") && x.names.contains(where: { members.contains($0) }) {
                out.append(x.section)
            }
            continue
        }
        if x.section == "cVarArgs" || x.section == "nsStringArgs" {
            // (`String(format: f, arguments: xs)`)
            let arguments = words.contains("CVarArg") || words.contains("NSLog") || (words.contains("format") && words.contains("arguments"))
            if arguments && (x.section == "cVarArgs" || out.contains("nsStrings")) {
                out.append(x.section)
            }
            continue
        }
        if x.section.hasSuffix("Math") {
            let common = commonMath.contains { words.contains($0) }
            let more = moreMath.contains { words.contains($0) }
            let float = !x.section.contains("loatMath") || words.contains("Float")
            // (WebAssembly has the first five.)
            let ofModule = foundationFunctions.contains { words.contains($0) }
            let wanted = x.section == "wasmMath" ? more || ofModule || commonMath.dropFirst(5).contains { words.contains($0) } : x.section == "floatMath" ? common : more
            if wanted && float {
                out.append(x.section)
            }
            continue
        }
        let patterns = words.contains("regularExpression")
        if x.section == "patterns" || x.section == "noPatterns" {
            if patterns == (x.section == "patterns") {
                out.append(x.section)
            }
            continue
        }
        if x.section == "normalForms" || x.section == "noNormalForms" {
            if normalFormNames.contains(where: { words.contains($0) }) == (x.section == "normalForms") {
                out.append(x.section)
            }
            continue
        }
        if (x.section == "nsStrings" && words.contains("NSRegularExpression")) || (patterns && x.section.hasPrefix("ns")) {
            out.append(x.section)
            continue
        }
        if x.section == "rangeSets" {
            // (`indices(` is a call of `indices`.)
            if words.contains("RangeSet") || words.contains("indices(") || x.names.contains(where: { members.contains($0) }) {
                out.append(x.section)
            }
            continue
        }
        if x.section == "isoDates" && out.contains("dateFormats") {
            // (What dates are read with.)
            out.append(x.section)
            continue
        }
        if x.section == "encodings" {
            let types = words.contains("Encoding") || words.contains("__StringEncoding") || (words.contains("bytes") && words.contains("encoding"))
            if types || words.contains("allowLossyConversion") || x.names.contains(where: { members.contains($0) }) {
                out.append(x.section)
            }
            continue
        }
        if x.section == "numberLocales" || x.section == "listStyles" {
            // (`.number.locale(.init(identifier: "de_DE"))`)
            let locales = x.section == "numberLocales"
            if locales ? members.contains("locale") && (members.contains("formatted") || members.contains("number")) : words.contains("formatted") && members.contains("list") {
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
                if word == "indices" && i + 1 < tokens.count && isPunctToken(tokens[i + 1], "(") {
                    words.insert("indices(")
                }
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
