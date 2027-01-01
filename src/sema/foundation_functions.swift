// What `Foundation.sqrt(x)` calls where the program has a `sqrt` of its own.
func __tsFoundation_sqrt(_ x: Double) -> Double { return sqrt(x) }
func __tsFoundation_floor(_ x: Double) -> Double { return floor(x) }
func __tsFoundation_ceil(_ x: Double) -> Double { return ceil(x) }
func __tsFoundation_round(_ x: Double) -> Double { return round(x) }
func __tsFoundation_trunc(_ x: Double) -> Double { return trunc(x) }
func __tsFoundation_exp(_ x: Double) -> Double { return exp(x) }
func __tsFoundation_log(_ x: Double) -> Double { return log(x) }
func __tsFoundation_log2(_ x: Double) -> Double { return log2(x) }
func __tsFoundation_log10(_ x: Double) -> Double { return log10(x) }
func __tsFoundation_sin(_ x: Double) -> Double { return sin(x) }
func __tsFoundation_cos(_ x: Double) -> Double { return cos(x) }
func __tsFoundation_tan(_ x: Double) -> Double { return tan(x) }
func __tsFoundation_fabs(_ x: Double) -> Double { return abs(x) }
func __tsFoundation_pow(_ x: Double, _ y: Double) -> Double { return pow(x, y) }
func __tsFoundation_atan2(_ x: Double, _ y: Double) -> Double { return atan2(x, y) }
func __tsFoundation_exit(_ status: Int32) -> Never { exit(status) }
