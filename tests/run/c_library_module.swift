// C's library by its module's name.
#if canImport(Glibc)
import Glibc
#elseif canImport(Darwin)
import Darwin
#elseif canImport(WASILibc)
import WASILibc
#endif
print(sqrt(2.25), floor(-1.5), ceil(0.5), abs(-2.5))
#if canImport(Glibc) || canImport(Darwin) || canImport(WASILibc)
print("there is one")
#endif
