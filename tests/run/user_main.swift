// A user function named main is not the entry point.
func main() {
    print("in main")
}
func main(_ n: Int) -> Int {
    return n * 2
}
main()
print(main(21))
