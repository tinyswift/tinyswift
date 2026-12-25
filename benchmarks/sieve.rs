fn main() {
    let limit = 20_000_000usize;
    let mut composite = vec![false; limit + 1];
    let mut count = 0;
    let mut i = 2;
    while i <= limit {
        if !composite[i] {
            count += 1;
            let mut j = i * i;
            while j <= limit {
                composite[j] = true;
                j += i;
            }
        }
        i += 1;
    }
    println!("{}", count);
}
