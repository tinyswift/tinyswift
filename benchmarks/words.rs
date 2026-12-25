use std::collections::HashMap;

fn main() {
    let vocabulary = ["alpha", "beta", "gamma", "delta", "epsilon", "zeta", "eta", "theta", "iota", "kappa"];
    let mut seed: i64 = 42;
    let mut counts: HashMap<String, i64> = HashMap::new();
    for _ in 0..2_000_000 {
        seed = (seed.wrapping_mul(1_103_515_245).wrapping_add(12345)) & 0x7fff_ffff;
        let word = format!("{}{}", vocabulary[(seed % 10) as usize], seed % 100);
        *counts.entry(word).or_insert(0) += 1;
    }
    let (mut best, mut best_count) = (String::new(), 0);
    for (word, &n) in &counts {
        if n > best_count || n == best_count && *word < best {
            best = word.clone();
            best_count = n;
        }
    }
    println!("{} {} {}", counts.len(), best, best_count);
}
