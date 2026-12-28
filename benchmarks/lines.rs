use std::collections::HashMap;
use std::io::BufRead;

fn main() {
    let mut totals: HashMap<String, i64> = HashMap::new();
    let mut skipped = 0;
    for line in std::io::stdin().lock().lines() {
        let line = line.unwrap();
        let fields: Vec<&str> = line.split(' ').collect();
        match fields.as_slice() {
            [_, path, _, bytes] if let Ok(bytes) = bytes.parse::<i64>() => {
                *totals.entry(path.to_string()).or_insert(0) += bytes;
            }
            _ => skipped += 1,
        }
    }
    let mut top: Vec<_> = totals.iter().collect();
    top.sort_by(|a, b| b.1.cmp(a.1).then(a.0.cmp(b.0)));
    for (path, bytes) in top.iter().take(5) {
        println!("{path} {bytes}");
    }
    println!("{} {skipped}", totals.len());
}
