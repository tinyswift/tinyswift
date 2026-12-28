struct Record {
    key: i64,
    value: i64,
}

fn main() {
    let mut seed: i64 = 42;
    let mut random = || {
        seed = seed.wrapping_mul(1_103_515_245).wrapping_add(12345) & 0x7fff_ffff;
        seed
    };
    let mut records = Vec::new();
    for i in 0..3_000_000 {
        records.push(Record { key: random() / 1000, value: i });
    }
    records.sort_unstable_by(|a, b| a.key.cmp(&b.key).then(a.value.cmp(&b.value)));
    let mut hash: i64 = 0;
    for (i, r) in records.iter().enumerate() {
        hash = hash.wrapping_mul(31).wrapping_add(r.value ^ i as i64) & 0xffff_ffff;
    }
    println!("{} {} {}", records[0].key, records[records.len() - 1].key, hash);
}
