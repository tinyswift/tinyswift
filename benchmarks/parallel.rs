use std::sync::atomic::{AtomicI64, Ordering};
use std::thread;

fn is_prime(n: i64) -> bool {
    if n < 2 {
        return false;
    }
    let mut d = 2;
    while d * d <= n {
        if n % d == 0 {
            return false;
        }
        d += 1;
    }
    true
}

fn count_primes(start: i64, end: i64) -> i64 {
    (start..end).filter(|&n| is_prime(n)).count() as i64
}

fn main() {
    const TASKS: i64 = 64;
    const SIZE: i64 = 6_000_000 / TASKS;
    // The standard library has threads but no task pool: a thread per core
    // takes the next piece of work until none is left.
    let next = AtomicI64::new(0);
    let worker = || {
        let mut sum = 0;
        loop {
            let i = next.fetch_add(1, Ordering::Relaxed);
            if i >= TASKS {
                return sum;
            }
            sum += count_primes(i * SIZE, (i + 1) * SIZE);
        }
    };
    let cores = thread::available_parallelism().map_or(1, |n| n.get());
    let total: i64 = thread::scope(|s| {
        let workers: Vec<_> = (0..cores).map(|_| s.spawn(worker)).collect();
        workers.into_iter().map(|w| w.join().unwrap()).sum()
    });
    println!("{total}");
}
