fn fannkuch(n: usize) -> (i64, i64) {
    let mut perm = vec![0usize; n];
    let mut perm1: Vec<usize> = (0..n).collect();
    let mut count = vec![0usize; n];
    let (mut max_flips, mut checksum) = (0, 0);
    let mut r = n;
    let mut even = true;
    loop {
        while r != 1 {
            count[r - 1] = r;
            r -= 1;
        }
        perm.copy_from_slice(&perm1);
        let mut flips = 0;
        while perm[0] != 0 {
            let last = perm[0];
            perm[..=last].reverse();
            flips += 1;
        }
        max_flips = max_flips.max(flips);
        checksum += if even { flips } else { -flips };
        loop {
            if r == n {
                return (checksum, max_flips);
            }
            perm1[..=r].rotate_left(1);
            count[r] -= 1;
            if count[r] > 0 {
                break;
            }
            r += 1;
        }
        even = !even;
    }
}

fn main() {
    let (checksum, max_flips) = fannkuch(10);
    println!("{checksum} {max_flips}");
}
