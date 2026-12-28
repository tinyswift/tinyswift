struct Node {
    left: Option<Box<Node>>,
    right: Option<Box<Node>>,
}

impl Node {
    fn check(&self) -> i64 {
        let mut n = 1;
        if let Some(l) = &self.left {
            n += l.check();
        }
        if let Some(r) = &self.right {
            n += r.check();
        }
        n
    }
}

fn make(depth: i64) -> Box<Node> {
    if depth == 0 {
        return Box::new(Node { left: None, right: None });
    }
    Box::new(Node { left: Some(make(depth - 1)), right: Some(make(depth - 1)) })
}

fn main() {
    let mut total = 0;
    for _ in 0..20 {
        total += make(18).check();
    }
    println!("{}", total);
}
