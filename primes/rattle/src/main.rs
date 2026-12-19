// The benchmark's driver and the prefix trie. The sieve is in `sieve.rt`, in
// plain Rattle, and is proved total, with no check at run time.

mod sieve;

use std::collections::{HashMap, VecDeque};
use std::io::Write;
use std::net::{Ipv4Addr, TcpStream};
use std::process;

const UPPER_BOUND: usize = 5_000_000;
const PREFIX: i32 = 32_338;

fn notify(msg: &str) {
    if let Ok(mut stream) = TcpStream::connect((Ipv4Addr::LOCALHOST, 9001)) {
        _ = stream.write_all(msg.as_bytes());
    }
}

struct Node {
    children: HashMap<char, Box<Node>>,
    terminal: bool,
}

impl Node {
    fn new() -> Node {
        Node {
            children: HashMap::new(),
            terminal: false,
        }
    }
}

fn generate_trie(l: Vec<usize>) -> Box<Node> {
    let mut root = Box::new(Node::new());
    for el in &l {
        let mut head = &mut root;
        for ch in el.to_string().chars() {
            head = head
                .children
                .entry(ch)
                .or_insert_with(|| Box::new(Node::new()));
        }
        head.terminal = true;
    }
    root
}

fn find(upper_bound: usize, prefix: i32) -> Vec<i32> {
    assert!(upper_bound < 1 << 32);
    let prime = sieve::sieve(upper_bound);
    let str_prefix = prefix.to_string();
    let root = generate_trie(sieve::primes(&prime));
    let mut head = &root;

    for ch in str_prefix.chars() {
        head = head.children.get(&ch).unwrap();
    }

    let mut queue = VecDeque::<(&Box<Node>, String)>::new();
    queue.push_front((head, str_prefix));
    let mut result = Vec::<i32>::new();
    while let Some((top, prefix)) = queue.pop_front() {
        if top.terminal {
            result.push(prefix.parse().unwrap());
        }
        for (ch, v) in &top.children {
            let mut new_prefix = prefix.clone();
            new_prefix.push(*ch);
            queue.push_back((v, new_prefix));
        }
    }
    result.sort_unstable();
    result
}

fn verify() {
    let left = vec![2, 23, 29];
    let right = find(100, 2);
    assert_eq!(left, right);
}

fn main() {
    verify();

    notify(&format!("Rattle\t{}", process::id()));
    let results = find(UPPER_BOUND, PREFIX);
    notify("stop");

    println!("{:?}", results);
}
