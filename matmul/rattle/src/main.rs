// The benchmark's driver. The matrices are made and multiplied in
// `matrix.rt`, in plain Rattle, which is proved to compute exactly what
// `specs/Lib.antt` describes.

mod matrix;

use std::io::Write;
use std::net::{Ipv4Addr, TcpStream};
use std::{env, process};

fn notify(msg: &str) {
    if let Ok(mut stream) = TcpStream::connect((Ipv4Addr::LOCALHOST, 9001)) {
        _ = stream.write_all(msg.as_bytes());
    }
}

fn calc(n: usize) -> f64 {
    f64::from_bits(matrix::calc(n).to_bits())
}

fn main() {
    let n = env::args()
        .nth(1)
        .and_then(|x| x.parse::<usize>().ok())
        .unwrap_or(100);

    let left = calc(101);
    let right = -18.67;
    assert!((left - right).abs() <= 0.1, "{} != {}", left, right);

    notify(&format!("Rattle\t{}", process::id()));
    let results = calc(n);
    notify("stop");

    println!("{}", results);
}
