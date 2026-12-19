// The benchmark's driver. The codec itself is in `codec.rt`, in plain Rattle,
// and is proved to meet the specification in `specs/Lib.antt`.

mod codec;

use std::io::Write;
use std::net::{Ipv4Addr, TcpStream};
use std::time::Instant;
use std::{process, str};

const STR_SIZE: usize = 131_072;
const TRIES: usize = 8192;

fn notify(msg: &str) {
    if let Ok(mut stream) = TcpStream::connect((Ipv4Addr::LOCALHOST, 9001)) {
        _ = stream.write_all(msg.as_bytes());
    }
}

fn main() {
    for [src, dst] in [["hello", "aGVsbG8="], ["world", "d29ybGQ="]] {
        let encoded = codec::encode(src.as_bytes());
        assert_eq!(encoded, dst.as_bytes());

        let decoded = codec::decode(dst.as_bytes()).unwrap();
        assert_eq!(decoded, src.as_bytes());
    }

    let input = vec![b'a'; STR_SIZE];
    let output = codec::encode(&input);
    let str3 = codec::decode(&output).unwrap();

    notify(&format!("Rattle\t{}", process::id()));

    let time_start = Instant::now();
    let mut sum_encoded = 0;
    for _ in 0..TRIES {
        sum_encoded += codec::encode(&input).len();
    }
    let t_encoded = time_start.elapsed().as_secs_f32();

    let t1_start = Instant::now();
    let mut sum_decoded = 0;
    for _ in 0..TRIES {
        sum_decoded += codec::decode(&output).unwrap().len();
    }
    let t_decoded = t1_start.elapsed().as_secs_f32();

    notify("stop");

    println!(
        "encode {}... to {}...: {}, {}",
        str::from_utf8(&input[..4]).unwrap(),
        str::from_utf8(&output[..4]).unwrap(),
        sum_encoded,
        t_encoded
    );

    println!(
        "decode {}... to {}...: {}, {}",
        str::from_utf8(&output[..4]).unwrap(),
        str::from_utf8(&str3[..4]).unwrap(),
        sum_decoded,
        t_decoded
    );
}
