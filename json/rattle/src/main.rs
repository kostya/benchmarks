// The benchmark's driver. The parser is in `json.rt`, in plain Rattle, and is
// proved never to panic, whatever its input.

mod json;

use std::fmt::{self, Display, Formatter};
use std::io::Write;
use std::net::{Ipv4Addr, TcpStream};
use std::{fs, process};

fn notify(msg: &str) {
    if let Ok(mut stream) = TcpStream::connect((Ipv4Addr::LOCALHOST, 9001)) {
        _ = stream.write_all(msg.as_bytes());
    }
}

#[derive(Debug, PartialEq)]
struct Coordinate {
    x: f64,
    y: f64,
    z: f64,
}

impl Display for Coordinate {
    fn fmt(&self, formatter: &mut Formatter<'_>) -> fmt::Result {
        write!(
            formatter,
            "Coordinate {{ x: {:e}, y: {:e}, z: {} }}",
            self.x, self.y, self.z
        )
    }
}

fn calc(content: &str) -> Coordinate {
    let Ok(value) = json::parse(content) else {
        panic!("invalid JSON");
    };

    let coordinates = value.get("coordinates").unwrap().as_array().unwrap();

    let len = coordinates.len() as f64;
    let mut x = 0_f64;
    let mut y = 0_f64;
    let mut z = 0_f64;

    for coord in coordinates.iter() {
        x += coord.get("x").unwrap().as_f64().unwrap();
        y += coord.get("y").unwrap().as_f64().unwrap();
        z += coord.get("z").unwrap().as_f64().unwrap();
    }

    Coordinate {
        x: x / len,
        y: y / len,
        z: z / len,
    }
}

fn main() {
    let right = Coordinate {
        x: 2.0,
        y: 0.5,
        z: 0.25,
    };
    for v in &[
        r#"{"coordinates":[{"x":2.0,"y":0.5,"z":0.25}]}"#,
        r#"{"coordinates":[{"y":0.5,"x":2.0,"z":0.25}]}"#,
    ] {
        let left = calc(v);
        assert_eq!(left, right);
    }

    let content = fs::read_to_string("/tmp/1.json").unwrap_or_default();

    notify(&format!("Rattle\t{}", process::id()));
    let results = calc(&content);
    notify("stop");

    println!("{}", results);
}
