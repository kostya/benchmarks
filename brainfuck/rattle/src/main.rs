// The benchmark's driver. The parser and interpreter are in `interp.rt`, in
// plain Rattle, and are proved never to panic.

mod interp;

use interp::{Printer, Tape};
use std::io::{self, Write};
use std::net::{Ipv4Addr, TcpStream};
use std::{env, fs, process};

fn notify(msg: &str) {
    if let Ok(mut stream) = TcpStream::connect((Ipv4Addr::LOCALHOST, 9001)) {
        _ = stream.write_all(msg.as_bytes());
    }
}

fn run<W: Write>(code: &[u8], printer: &mut Printer<W>) {
    let mut pos = 0;
    let program = interp::parse(code, &mut pos);
    let mut tape = Tape::new();
    if interp::run(&program, &mut tape, printer).is_err() {
        panic!("the program failed");
    }
}

fn verify() {
    let source = "++++++++[>++++[>++>+++>+++>+<<<<-]>+>+>->>+[<]<-]>>.>\
                  ---.+++++++..+++.>>.<-.<.+++.------.--------.>>+.>++.";
    let mut left = Printer::new(io::sink(), true);
    run(source.as_bytes(), &mut left);
    let mut right = Printer::new(io::sink(), true);
    for &byte in b"Hello World!\n" {
        assert!(right.print(byte as i32).is_ok());
    }
    assert_eq!(left.checksum(), right.checksum());
}

fn main() {
    verify();
    let source = fs::read(env::args().nth(1).unwrap()).unwrap_or_default();
    let mut printer = Printer::new(io::stdout().lock(), env::var("QUIET").is_ok());

    notify(&format!("Rattle\t{}", process::id()));
    run(&source, &mut printer);
    notify("stop");

    if printer.is_quiet() {
        println!("Output checksum: {}", printer.checksum());
    }
}
