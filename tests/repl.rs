#![cfg(not(feature = "async"))]

use std::{
    io::Write,
    process::{Command, Stdio},
};

#[test]
fn the_repl_reads_an_expression_of_two_lines() {
    let mut repl = Command::new(env!("CARGO_BIN_EXE_scheme-rs"))
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .spawn()
        .unwrap();
    let mut input = repl.stdin.take().unwrap();
    input.write_all(b"(+ 1\n   2)\n").unwrap();
    drop(input);
    let output = repl.wait_with_output().unwrap();
    assert!(output.status.success());
    assert!(
        matches!(
            str::from_utf8(&output.stdout),
            Ok("$1 = 3\n" | "> $1 = 3\n> ")
        ),
        "unexpected stdout: {:?}",
        String::from_utf8_lossy(&output.stdout)
    );
}
