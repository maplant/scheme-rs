// The procedures of a port, and the procedures that get a port of a file.
#![cfg(not(feature = "async"))]

use std::{
    env::temp_dir,
    fs,
    panic::{AssertUnwindSafe, catch_unwind},
    process,
    sync::{
        atomic::{AtomicBool, Ordering},
        mpsc::channel,
    },
    thread::spawn,
    time::Duration,
};

use scheme_rs::{
    env::TopLevelEnvironment,
    ports::{BufferMode, IntoPort, Port, ReadFn, RootedPort},
    runtime::Runtime,
};

const LIMIT: Duration = Duration::from_secs(20);

/// What `code` returns, as text. Another thread runs it, because it can hang.
fn eval(code: &str) -> String {
    let code = format!("(import (rnrs)) {code}");
    let (tx, rx) = channel();
    spawn(move || {
        let env = TopLevelEnvironment::new_repl();
        let text = match env.eval(&mut Runtime::handle().mutator(), true, &code) {
            Ok(values) => format!("{values:?}"),
            Err(err) => err.to_string(),
        };
        tx.send(text)
    });
    rx.recv_timeout(LIMIT).expect("the code hangs")
}

#[test]
fn an_escape_leaves_the_procedure_of_a_file_port() {
    let path = temp_dir().join(format!("scheme-rs-escape-{}", process::id()));
    fs::write(&path, "(1 2) 3").unwrap();
    let file = format!("{:?}", path.to_str().unwrap());
    let results = [
        format!(
            "(call/cc (lambda (k) (call-with-input-file {file} (lambda (port) (k (read port))))))"
        ),
        format!("(call/cc (lambda (k) (with-input-from-file {file} (lambda () (k (read))))))"),
        format!("(call-with-input-file {file} (lambda (port) (values (read port) (read port))))"),
        format!("(with-input-from-file {file} (lambda () (read) (read)))"),
        format!(
            "(begin
               (call-with-output-file {file} (lambda (port) (write '(4 5) port)))
               (call-with-input-file {file} read))"
        ),
        format!(
            "(begin
               (with-output-to-file {file} (lambda () (display \"(6 7)\")))
               (with-input-from-file {file} read))"
        ),
    ]
    .map(|code| eval(&code));
    fs::remove_file(&path).unwrap();
    assert_eq!(
        results,
        [
            "[(1 2)]",
            "[(1 2)]",
            "[(1 2), 3]",
            "[3]",
            "[(4 5)]",
            "[(6 7)]"
        ]
    );
}

/// The messages of two uses of `port`, whose procedures all have the body `inner`.
fn messages(outer: &str, inner: &str) -> String {
    eval(&format!(
        "(define (use-itself . _) {inner} 1)
         (define port
           (let ((binary (make-custom-binary-input/output-port
                          \"port\" use-itself use-itself use-itself use-itself use-itself)))
             (put-u8 binary 65)
             (transcoded-port binary (make-transcoder (utf-8-codec)))))
         (define-syntax message
           (syntax-rules ()
             ((_ body) (guard (e (#t (condition-message e))) body 'none))))
         (let* ((first (message {outer})) (second (message {outer})))
           (list first second))"
    ))
}

const ERROR: &str = "a procedure of a port cannot use the port";

#[test]
fn reentrant_port_procedures_raise() {
    for outer in [
        "(get-char port)",
        "(flush-output-port port)",
        "(port-position port)",
        "(set-port-position! port 0)",
    ] {
        let expected = format!("[(\"{ERROR}\" \"{ERROR}\")]");
        assert_eq!(messages(outer, "(get-char port)"), expected, "{outer}");
    }
    // The port is closed after the first error.
    let expected = format!("[(\"{ERROR}\" none)]");
    assert_eq!(messages("(close-port port)", "(get-char port)"), expected);

    let close_code = "
        (define port
          (make-custom-binary-input-port
            \"port\" (lambda _ 0) #f #f (lambda () (close-port port))))
        (guard (e (#t (condition-message e))) (close-port port))";
    assert_eq!(eval(close_code), format!("[\"{ERROR}\"]"));

    let empty_buf_code = |outer: &str| {
        format!(
            "(define (use-itself . _) (get-u8 port) 1)
             (define port
               (make-custom-binary-input/output-port
                 \"port\" use-itself use-itself use-itself use-itself use-itself))
             (define (message)
               (guard (e (#t (condition-message e))) {outer} 'none))
             (let* ((first (message)) (second (message))) (list first second))"
        )
    };
    for outer in [
        "(get-u8 port)",
        "(lookahead-u8 port)",
        "(set-port-position! port 0)",
    ] {
        let expected = format!("[(\"{ERROR}\" \"{ERROR}\")]");
        assert_eq!(eval(&empty_buf_code(outer)), expected, "{outer}");
    }
}

#[test]
fn no_operation_can_use_the_port_of_the_procedure() {
    for inner in [
        "(get-u8 port)",
        "(get-char port)",
        "(put-u8 port 0)",
        "(flush-output-port port)",
        "(port-position port)",
        "(close-port port)",
    ] {
        let messages = messages("(flush-output-port port)", inner);
        assert_eq!(messages.matches(ERROR).count(), 2, "{inner}: {messages}");
    }
}

#[test]
fn a_procedure_uses_another_port() {
    let code = "
        (define next 0)
        (define source
          (make-custom-binary-input-port
            \"source\"
            (lambda (bv start count)
              (set! next (+ next 1))
              (cond ((> next 2) 0)
                    (else (bytevector-u8-set! bv start next) 1)))
            #f #f #f))
        (define port
          (make-custom-binary-input-port
            \"port\"
            (lambda (bv start count)
              (let ((byte (get-u8 source)))
                (cond ((eof-object? byte) 0)
                      (else (bytevector-u8-set! bv start (+ byte 10)) 1))))
            #f #f #f))
        (let* ((a (get-u8 port)) (b (get-u8 port)) (c (get-u8 port)))
          (list a b (eof-object? c)))";
    assert_eq!(eval(code), "[(11 12 #t)]");
}

#[test]
fn a_read_procedure_that_shortens_the_bytevector_raises() {
    let code = "
        (define port
          (make-custom-binary-input-port
            \"port\" (lambda (bv start count) (bytevector-take! bv) 1) #f #f #f))
        (guard (e (#t (list (i/o-read-error? e) (condition-message e)))) (get-u8 port))";
    assert_eq!(
        eval(code),
        "[(#t \"read procedure made its bytevector shorter\")]"
    );
}

struct Panics(AtomicBool);

impl IntoPort for Panics {
    fn read_fn() -> Option<ReadFn> {
        Some(Box::new(|any, _| {
            let this = any.downcast_mut::<Self>().unwrap();
            if !this.0.swap(true, Ordering::Relaxed) {
                panic!("the reader panics");
            }
            Ok(0)
        }))
    }
}

#[test]
fn a_port_whose_reader_panicked_does_not_hang() {
    let (tx, rx) = channel();
    spawn(move || {
        let mut m = Runtime::handle().mutator();
        let port = m.enter(|scope| {
            let port = Port::new(
                scope,
                "panics",
                Panics(AtomicBool::new(false)),
                BufferMode::Block,
                None,
            );
            RootedPort::new(scope, port)
        });
        catch_unwind(AssertUnwindSafe(|| port.get_u8(&mut m))).unwrap_err();
        tx.send(port.get_u8(&mut m))
    });
    let res = rx.recv_timeout(LIMIT).expect("the second use hangs");
    assert_eq!(res.unwrap(), None);
}
