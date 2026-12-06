use bin_prot::{from_slice, to_vec};
use expect_test::expect;
use sexp::{OfSexp, Sexp, SexpOf, message, parse, parse_many};

#[derive(SexpOf, OfSexp)]
enum Side {
    Buy,
    Sell,
}

#[derive(SexpOf, OfSexp)]
struct Order {
    id: i64,
    side: Side,
    px: f64,
    qty: i64,
    #[sexp(option)]
    venue: Option<String>,
    #[sexp(bool)]
    post_only: bool,
}

fn print() {
    let s = parse(b"(config (hosts (alpha.example.com beta.example.com gamma.example.com)) (port 7031) (retry ((initial 1s) (max 30s) (jitter 0.2))) (banner \"line one\nline two\"))").expect("parses");
    println!("{s}");
    println!("{s:#}");
    println!("{}", s.to_string_hum_indent(2));
    expect!(
        r#"(config(hosts(alpha.example.com beta.example.com gamma.example.com))(port 7031)(retry((initial 1s)(max 30s)(jitter 0.2)))(banner"line one\nline two"))
(config (hosts (alpha.example.com beta.example.com gamma.example.com))
 (port 7031) (retry ((initial 1s) (max 30s) (jitter 0.2)))
 (banner  "line one\
         \nline two"))
(config (hosts (alpha.example.com beta.example.com gamma.example.com))
  (port 7031) (retry ((initial 1s) (max 30s) (jitter 0.2)))
  (banner  "line one\
          \nline two"))"#
    );
}

fn errors() {
    for input in [
        "(a b",
        "a)",
        "\"abc\\x4\"",
        "#| open",
        "a b",
        "",
        "#;",
        "(a #| |# b) c",
    ] {
        match parse(input.as_bytes()) {
            Ok(s) => println!("{input:?} -> {s}"),
            Err(e) => println!("{input:?} -> {e}"),
        }
    }
    println!("{:?}", parse_many(b"a (b) ; c\n\"d\" #;e f"));
    expect!(
        r##"
        "(a b" -> line 1, character 4: unclosed parentheses at end of input
        "a)" -> line 1, character 1: unexpected character: ')'
        "\"abc\\x4\"" -> line 1, character 7: unterminated hexadecimal escape sequence
        "#| open" -> line 1, character 7: unterminated block comment
        "a b" -> line 1, character 2: s-expression followed by data
        "" -> line 1, character 0: no s-expression found in input
        "#;" -> line 1, character 2: unterminated sexp comment
        "(a #| |# b) c" -> line 1, character 12: s-expression followed by data
        Ok([a, (b), d, f])
        "##
    );
}

fn derive() {
    let o = Order {
        id: 7,
        side: Side::Buy,
        px: 101.25,
        qty: 300,
        venue: None,
        post_only: true,
    };
    let s = o.sexp_of();
    println!("{s}");
    let back = Order::of_sexp(&s).expect("round trips");
    println!("{} {}", back.id, back.post_only);
    for bad in [
        "((id 7) (side Buy) (px 1) (qty 1) (qty 2))",
        "((id 7) (side Hold) (px 1) (qty 1))",
        "((id 7) (side buy) (px 1.5) (qty x) (post_only))",
        "((id 7) (px 1) (qty 1) (colour red))",
        "((id 7) (side sell) (px 1) (qty 1) (post_only true))",
    ] {
        match Order::of_sexp(&parse(bad.as_bytes()).expect("parses")) {
            Ok(o) => println!("ok {}", o.sexp_of()),
            Err(e) => println!("{e}"),
        }
    }
    expect!(
        r#"((id 7)(side Buy)(px 101.25)(qty 300)(post_only))
7 true
(Sexplib.Conv.Of_sexp_error
  (Failure "transcript::Order_of_sexp: duplicate fields: qty")
  ((id 7) (side Buy) (px 1) (qty 1) (qty 2)))
(Sexplib.Conv.Of_sexp_error
  (Failure "transcript::Side_of_sexp: unexpected variant constructor") Hold)
(Sexplib.Conv.Of_sexp_error
  (Failure "int64_of_sexp: (Failure Int64.of_string)") x)
(Sexplib.Conv.Of_sexp_error
  (Failure "transcript::Order_of_sexp: extra fields: colour")
  ((id 7) (px 1) (qty 1) (colour red)))
(Sexplib.Conv.Of_sexp_error
  (Failure
    "transcript::Order_of_sexp: record conversion: a [sexp.bool] field was given a payload.")
  ((id 7) (side sell) (px 1) (qty 1) (post_only true)))"#
    );
}

fn messages() {
    let m = message!(
        "order rejected",
        id = 7i64,
        reason = "price band",
        limit = (100.0f64, 102.5f64)
    );
    println!("{m:#}");
    expect!(r#"("order rejected" (id 7) (reason "price band") (limit (100 102.5)))"#);
}

fn deep() {
    let n = 1_000_000;
    let mut text = vec![b'('; n];
    text.push(b'x');
    text.extend(std::iter::repeat_n(b')', n));
    let s = parse(&text).expect("parses");
    println!("{}", s.to_string_mach().len());
    drop(s);
    let mut nested = Sexp::atom("x");
    for _ in 0..512 {
        nested = Sexp::List(vec![nested]);
    }
    let bytes = to_vec(&nested);
    println!("{} {}", bytes.len(), from_slice::<Sexp>(&bytes).is_ok());
    expect!(
        r"
        2000001
        1027 true
        "
    );
}

expect_test::main!(print, errors, derive, messages, deep);
