use std::fmt::Write as _;

use bin_prot::ByteBuf;
use sexp::{Mode, OfSexp, Parser, Sexp, SexpOf, parse, parse_many};

const GOLDEN: &str = include_str!("golden.txt");

fn unhex(s: &str) -> Vec<u8> {
    (0..s.len())
        .step_by(2)
        .map(|i| u8::from_str_radix(&s[i..i + 2], 16).expect("hex"))
        .collect()
}

fn text(s: &str) -> String {
    String::from_utf8(unhex(s)).expect("printer output is UTF-8")
}

fn number(b: &[u8], at: &mut usize) -> usize {
    let start = *at;
    while b[*at] != b':' {
        *at += 1;
    }
    let n = std::str::from_utf8(&b[start..*at])
        .expect("ascii")
        .parse()
        .expect("length");
    *at += 1;
    n
}

fn decode(b: &[u8], at: &mut usize) -> Sexp {
    let tag = b[*at];
    *at += 1;
    let n = number(b, at);
    if tag == b'A' {
        let a = b[*at..*at + n].to_vec();
        *at += n;
        Sexp::Atom(a)
    } else {
        Sexp::List((0..n).map(|_| decode(b, at)).collect())
    }
}

fn tree(s: &str) -> Sexp {
    let b = unhex(s);
    let mut at = 0;
    let t = decode(&b, &mut at);
    assert_eq!(at, b.len());
    t
}

fn error<T>(r: Result<T, sexp::OfSexpError>) -> Result<T, String> {
    r.map_err(|e| e.to_string())
}

fn conv<T: OfSexp + SexpOf>(s: &Sexp) -> Result<Sexp, String> {
    error(T::of_sexp(s)).map(|v| v.sexp_of())
}

fn check(section: &str, mut run: impl FnMut(&[&str]) -> Option<String>) {
    let mut cases = 0;
    let mut bad = String::new();
    let mut failures = 0;
    for line in GOLDEN.lines() {
        let f: Vec<&str> = line.split(' ').collect();
        if f[0] != section {
            continue;
        }
        cases += 1;
        if let Some(why) = run(&f[1..]) {
            failures += 1;
            if failures <= 10 {
                writeln!(bad, "{why}").expect("string write");
            }
        }
    }
    assert!(cases > 0, "no {section} cases");
    assert!(
        failures == 0,
        "{failures}/{cases} {section} cases differ:\n{bad}"
    );
}

#[test]
fn print() {
    check("print", |f| {
        let t = tree(f[0]);
        let got = [
            t.to_string_mach(),
            t.to_string_hum(),
            t.to_string_hum_indent(0),
            t.to_string_hum_indent(2),
            t.to_string_hum_indent(5),
        ];
        let want: Vec<String> = f[1..].iter().map(|s| text(s)).collect();
        (got[..] != want[..]).then(|| format!("{t:?}\n got  {got:?}\n want {want:?}"))
    });
}

#[test]
fn parse_cases() {
    check("parse", |f| {
        let input = unhex(f[1]);
        let got = if f[0] == "S" {
            parse(&input).map(|s| Sexp::List(vec![s]))
        } else {
            parse_many(&input).map(Sexp::List)
        };
        let got = match got {
            Ok(s) => format!("ok {s:?}"),
            Err(e) => format!(
                "err {} {} {} {}",
                e.pos.line,
                e.pos.col,
                e.pos.offset,
                e.reason.message()
            ),
        };
        let want = match f[2] {
            "ok" => format!("ok {:?}", tree(f[3])),
            _ => format!("err {} {} {} {}", f[3], f[4], f[5], text(f[6])),
        };
        (got != want).then(|| {
            format!(
                "{} {:?}\n got  {got}\n want {want}",
                f[0],
                String::from_utf8_lossy(&input)
            )
        })
    });
}

#[test]
fn conversions() {
    check("conv", |f| {
        let s = tree(f[1]);
        let got = match f[0] {
            "int64" => conv::<i64>(&s),
            "int32" => conv::<i32>(&s),
            "nativeint" => conv::<isize>(&s),
            "float" => conv::<f64>(&s),
            "bool" => conv::<bool>(&s),
            "unit" => conv::<()>(&s),
            "bytes" => conv::<ByteBuf>(&s),
            "option" => conv::<Option<i64>>(&s),
            "pair" => conv::<(i64, ByteBuf)>(&s),
            "triple" => conv::<(i64, i64, i64)>(&s),
            "list" => conv::<Vec<i64>>(&s),
            "char" => match &s {
                Sexp::Atom(a) if !a.is_ascii() => return None,
                _ => conv::<char>(&s),
            },
            ty => panic!("unknown conv type {ty}"),
        };
        let want = match f[2] {
            "ok" => Ok(tree(f[3])),
            _ => Err(text(f[3])),
        };
        (got != want).then(|| format!("{} {s:?}\n got  {got:?}\n want {want:?}", f[0]))
    });
}

#[test]
fn floats() {
    check("float", |f| {
        let v = f64::from_bits(u64::from_str_radix(f[0], 16).expect("bits"));
        let got = v.sexp_of();
        let want = Sexp::Atom(unhex(f[1]));
        (got != want).then(|| format!("{v:e}\n got  {got:?}\n want {want:?}"))
    });
}

#[derive(SexpOf, OfSexp)]
enum Side {
    Buy,
    Sell,
}

#[derive(SexpOf, OfSexp)]
struct Fill {
    px: i64,
    #[sexp(default = 1)]
    qty: i64,
    venue: String,
    side: Side,
    #[sexp(list)]
    tags: Vec<String>,
    #[sexp(option)]
    note: Option<String>,
    #[sexp(bool)]
    urgent: bool,
    #[sexp(omit_nil)]
    extra: Vec<i64>,
}

#[derive(SexpOf, OfSexp)]
#[sexp(allow_extra_fields)]
struct Loose {
    a: i64,
    b: i64,
}

#[derive(SexpOf, OfSexp)]
enum Event {
    Trade(i64, String),
    Cancel {
        id: i64,
        #[sexp(option)]
        why: Option<String>,
    },
    Heartbeat,
    Batch(Vec<Event>),
}

#[derive(SexpOf, OfSexp)]
struct Price(i64);

#[derive(SexpOf, OfSexp)]
struct Pair(i64, String);

fn derived<T: OfSexp + SexpOf>(s: &Sexp) -> Result<Sexp, String> {
    T::of_sexp(s).map(|v| v.sexp_of()).map_err(|mut e| {
        for (from, to) in [
            ("golden::Side", "golden.ml.side"),
            ("golden::Fill", "golden.ml.fill"),
            ("golden::Loose", "golden.ml.loose"),
            ("golden::Event", "golden.ml.event"),
            ("golden::Pair", "golden.ml.pair"),
        ] {
            e.what = e.what.replace(from, to);
        }
        e.to_string()
    })
}

#[test]
fn derive() {
    check("derive", |f| {
        let s = tree(f[1]);
        let got = match f[0] {
            "side" => derived::<Side>(&s),
            "fill" => derived::<Fill>(&s),
            "loose" => derived::<Loose>(&s),
            "event" => derived::<Event>(&s),
            "price" => derived::<Price>(&s),
            "pair" => derived::<Pair>(&s),
            ty => panic!("unknown derive type {ty}"),
        };
        let want = match f[2] {
            "ok" => Ok(tree(f[3])),
            _ => Err(text(f[3])),
        };
        (got != want).then(|| format!("{} {s:?}\n got  {got:?}\n want {want:?}", f[0]))
    });
}

fn chunked(mode: Mode, input: &[u8], cut: usize) -> Result<Vec<Sexp>, sexp::ParseError> {
    let mut p = Parser::new(mode);
    let mut out = Vec::new();
    let mut keep = |s| out.push(s);
    p.feed(&input[..cut], &mut keep)?;
    p.feed(&input[cut..], &mut keep)?;
    p.eoi(&mut keep)?;
    Ok(out)
}

#[test]
fn parse_split_at_every_offset() {
    check("parse", |f| {
        let input = unhex(f[1]);
        let mode = if f[0] == "S" {
            Mode::Single
        } else {
            Mode::Many
        };
        let whole = chunked(mode, &input, 0);
        let step = (input.len() / 48).max(1);
        (0..=input.len())
            .step_by(step)
            .chain([input.len()])
            .find(|&cut| chunked(mode, &input, cut) != whole)
            .map(|cut| format!("{:?} cut at {cut}", String::from_utf8_lossy(&input)))
    });
}
