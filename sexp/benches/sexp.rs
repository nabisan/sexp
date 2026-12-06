use std::hint::black_box;
use std::io::Write as _;
use std::time::{Duration, Instant};

use sexp::{OfSexp, Sexp, SexpOf, parse_many};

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
    venue: String,
    #[sexp(option)]
    note: Option<String>,
}

fn corpus() -> Vec<u8> {
    let mut out = Vec::new();
    let mut x: u64 = 0x9e37_79b9_7f4a_7c15;
    for id in 0..100_000 {
        x ^= x << 13;
        x ^= x >> 7;
        x ^= x << 17;
        let side = if x & 1 == 0 { "Buy" } else { "Sell" };
        let px = f64::from(u32::try_from(x % 100_000).expect("small")) / 100.0;
        let note = if x.is_multiple_of(5) {
            " (note \"crossed spread; re-priced\")"
        } else {
            ""
        };
        writeln!(
            out,
            "((id {id}) (side {side}) (px {px}) (qty {}) (venue XNAS){note})",
            x % 1000
        )
        .expect("vec write");
    }
    out
}

fn best(mut f: impl FnMut()) -> Duration {
    (0..7)
        .map(|_| {
            let t = Instant::now();
            f();
            t.elapsed()
        })
        .min()
        .expect("runs")
}

fn report(name: &str, bytes: usize, spent: Duration) {
    let tenths = bytes as u128 * 10_000 / spent.as_nanos();
    println!("{name:<16} {:>6}.{} MB/s", tenths / 10, tenths % 10);
}

fn per_record(name: &str, n: usize, spent: Duration) {
    let tenths = spent.as_nanos() * 10 / n as u128;
    println!("{name:<16} {:>6}.{} ns/record", tenths / 10, tenths % 10);
}

fn main() {
    let text = corpus();
    if let Some(path) = std::env::args().nth(1).filter(|a| !a.starts_with('-')) {
        std::fs::write(path, &text).expect("write corpus");
    }
    let sexps = parse_many(&text).expect("parses");
    report(
        "parse_many",
        text.len(),
        best(|| drop(black_box(parse_many(black_box(&text))))),
    );
    let mach: usize = sexps.iter().map(|s| s.to_string_mach().len()).sum();
    report(
        "to_string_mach",
        mach,
        best(|| {
            for s in &sexps {
                black_box(s.to_string_mach());
            }
        }),
    );
    let hum: usize = sexps.iter().map(|s| s.to_string_hum().len()).sum();
    report(
        "to_string_hum",
        hum,
        best(|| {
            for s in &sexps {
                black_box(s.to_string_hum());
            }
        }),
    );
    let n = sexps.len();
    let spent = best(|| {
        for s in &sexps {
            black_box(Order::of_sexp(s).expect("converts"));
        }
    });
    per_record("Order::of_sexp", n, spent);
    let orders: Vec<Order> = sexps
        .iter()
        .map(|s| Order::of_sexp(s).expect("converts"))
        .collect();
    let spent = best(|| {
        for o in &orders {
            black_box(o.sexp_of());
        }
    });
    per_record("Order::sexp_of", n, spent);
    black_box(Sexp::atom("done"));
}
