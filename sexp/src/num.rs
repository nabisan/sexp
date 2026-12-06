use std::fmt;

// Integer literals: [-+]? (0[xXoObBuU])? digit (digit | _)*.

struct Digits<'a> {
    negative: bool,
    base: u32,
    unsigned: bool,
    body: &'a [u8],
}

fn split(s: &[u8]) -> Digits<'_> {
    let (negative, s) = match s.first() {
        Some(b'-') => (true, &s[1..]),
        Some(b'+') => (false, &s[1..]),
        _ => (false, s),
    };
    let (base, unsigned, body) = match s {
        [b'0', b'x' | b'X', rest @ ..] => (16, false, rest),
        [b'0', b'o' | b'O', rest @ ..] => (8, false, rest),
        [b'0', b'b' | b'B', rest @ ..] => (2, false, rest),
        [b'0', b'u' | b'U', rest @ ..] => (10, true, rest),
        _ => (10, false, s),
    };
    Digits {
        negative,
        base,
        unsigned,
        body,
    }
}

fn magnitude(d: &Digits<'_>) -> Option<u128> {
    let mut it = d.body.iter();
    let first = char::from(*it.next()?).to_digit(d.base)?;
    let mut v = u128::from(first);
    for &c in it {
        if c == b'_' {
            continue;
        }
        let x = char::from(c).to_digit(d.base)?;
        v = v
            .checked_mul(u128::from(d.base))?
            .checked_add(u128::from(x))?;
    }
    Some(v)
}

// Signed decimal is range checked; other bases and 0u wrap.
fn plain_decimal(s: &[u8]) -> Option<i64> {
    let (negative, d) = match s.first()? {
        b'-' => (true, &s[1..]),
        _ => (false, s),
    };
    if d.is_empty() || d.len() > 18 || !d.iter().all(u8::is_ascii_digit) {
        return None;
    }
    let v = d.iter().fold(0i64, |v, &c| v * 10 + i64::from(c - b'0'));
    Some(if negative { -v } else { v })
}

pub(crate) fn int_literal(s: &[u8], bits: u32) -> Option<i64> {
    if let Some(v) = plain_decimal(s) {
        let half = 1i64 << (bits - 1).min(62);
        return (bits == 64 || (-half..half).contains(&v)).then_some(v);
    }
    let d = split(s);
    let v = magnitude(&d)?;
    let half = 1u128 << (bits - 1);
    if d.base == 10 && !d.unsigned {
        if v > half || (!d.negative && v >= half) {
            return None;
        }
    } else if v >= 1u128 << bits {
        return None;
    }
    let v = u64::try_from(v).ok()?;
    let v = if d.negative { v.wrapping_neg() } else { v };
    let shift = 64 - bits;
    Some((v.cast_signed() << shift) >> shift)
}

pub(crate) fn wide_int(s: &[u8]) -> Option<(bool, u128)> {
    let d = split(s);
    if d.unsigned {
        return None;
    }
    Some((d.negative, magnitude(&d)?))
}

fn is_space(c: u8) -> bool {
    matches!(c, b' ' | b'\t' | b'\n' | b'\x0b' | b'\x0c' | b'\r')
}

fn hex_float(text: &[u8]) -> Option<f64> {
    let (negative, text) = match text.first() {
        Some(b'-') => (true, &text[1..]),
        Some(b'+') => (false, &text[1..]),
        _ => (false, text),
    };
    let body = text
        .strip_prefix(b"0x")
        .or_else(|| text.strip_prefix(b"0X"))?;
    let mut mant: u64 = 0;
    let mut exp: i64 = 0;
    let mut sticky = false;
    let mut digits = 0;
    let mut dot = false;
    let mut at = body.len();
    for (k, &c) in body.iter().enumerate() {
        if c == b'.' && !dot {
            dot = true;
            continue;
        }
        let Some(x) = char::from(c).to_digit(16) else {
            at = k;
            break;
        };
        digits += 1;
        if mant >> 60 == 0 {
            mant = mant << 4 | u64::from(x);
            if dot {
                exp -= 4;
            }
        } else {
            sticky |= x != 0;
            if !dot {
                exp += 4;
            }
        }
    }
    if digits == 0 {
        return None;
    }
    if let Some((&p, rest)) = body[at..].split_first() {
        if !matches!(p, b'p' | b'P') {
            return None;
        }
        let e = std::str::from_utf8(rest).ok()?;
        if e.is_empty() || e == "+" {
            return None;
        }
        exp = exp.checked_add(e.parse::<i64>().ok()?)?;
    }
    if sticky {
        mant |= 1;
    }
    let hi = u32::try_from(mant >> 32).expect("high word");
    let lo = u32::try_from(mant & 0xffff_ffff).expect("low word");
    let mut f = f64::from(hi) * 4_294_967_296.0 + f64::from(lo);
    let mut left = exp.clamp(-2200, 2200);
    while left != 0 {
        let step = left.clamp(-1000, 1000);
        f *= 2f64.powi(i32::try_from(step).expect("bounded"));
        left -= step;
    }
    Some(if negative { -f } else { f })
}

enum Float<'a> {
    Hex(f64),
    Dec(&'a str),
}

// Underscores dropped and leading space skipped; the rest must parse as a float.
fn float_text(clean: &[u8]) -> Option<Float<'_>> {
    let start = clean.iter().position(|&c| !is_space(c))?;
    let t = &clean[start..];
    let body = t
        .strip_prefix(b"-")
        .or_else(|| t.strip_prefix(b"+"))
        .unwrap_or(t);
    if body.starts_with(b"0x") || body.starts_with(b"0X") {
        return hex_float(t).map(Float::Hex);
    }
    std::str::from_utf8(t).ok().map(Float::Dec)
}

pub(crate) fn float_literal(s: &[u8]) -> Option<f64> {
    let owned: Vec<u8>;
    let clean = if s.contains(&b'_') {
        owned = s.iter().copied().filter(|&c| c != b'_').collect();
        &owned[..]
    } else {
        s
    };
    match float_text(clean)? {
        Float::Hex(v) => Some(v),
        Float::Dec(t) => t.parse().ok(),
    }
}

pub(crate) fn f32_literal(s: &[u8]) -> Option<f32> {
    let clean: Vec<u8> = s.iter().copied().filter(|&c| c != b'_').collect();
    match float_text(&clean)? {
        Float::Hex(v) => format!("{v:e}").parse().ok(),
        Float::Dec(t) => t.parse().ok(),
    }
}

struct Stack {
    buf: [u8; 40],
    len: usize,
}

impl fmt::Write for Stack {
    fn write_str(&mut self, s: &str) -> fmt::Result {
        let end = self.len + s.len();
        self.buf
            .get_mut(self.len..end)
            .ok_or(fmt::Error)?
            .copy_from_slice(s.as_bytes());
        self.len = end;
        Ok(())
    }
}

struct Decimal {
    negative: bool,
    digits: [u8; 17],
    len: usize,
    exp: i64,
}

fn decimal(args: fmt::Arguments<'_>) -> Decimal {
    let mut s = Stack {
        buf: [0; 40],
        len: 0,
    };
    fmt::write(&mut s, args).expect("float fits");
    let text = &s.buf[..s.len];
    let e = text.iter().position(|&c| c == b'e').expect("exponent");
    let (negative, mant) = match &text[..e] {
        [b'-', m @ ..] => (true, m),
        m => (false, m),
    };
    let mut d = Decimal {
        negative,
        digits: [0; 17],
        len: 0,
        exp: std::str::from_utf8(&text[e + 1..])
            .expect("ascii")
            .parse()
            .expect("exponent digits"),
    };
    for &c in mant.iter().filter(|c| c.is_ascii_digit()) {
        d.digits[d.len] = c;
        d.len += 1;
    }
    while d.len > 1 && d.digits[d.len - 1] == b'0' {
        d.len -= 1;
    }
    d
}

fn push_digits(out: &mut String, d: &[u8]) {
    out.push_str(std::str::from_utf8(d).expect("digits"));
}

// printf %G with the trailing zeros already gone.
fn layout(d: &Decimal, prec: i64) -> String {
    let mut out = String::with_capacity(24);
    if d.negative {
        out.push('-');
    }
    let (digits, x) = (&d.digits[..d.len], d.exp);
    if x < -4 || x >= prec {
        push_digits(&mut out, &digits[..1]);
        if digits.len() > 1 {
            out.push('.');
            push_digits(&mut out, &digits[1..]);
        }
        out.push('E');
        out.push(if x < 0 { '-' } else { '+' });
        let a = x.unsigned_abs();
        if a < 10 {
            out.push('0');
        }
        out.push_str(&a.to_string());
    } else if x >= 0 {
        let whole = usize::try_from(x + 1).expect("non-negative");
        if whole < digits.len() {
            push_digits(&mut out, &digits[..whole]);
            out.push('.');
            push_digits(&mut out, &digits[whole..]);
        } else {
            push_digits(&mut out, digits);
            out.extend(std::iter::repeat_n('0', whole - digits.len()));
        }
    } else {
        out.push_str("0.");
        out.extend(std::iter::repeat_n(
            '0',
            usize::try_from(-x - 1).expect("positive"),
        ));
        push_digits(&mut out, digits);
    }
    out
}

fn special(v: f64) -> Option<String> {
    if v.is_nan() {
        Some("NAN".into())
    } else if v.is_infinite() {
        Some(if v < 0.0 { "-INF" } else { "INF" }.into())
    } else {
        None
    }
}

// For normal floats %.15G round-trips exactly when the shortest round-trip form has at most
// 15 digits, and then prints those digits. Subnormals lack the precision for that argument;
// they and everything else fall back to the %.17G form.
pub(crate) fn float_to_string(v: f64) -> String {
    if let Some(s) = special(v) {
        return s;
    }
    if v != 0.0 && v.abs() < f64::MIN_POSITIVE {
        let y = layout(&decimal(format_args!("{v:.14e}")), 15);
        if float_literal(y.as_bytes()) == Some(v) {
            return y;
        }
    } else {
        let d = decimal(format_args!("{v:e}"));
        if d.len <= 15 {
            return layout(&d, 15);
        }
    }
    layout(&decimal(format_args!("{v:.16e}")), 17)
}

fn percent_g(v: f64, prec: usize) -> String {
    layout(
        &decimal(format_args!("{:.*e}", prec - 1, v)),
        i64::try_from(prec).expect("small precision"),
    )
}

pub(crate) fn f32_to_string(v: f32) -> String {
    let w = f64::from(v);
    if let Some(s) = special(w) {
        return s;
    }
    (6..9)
        .map(|p| percent_g(w, p))
        .find(|y| y.parse::<f32>().ok() == Some(v))
        .unwrap_or_else(|| percent_g(w, 9))
}

#[cfg(test)]
mod tests {
    use super::{float_literal, float_to_string, int_literal, percent_g};

    #[test]
    fn shortest_matches_percent_g() {
        let mut x: u64 = 0x2545_f491_4f6c_dd1d;
        for _ in 0..300_000 {
            x ^= x << 13;
            x ^= x >> 7;
            x ^= x << 17;
            let v = f64::from_bits(if x.trailing_zeros() >= 2 { x >> 12 } else { x });
            if !v.is_finite() {
                continue;
            }
            let y = percent_g(v, 15);
            let want = if y.parse::<f64>().ok() == Some(v) {
                y
            } else {
                percent_g(v, 17)
            };
            assert_eq!(float_to_string(v), want, "{v:e}");
        }
    }

    #[test]
    fn ints_follow_the_runtime() {
        assert_eq!(int_literal(b"0x7fffffffffffffff", 63), Some(-1));
        assert_eq!(
            int_literal(b"4611686018427387903", 63),
            Some(4_611_686_018_427_387_903)
        );
        assert_eq!(int_literal(b"4611686018427387904", 63), None);
        assert_eq!(
            int_literal(b"-4611686018427387904", 63),
            Some(-4_611_686_018_427_387_904)
        );
        assert_eq!(int_literal(b"0xffffffffffffffff", 64), Some(-1));
        assert_eq!(int_literal(b"1_000", 64), Some(1000));
        assert_eq!(int_literal(b"_1", 64), None);
        assert_eq!(int_literal(b"", 64), None);
        assert_eq!(int_literal(b"0u255", 8), Some(-1));
    }

    #[test]
    fn floats_print_like_percent_g() {
        assert_eq!(float_to_string(0.1), "0.1");
        assert_eq!(float_to_string(1e16), "1E+16");
        assert_eq!(float_to_string(1e-5), "1E-05");
        assert_eq!(float_to_string(123_456.0), "123456");
        assert_eq!(float_to_string(-0.0), "-0");
        assert_eq!(float_to_string(f64::INFINITY), "INF");
        assert_eq!(float_literal(b"0x1p3"), Some(8.0));
        assert_eq!(float_literal(b" 1_0.5"), Some(10.5));
    }
}
