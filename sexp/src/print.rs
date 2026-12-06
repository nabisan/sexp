use crate::Sexp;
use crate::pp::Pp;

pub(crate) fn must_escape(s: &[u8]) -> bool {
    if s.is_empty() {
        return true;
    }
    for (i, &c) in s.iter().enumerate().rev() {
        match c {
            b'"' | b'(' | b')' | b';' | b'\\' | 0..=32 | 127..=255 => return true,
            b'|' if i > 0 && s[i - 1] == b'#' => return true,
            b'#' if i > 0 && s[i - 1] == b'|' => return true,
            _ => {}
        }
    }
    false
}

pub(crate) fn escaped(s: &[u8], out: &mut String) {
    let mut run = 0;
    for (i, &c) in s.iter().enumerate() {
        if matches!(c, b' '..=b'~') && c != b'"' && c != b'\\' {
            continue;
        }
        plain(&s[run..i], out);
        run = i + 1;
        match c {
            b'"' => out.push_str("\\\""),
            b'\\' => out.push_str("\\\\"),
            b'\n' => out.push_str("\\n"),
            b'\t' => out.push_str("\\t"),
            b'\r' => out.push_str("\\r"),
            8 => out.push_str("\\b"),
            _ => {
                out.push('\\');
                out.push(char::from(b'0' + c / 100));
                out.push(char::from(b'0' + c / 10 % 10));
                out.push(char::from(b'0' + c % 10));
            }
        }
    }
    plain(&s[run..], out);
}

fn esc_str(s: &[u8], out: &mut String) {
    out.push('"');
    escaped(s, out);
    out.push('"');
}

// Callers pass printable ASCII only.
fn plain(s: &[u8], out: &mut String) {
    out.push_str(std::str::from_utf8(s).expect("printable ASCII"));
}

// Returns whether the atom was written bare, in which case the next bare atom needs a space.
fn mach_atom(s: &[u8], bare: bool, out: &mut String) -> bool {
    if bare {
        plain(s, out);
    } else {
        esc_str(s, out);
    }
    bare
}

pub(crate) fn mach(sexp: &Sexp, out: &mut String) {
    let mut stack: Vec<std::slice::Iter<'_, Sexp>> = Vec::new();
    let mut may_need_space = false;
    let mut next = Some(sexp);
    loop {
        if let Some(s) = next.take() {
            match s {
                Sexp::Atom(a) => {
                    let bare = !must_escape(a);
                    if may_need_space && bare {
                        out.push(' ');
                    }
                    may_need_space = mach_atom(a, bare, out);
                }
                Sexp::List(l) if l.is_empty() => {
                    out.push_str("()");
                    may_need_space = false;
                }
                Sexp::List(l) => {
                    out.push('(');
                    may_need_space = false;
                    stack.push(l.iter());
                }
            }
        }
        let Some(top) = stack.last_mut() else { return };
        next = top.next();
        if next.is_none() {
            out.push(')');
            may_need_space = false;
            stack.pop();
        }
    }
}

fn is_one_line(s: &[u8]) -> bool {
    match s.iter().position(|&c| c == b'\n') {
        None => true,
        Some(i) => i + 1 == s.len(),
    }
}

fn hum_atom<'a>(pp: &mut Pp<'a>, s: &'a [u8]) {
    if !must_escape(s) {
        pp.text(std::str::from_utf8(s).expect("printable ASCII"));
    } else if is_one_line(s) {
        let mut buf = String::with_capacity(s.len() + 2);
        esc_str(s, &mut buf);
        pp.text(buf);
    } else {
        pp.open_box(0);
        pp.text(" \"");
        let mut lines = s.split(|&c| c == b'\n').peekable();
        while let Some(line) = lines.next() {
            let mut buf = String::with_capacity(line.len());
            escaped(line, &mut buf);
            pp.text(buf);
            if lines.peek().is_some() {
                pp.text("\\");
                pp.force_newline();
                pp.text("\\n");
            }
        }
        pp.text("\"");
        pp.close_box();
    }
}

enum Work<'a> {
    Node(&'a Sexp),
    Space,
    Close,
}

pub(crate) fn hum(sexp: &Sexp, indent: usize) -> String {
    if let Sexp::Atom(a) = sexp
        && !a.contains(&b'\n')
    {
        let mut out = String::new();
        mach_atom(a, !must_escape(a), &mut out);
        return out;
    }
    let indent = i64::try_from(indent).unwrap_or(i64::MAX);
    let mut pp = Pp::new();
    let mut work = vec![Work::Node(sexp)];
    while let Some(w) = work.pop() {
        match w {
            Work::Node(Sexp::Atom(a)) => hum_atom(&mut pp, a),
            Work::Node(Sexp::List(l)) if l.is_empty() => pp.text("()"),
            Work::Node(Sexp::List(l)) => {
                pp.open_box(indent);
                pp.text("(");
                work.push(Work::Close);
                for (i, x) in l.iter().enumerate().rev() {
                    work.push(Work::Node(x));
                    if i > 0 {
                        work.push(Work::Space);
                    }
                }
            }
            Work::Space => pp.space(),
            Work::Close => {
                pp.text(")");
                pp.close_box();
            }
        }
    }
    pp.finish()
}
