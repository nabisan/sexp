#![forbid(unsafe_code)]

mod bin;
mod conv;
mod num;
mod parse;
mod pp;
mod print;
pub mod record;

use std::fmt;
use std::mem;

pub use conv::{OfSexp, OfSexpError, SexpOf};
pub use parse::{Mode, ParseError, Parser, Pos, Reason, parse, parse_many};
pub use sexp_derive::{OfSexp, SexpOf};

#[derive(Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum Sexp {
    Atom(Vec<u8>),
    List(Vec<Sexp>),
}

impl Sexp {
    pub fn atom(s: impl Into<Vec<u8>>) -> Sexp {
        Sexp::Atom(s.into())
    }

    pub fn list(l: Vec<Sexp>) -> Sexp {
        Sexp::List(l)
    }

    pub fn field(name: &str, value: Sexp) -> Sexp {
        Sexp::List(vec![Sexp::atom(name), value])
    }

    pub fn message(name: &str, fields: Vec<(&str, Sexp)>) -> Sexp {
        let mut l = Vec::with_capacity(fields.len() + 1);
        l.push(Sexp::atom(name));
        for (k, v) in fields {
            if k.is_empty() {
                l.push(v);
            } else {
                l.push(Sexp::field(k, v));
            }
        }
        Sexp::List(l)
    }

    pub fn to_string_mach(&self) -> String {
        let mut out = String::with_capacity(match self {
            Sexp::Atom(a) => a.len() + 2,
            Sexp::List(l) => 16 * l.len() + 2,
        });
        print::mach(self, &mut out);
        out
    }

    pub fn write_mach(&self, out: &mut String) {
        print::mach(self, out);
    }

    pub fn to_string_hum(&self) -> String {
        print::hum(self, 1)
    }

    pub fn to_string_hum_indent(&self, indent: usize) -> String {
        print::hum(self, indent)
    }
}

// Iterative so that dropping a deeply nested parse result cannot overflow the stack.
impl Drop for Sexp {
    fn drop(&mut self) {
        let Sexp::List(l) = self else { return };
        if l.iter().all(|x| matches!(x, Sexp::Atom(_))) {
            return;
        }
        let mut stack = mem::take(l);
        while let Some(mut x) = stack.pop() {
            if let Sexp::List(inner) = &mut x {
                stack.append(inner);
            }
        }
    }
}

impl fmt::Display for Sexp {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        if f.alternate() {
            f.write_str(&self.to_string_hum())
        } else {
            f.write_str(&self.to_string_mach())
        }
    }
}

impl fmt::Debug for Sexp {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(&self.to_string_mach())
    }
}

#[macro_export]
macro_rules! message {
    ($name:expr $(, $key:ident = $value:expr)* $(,)?) => {
        $crate::Sexp::message(
            $name,
            vec![$((stringify!($key), $crate::SexpOf::sexp_of(&$value))),*],
        )
    };
}
