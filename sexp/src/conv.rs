use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet};
use std::fmt;
use std::hash::{BuildHasher, Hash};
use std::rc::Rc;
use std::sync::Arc;

use bin_prot::ByteBuf;

use crate::num;
use crate::{ParseError, Pos, Sexp};

pub trait SexpOf {
    fn sexp_of(&self) -> Sexp;
}

pub trait OfSexp: Sized {
    fn of_sexp(sexp: &Sexp) -> Result<Self, OfSexpError>;
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct OfSexpError {
    pub what: String,
    pub sexp: Sexp,
}

impl OfSexpError {
    pub fn new(what: impl Into<String>, sexp: &Sexp) -> OfSexpError {
        OfSexpError {
            what: what.into(),
            sexp: sexp.clone(),
        }
    }
}

impl SexpOf for OfSexpError {
    fn sexp_of(&self) -> Sexp {
        Sexp::List(vec![
            Sexp::atom("Sexplib.Conv.Of_sexp_error"),
            Sexp::List(vec![Sexp::atom("Failure"), Sexp::atom(self.what.as_str())]),
            self.sexp.clone(),
        ])
    }
}

impl fmt::Display for OfSexpError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(&self.sexp_of().to_string_hum_indent(2))
    }
}

impl std::error::Error for OfSexpError {}

fn atom<'a>(sexp: &'a Sexp, ty: &str) -> Result<&'a [u8], OfSexpError> {
    match sexp {
        Sexp::Atom(a) => Ok(a),
        Sexp::List(_) => Err(OfSexpError::new(format!("{ty}_of_sexp: atom needed"), sexp)),
    }
}

fn list<'a>(sexp: &'a Sexp, ty: &str) -> Result<&'a [Sexp], OfSexpError> {
    match sexp {
        Sexp::List(l) => Ok(l),
        Sexp::Atom(_) => Err(OfSexpError::new(format!("{ty}_of_sexp: list needed"), sexp)),
    }
}

impl SexpOf for Sexp {
    fn sexp_of(&self) -> Sexp {
        self.clone()
    }
}

impl OfSexp for Sexp {
    fn of_sexp(sexp: &Sexp) -> Result<Sexp, OfSexpError> {
        Ok(sexp.clone())
    }
}

impl SexpOf for () {
    fn sexp_of(&self) -> Sexp {
        Sexp::List(Vec::new())
    }
}

impl OfSexp for () {
    fn of_sexp(sexp: &Sexp) -> Result<(), OfSexpError> {
        match sexp {
            Sexp::List(l) if l.is_empty() => Ok(()),
            _ => Err(OfSexpError::new("unit_of_sexp: empty list needed", sexp)),
        }
    }
}

impl SexpOf for bool {
    fn sexp_of(&self) -> Sexp {
        Sexp::atom(if *self { "true" } else { "false" })
    }
}

impl OfSexp for bool {
    fn of_sexp(sexp: &Sexp) -> Result<bool, OfSexpError> {
        match atom(sexp, "bool")? {
            b"true" | b"True" => Ok(true),
            b"false" | b"False" => Ok(false),
            _ => Err(OfSexpError::new("bool_of_sexp: unknown string", sexp)),
        }
    }
}

impl SexpOf for str {
    fn sexp_of(&self) -> Sexp {
        Sexp::atom(self)
    }
}

impl SexpOf for String {
    fn sexp_of(&self) -> Sexp {
        Sexp::atom(self.as_str())
    }
}

impl OfSexp for String {
    fn of_sexp(sexp: &Sexp) -> Result<String, OfSexpError> {
        let a = atom(sexp, "string")?;
        String::from_utf8(a.to_vec())
            .map_err(|_| OfSexpError::new("string_of_sexp: atom is not valid UTF-8", sexp))
    }
}

impl SexpOf for ByteBuf {
    fn sexp_of(&self) -> Sexp {
        Sexp::Atom(self.0.clone())
    }
}

impl OfSexp for ByteBuf {
    fn of_sexp(sexp: &Sexp) -> Result<ByteBuf, OfSexpError> {
        atom(sexp, "bytes").map(|a| ByteBuf(a.to_vec()))
    }
}

impl SexpOf for char {
    fn sexp_of(&self) -> Sexp {
        Sexp::atom(self.to_string())
    }
}

impl OfSexp for char {
    fn of_sexp(sexp: &Sexp) -> Result<char, OfSexpError> {
        let a = atom(sexp, "char")?;
        let mut cs = std::str::from_utf8(a).ok().map(str::chars);
        match cs.as_mut().map(|c| (c.next(), c.next())) {
            Some((Some(c), None)) => Ok(c),
            _ => Err(OfSexpError::new(
                "char_of_sexp: atom string must contain one character only",
                sexp,
            )),
        }
    }
}

fn int_error(ty: &str, func: &str, sexp: &Sexp) -> OfSexpError {
    OfSexpError::new(format!("{ty}_of_sexp: (Failure {func})"), sexp)
}

macro_rules! literal_ints {
    ($($t:ty, $bits:expr, $name:literal, $fn:literal);* $(;)?) => {$(
        impl SexpOf for $t {
            fn sexp_of(&self) -> Sexp {
                Sexp::atom(self.to_string())
            }
        }

        impl OfSexp for $t {
            fn of_sexp(sexp: &Sexp) -> Result<$t, OfSexpError> {
                num::int_literal(atom(sexp, $name)?, $bits)
                    .and_then(|v| <$t>::try_from(v).ok())
                    .ok_or_else(|| int_error($name, $fn, sexp))
            }
        }
    )*};
}

literal_ints! {
    i64, 64, "int64", "Int64.of_string";
    i32, 32, "int32", "Int32.of_string";
    isize, isize::BITS, "nativeint", "Nativeint.of_string";
}

fn signed(negative: bool, v: u128) -> Option<i128> {
    if negative {
        0i128.checked_sub_unsigned(v)
    } else {
        i128::try_from(v).ok()
    }
}

fn unsigned(negative: bool, v: u128) -> Option<u128> {
    (!negative || v == 0).then_some(v)
}

macro_rules! rust_ints {
    ($wide:ident: $($t:ident),*) => {$(
        impl SexpOf for $t {
            fn sexp_of(&self) -> Sexp {
                Sexp::atom(self.to_string())
            }
        }

        impl OfSexp for $t {
            fn of_sexp(sexp: &Sexp) -> Result<$t, OfSexpError> {
                let name = stringify!($t);
                num::wide_int(atom(sexp, name)?)
                    .and_then(|(n, v)| $wide(n, v))
                    .and_then(|v| $t::try_from(v).ok())
                    .ok_or_else(|| int_error(name, "int_of_string", sexp))
            }
        }
    )*};
}

rust_ints!(signed: i8, i16, i128);
rust_ints!(unsigned: u8, u16, u32, u64, usize, u128);

impl SexpOf for f64 {
    fn sexp_of(&self) -> Sexp {
        Sexp::atom(num::float_to_string(*self))
    }
}

impl OfSexp for f64 {
    fn of_sexp(sexp: &Sexp) -> Result<f64, OfSexpError> {
        num::float_literal(atom(sexp, "float")?)
            .ok_or_else(|| int_error("float", "float_of_string", sexp))
    }
}

impl SexpOf for f32 {
    fn sexp_of(&self) -> Sexp {
        Sexp::atom(num::f32_to_string(*self))
    }
}

impl OfSexp for f32 {
    fn of_sexp(sexp: &Sexp) -> Result<f32, OfSexpError> {
        num::f32_literal(atom(sexp, "float")?)
            .ok_or_else(|| int_error("float", "float_of_string", sexp))
    }
}

impl<T: SexpOf> SexpOf for Option<T> {
    fn sexp_of(&self) -> Sexp {
        match self {
            Some(x) => Sexp::List(vec![x.sexp_of()]),
            None => Sexp::List(Vec::new()),
        }
    }
}

impl<T: OfSexp> OfSexp for Option<T> {
    fn of_sexp(sexp: &Sexp) -> Result<Option<T>, OfSexpError> {
        match sexp {
            Sexp::Atom(a) if a == b"none" || a == b"None" => Ok(None),
            Sexp::Atom(_) => Err(OfSexpError::new(
                "option_of_sexp: only none can be atom",
                sexp,
            )),
            Sexp::List(l) => match l.as_slice() {
                [] => Ok(None),
                [x] => T::of_sexp(x).map(Some),
                [Sexp::Atom(a), x] if a == b"some" || a == b"Some" => T::of_sexp(x).map(Some),
                _ => Err(OfSexpError::new(
                    "option_of_sexp: list must represent optional value",
                    sexp,
                )),
            },
        }
    }
}

impl<T: SexpOf> SexpOf for [T] {
    fn sexp_of(&self) -> Sexp {
        Sexp::List(self.iter().map(SexpOf::sexp_of).collect())
    }
}

impl<T: SexpOf> SexpOf for Vec<T> {
    fn sexp_of(&self) -> Sexp {
        self.as_slice().sexp_of()
    }
}

impl<T: OfSexp> OfSexp for Vec<T> {
    fn of_sexp(sexp: &Sexp) -> Result<Vec<T>, OfSexpError> {
        list(sexp, "list")?.iter().map(T::of_sexp).collect()
    }
}

impl<T: SexpOf, const N: usize> SexpOf for [T; N] {
    fn sexp_of(&self) -> Sexp {
        self.as_slice().sexp_of()
    }
}

impl<T: OfSexp, const N: usize> OfSexp for [T; N] {
    fn of_sexp(sexp: &Sexp) -> Result<[T; N], OfSexpError> {
        let v: Vec<T> = list(sexp, "array")?
            .iter()
            .map(T::of_sexp)
            .collect::<Result<_, _>>()?;
        v.try_into().map_err(|_| {
            OfSexpError::new(format!("array_of_sexp: array of size {N} expected"), sexp)
        })
    }
}

macro_rules! pointers {
    ($($p:ident),*) => {$(
        impl<T: SexpOf + ?Sized> SexpOf for $p<T> {
            fn sexp_of(&self) -> Sexp {
                (**self).sexp_of()
            }
        }

        impl<T: OfSexp> OfSexp for $p<T> {
            fn of_sexp(sexp: &Sexp) -> Result<$p<T>, OfSexpError> {
                T::of_sexp(sexp).map($p::new)
            }
        }
    )*};
}

pointers!(Box, Rc, Arc);

impl<T: SexpOf + ?Sized> SexpOf for &T {
    fn sexp_of(&self) -> Sexp {
        (**self).sexp_of()
    }
}

fn tuple<'a, const N: usize>(sexp: &'a Sexp, what: &str) -> Result<&'a [Sexp; N], OfSexpError> {
    match sexp {
        Sexp::List(l) => l
            .as_slice()
            .try_into()
            .map_err(|_| OfSexpError::new(what, sexp)),
        Sexp::Atom(_) => {
            let ty = what.split(':').next().unwrap_or(what);
            Err(OfSexpError::new(format!("{ty}: list needed"), sexp))
        }
    }
}

macro_rules! tuples {
    ($($n:literal $what:literal => $($t:ident $i:tt),+);* $(;)?) => {$(
        impl<$($t: SexpOf),+> SexpOf for ($($t,)+) {
            fn sexp_of(&self) -> Sexp {
                Sexp::List(vec![$(self.$i.sexp_of()),+])
            }
        }

        impl<$($t: OfSexp),+> OfSexp for ($($t,)+) {
            fn of_sexp(sexp: &Sexp) -> Result<Self, OfSexpError> {
                let l = tuple::<$n>(sexp, $what)?;
                Ok(($($t::of_sexp(&l[$i])?,)+))
            }
        }
    )*};
}

tuples! {
    2 "pair_of_sexp: list must contain exactly two elements only" => A 0, B 1;
    3 "triple_of_sexp: list must contain exactly three elements only" => A 0, B 1, C 2;
    4 "tuple_of_sexp: tuple of size 4 expected" => A 0, B 1, C 2, D 3;
    5 "tuple_of_sexp: tuple of size 5 expected" => A 0, B 1, C 2, D 3, E 4;
    6 "tuple_of_sexp: tuple of size 6 expected" => A 0, B 1, C 2, D 3, E 4, F 5;
}

fn pairs(sexp: &Sexp) -> Result<Vec<(&Sexp, &Sexp)>, OfSexpError> {
    list(sexp, "map")?
        .iter()
        .map(|x| match x {
            Sexp::List(kv) if kv.len() == 2 => Ok((&kv[0], &kv[1])),
            _ => Err(OfSexpError::new("map_of_sexp: tuple list needed", sexp)),
        })
        .collect()
}

fn duplicate(what: &str, key: &Sexp) -> OfSexpError {
    OfSexpError::new(format!("{what}_of_sexp: duplicate key"), key)
}

impl<K: SexpOf, V: SexpOf> SexpOf for BTreeMap<K, V> {
    fn sexp_of(&self) -> Sexp {
        Sexp::List(
            self.iter()
                .map(|(k, v)| Sexp::List(vec![k.sexp_of(), v.sexp_of()]))
                .collect(),
        )
    }
}

impl<K: OfSexp + Ord, V: OfSexp> OfSexp for BTreeMap<K, V> {
    fn of_sexp(sexp: &Sexp) -> Result<Self, OfSexpError> {
        let mut m = BTreeMap::new();
        for (k, v) in pairs(sexp)? {
            if m.insert(K::of_sexp(k)?, V::of_sexp(v)?).is_some() {
                return Err(duplicate("map", k));
            }
        }
        Ok(m)
    }
}

impl<K: SexpOf, V: SexpOf, S> SexpOf for HashMap<K, V, S> {
    fn sexp_of(&self) -> Sexp {
        Sexp::List(
            self.iter()
                .map(|(k, v)| Sexp::List(vec![k.sexp_of(), v.sexp_of()]))
                .collect(),
        )
    }
}

impl<K: OfSexp + Eq + Hash, V: OfSexp, S: BuildHasher + Default> OfSexp for HashMap<K, V, S> {
    fn of_sexp(sexp: &Sexp) -> Result<Self, OfSexpError> {
        let mut m = HashMap::default();
        for (k, v) in pairs(sexp)? {
            if m.insert(K::of_sexp(k)?, V::of_sexp(v)?).is_some() {
                return Err(duplicate("map", k));
            }
        }
        Ok(m)
    }
}

impl<T: SexpOf> SexpOf for BTreeSet<T> {
    fn sexp_of(&self) -> Sexp {
        Sexp::List(self.iter().map(SexpOf::sexp_of).collect())
    }
}

impl<T: OfSexp + Ord> OfSexp for BTreeSet<T> {
    fn of_sexp(sexp: &Sexp) -> Result<Self, OfSexpError> {
        let mut s = BTreeSet::new();
        for x in list(sexp, "set")? {
            if !s.insert(T::of_sexp(x)?) {
                return Err(duplicate("set", x));
            }
        }
        Ok(s)
    }
}

impl<T: SexpOf, S> SexpOf for HashSet<T, S> {
    fn sexp_of(&self) -> Sexp {
        Sexp::List(self.iter().map(SexpOf::sexp_of).collect())
    }
}

impl<T: OfSexp + Eq + Hash, S: BuildHasher + Default> OfSexp for HashSet<T, S> {
    fn of_sexp(sexp: &Sexp) -> Result<Self, OfSexpError> {
        let mut s = HashSet::default();
        for x in list(sexp, "set")? {
            if !s.insert(T::of_sexp(x)?) {
                return Err(duplicate("set", x));
            }
        }
        Ok(s)
    }
}

impl SexpOf for Pos {
    fn sexp_of(&self) -> Sexp {
        Sexp::List(vec![
            Sexp::field("line", self.line.sexp_of()),
            Sexp::field("col", self.col.sexp_of()),
            Sexp::field("offset", self.offset.sexp_of()),
        ])
    }
}

impl SexpOf for ParseError {
    fn sexp_of(&self) -> Sexp {
        Sexp::List(vec![
            Sexp::field("position", self.pos.sexp_of()),
            Sexp::field("message", self.reason.message().sexp_of()),
        ])
    }
}

#[cfg(test)]
mod tests {
    use crate::{OfSexp, Sexp, SexpOf};

    fn of<T: OfSexp>(s: &str) -> Result<T, String> {
        T::of_sexp(&crate::parse(s.as_bytes()).expect("parses")).map_err(|e| e.to_string())
    }

    #[test]
    fn errors_print_as_messages() {
        assert_eq!(
            of::<i64>("x"),
            Err("(Sexplib.Conv.Of_sexp_error\n  (Failure \"int64_of_sexp: (Failure Int64.of_string)\") x)".into())
        );
        assert_eq!(of::<u8>("256").map_err(|_| ()), Err(()));
        assert_eq!(of::<u8>("255"), Ok(255));
        assert_eq!(of::<i8>("-128"), Ok(-128));
        assert_eq!(of::<i64>("0xffffffffffffffff"), Ok(-1));
        assert_eq!(of::<Option<bool>>("(some true)"), Ok(Some(true)));
        assert_eq!(of::<(u8, String)>("(1 a)"), Ok((1, "a".into())));
        assert_eq!(of::<char>("é"), Ok('é'));
        assert_eq!(Some(1.5f64).sexp_of(), Sexp::List(vec![Sexp::atom("1.5")]));
    }
}
