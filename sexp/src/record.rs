// Fields matched in declared order on the fast path convert last, in reverse, after every
// slow-path check: the reference evaluates that tuple right to left.

use crate::{OfSexpError, Sexp};

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Kind {
    Value,
    Bool,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Sum<'a> {
    NoArgs,
    TakesArgs,
    IncorrectArgs(&'a [u8]),
    NestedList,
    EmptyList,
    Unexpected,
}

pub fn sum_error(caller: &str, kind: Sum<'_>, sexp: &Sexp) -> OfSexpError {
    let what = match kind {
        Sum::NoArgs => "this constructor does not take arguments".to_owned(),
        Sum::TakesArgs => "this constructor requires arguments".to_owned(),
        Sum::IncorrectArgs(tag) => {
            let mut t = String::new();
            crate::print::escaped(tag, &mut t);
            format!("sum tag \"{t}\" has incorrect number of arguments")
        }
        Sum::NestedList => "expected a variant type, saw a nested list".to_owned(),
        Sum::EmptyList => "expected a variant type, saw an empty list".to_owned(),
        Sum::Unexpected => "unexpected variant constructor".to_owned(),
    };
    OfSexpError::new(format!("{caller}_of_sexp: {what}"), sexp)
}

pub fn tuple_error(caller: &str, n: usize, sexp: &Sexp) -> OfSexpError {
    OfSexpError::new(
        format!("{caller}_of_sexp: tuple of size {n} expected"),
        sexp,
    )
}

#[derive(Clone, Debug, PartialEq, Eq)]
enum Malformed<'a> {
    BoolPayload,
    NonPair(Option<&'a Sexp>),
    Dups(Vec<&'a [u8]>),
    Extras(Vec<&'a [u8]>),
    Missing(Vec<&'static str>),
}

fn rank(m: &Malformed<'_>) -> u8 {
    match m {
        Malformed::BoolPayload | Malformed::NonPair(_) => 3,
        Malformed::Dups(_) => 2,
        Malformed::Extras(_) => 1,
        Malformed::Missing(_) => 0,
    }
}

fn combine<'a>(acc: &mut Option<Malformed<'a>>, b: Malformed<'a>) {
    let Some(a) = acc else {
        *acc = Some(b);
        return;
    };
    match (a, b) {
        (Malformed::BoolPayload | Malformed::NonPair(_), _) => {}
        (Malformed::Dups(x), Malformed::Dups(y)) | (Malformed::Extras(x), Malformed::Extras(y)) => {
            x.extend(y);
        }
        (Malformed::Missing(x), Malformed::Missing(y)) => x.extend(y),
        (a, b) => {
            if rank(&b) > rank(a) {
                *a = b;
            }
        }
    }
}

fn names<T: AsRef<[u8]>>(l: &[T]) -> String {
    let mut s = Vec::new();
    for (i, n) in l.iter().enumerate() {
        if i > 0 {
            s.push(b' ');
        }
        s.extend_from_slice(n.as_ref());
    }
    String::from_utf8_lossy(&s).into_owned()
}

#[derive(Clone, Copy, Debug)]
enum Slot<'a> {
    Absent,
    Field(&'a Sexp, &'a [Sexp]),
}

enum Got<'a> {
    Absent,
    Present(&'a Sexp),
    Malformed,
}

#[derive(Debug)]
pub struct Record<'a> {
    caller: &'static str,
    context: &'a Sexp,
    spec: &'static [(&'static str, Kind)],
    items: &'a [Sexp],
    slots: Vec<Slot<'a>>,
    fast: usize,
    values: Option<Malformed<'a>>,
}

impl<'a> Record<'a> {
    pub fn new(
        caller: &'static str,
        sexp: &'a Sexp,
        spec: &'static [(&'static str, Kind)],
        allow_extra_fields: bool,
    ) -> Result<Record<'a>, OfSexpError> {
        let Sexp::List(items) = sexp else {
            return Err(OfSexpError::new(
                format!("{caller}_of_sexp: list instead of atom for record expected"),
                sexp,
            ));
        };
        Record::fields(caller, sexp, items, spec, allow_extra_fields)
    }

    pub fn fields(
        caller: &'static str,
        context: &'a Sexp,
        items: &'a [Sexp],
        spec: &'static [(&'static str, Kind)],
        allow_extra_fields: bool,
    ) -> Result<Record<'a>, OfSexpError> {
        let mut r = Record {
            caller,
            context,
            spec,
            items,
            slots: Vec::new(),
            fast: 0,
            values: None,
        };
        while let (Some(&(name, kind)), Some(Sexp::List(l))) = (spec.get(r.fast), items.get(r.fast))
        {
            let arity = if kind == Kind::Bool { 1 } else { 2 };
            if !matches!(l.first(), Some(Sexp::Atom(a)) if a == name.as_bytes()) || l.len() != arity
            {
                break;
            }
            r.fast += 1;
        }
        let k = r.fast;
        if k == items.len() {
            return Ok(r);
        }
        r.slots = vec![Slot::Absent; spec.len() - k];
        let mut spine = None;
        for item in &items[k..] {
            let Sexp::List(l) = item else {
                combine(&mut spine, Malformed::NonPair(Some(item)));
                continue;
            };
            let Some(Sexp::Atom(name)) = l.first() else {
                combine(&mut spine, Malformed::NonPair(Some(item)));
                continue;
            };
            match spec
                .iter()
                .position(|(n, _)| n.as_bytes() == name.as_slice())
            {
                Some(i) if i >= k && matches!(r.slots[i - k], Slot::Absent) => {
                    r.slots[i - k] = Slot::Field(item, l);
                }
                Some(_) => combine(&mut spine, Malformed::Dups(vec![name])),
                None if allow_extra_fields => {}
                None => combine(&mut spine, Malformed::Extras(vec![name])),
            }
        }
        match spine {
            Some(m) => Err(r.raise(m)),
            None => Ok(r),
        }
    }

    fn slot(&self, i: usize) -> Slot<'a> {
        match self.items {
            items if i < self.fast => match &items[i] {
                item @ Sexp::List(l) => Slot::Field(item, l),
                Sexp::Atom(_) => Slot::Absent,
            },
            _ => self
                .slots
                .get(i - self.fast)
                .copied()
                .unwrap_or(Slot::Absent),
        }
    }

    pub fn order(&self) -> impl Iterator<Item = usize> + use<> {
        (self.fast..self.spec.len()).chain((0..self.fast).rev())
    }

    fn raise(&self, m: Malformed<'_>) -> OfSexpError {
        let c = self.caller;
        match m {
            Malformed::BoolPayload => OfSexpError::new(
                format!("{c}_of_sexp: record conversion: a [sexp.bool] field was given a payload."),
                self.context,
            ),
            Malformed::NonPair(s) => OfSexpError::new(
                format!(
                    "{c}_of_sexp: record conversion: only pairs expected, their first element must be an atom"
                ),
                s.unwrap_or(self.context),
            ),
            Malformed::Dups(n) => OfSexpError::new(
                format!("{c}_of_sexp: duplicate fields: {}", names(&n)),
                self.context,
            ),
            Malformed::Extras(n) => OfSexpError::new(
                format!("{c}_of_sexp: extra fields: {}", names(&n)),
                self.context,
            ),
            Malformed::Missing(n) => OfSexpError::new(
                format!(
                    "{c}_of_sexp: the following record elements were undefined: {}",
                    names(&n)
                ),
                self.context,
            ),
        }
    }

    fn pending(&mut self, i: usize) -> Result<(), OfSexpError> {
        if i < self.fast
            && let Some(m) = self.values.take()
        {
            return Err(self.raise(m));
        }
        Ok(())
    }

    fn value(&mut self, i: usize) -> Result<Got<'a>, OfSexpError> {
        self.pending(i)?;
        match self.slot(i) {
            Slot::Absent => Ok(Got::Absent),
            Slot::Field(_, [_, v]) => Ok(Got::Present(v)),
            Slot::Field(field, l) => {
                combine(
                    &mut self.values,
                    Malformed::NonPair((l.len() > 2).then_some(field)),
                );
                Ok(Got::Malformed)
            }
        }
    }

    pub fn required<T>(
        &mut self,
        i: usize,
        conv: impl FnOnce(&Sexp) -> Result<T, OfSexpError>,
    ) -> Result<Option<T>, OfSexpError> {
        match self.value(i)? {
            Got::Present(v) => conv(v).map(Some),
            Got::Absent => {
                combine(&mut self.values, Malformed::Missing(vec![self.spec[i].0]));
                Ok(None)
            }
            Got::Malformed => Ok(None),
        }
    }

    pub fn or_else<T>(
        &mut self,
        i: usize,
        conv: impl FnOnce(&Sexp) -> Result<T, OfSexpError>,
        absent: impl FnOnce() -> Result<T, OfSexpError>,
    ) -> Result<Option<T>, OfSexpError> {
        match self.value(i)? {
            Got::Present(v) => conv(v).map(Some),
            Got::Absent => absent().map(Some),
            Got::Malformed => Ok(None),
        }
    }

    pub fn flag(&mut self, i: usize) -> Result<Option<bool>, OfSexpError> {
        self.pending(i)?;
        match self.slot(i) {
            Slot::Absent => Ok(Some(false)),
            Slot::Field(_, [_]) => Ok(Some(true)),
            Slot::Field(..) => {
                combine(&mut self.values, Malformed::BoolPayload);
                Ok(None)
            }
        }
    }

    pub fn finish(self) -> Result<(), OfSexpError> {
        match &self.values {
            Some(m) => Err(self.raise(m.clone())),
            None => Ok(()),
        }
    }
}
