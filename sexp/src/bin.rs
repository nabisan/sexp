use bin_prot::{BinRead, BinShape, BinWrite, Bytes, Full, ReadError, Reader, Shape, Writer};

use crate::Sexp;

pub(crate) const MAX_DEPTH: usize = 512;

fn walk(s: &Sexp, f: &mut impl FnMut(&Sexp) -> Result<(), Full>) -> Result<(), Full> {
    let mut stack = vec![std::slice::from_ref(s).iter()];
    while let Some(top) = stack.last_mut() {
        let Some(x) = top.next() else {
            stack.pop();
            continue;
        };
        f(x)?;
        if let Sexp::List(l) = x {
            stack.push(l.iter());
        }
    }
    Ok(())
}

fn read_at(r: &mut Reader<'_>, depth: usize) -> Result<Sexp, ReadError> {
    match r.u8()? {
        0 => Ok(Sexp::Atom(Bytes::read(r)?.0.to_vec())),
        1 => {
            if depth == MAX_DEPTH {
                return Err(ReadError::Depth {
                    ty: "Sexp",
                    max: MAX_DEPTH,
                });
            }
            let n = usize::read(r)?;
            let mut l = Vec::with_capacity(n.min(r.remaining()));
            for _ in 0..n {
                l.push(read_at(r, depth + 1)?);
            }
            Ok(Sexp::List(l))
        }
        tag => Err(ReadError::SumTag {
            ty: "Sexp",
            tag: u16::from(tag),
        }),
    }
}

impl BinWrite for Sexp {
    fn size(&self) -> usize {
        let mut n = 0;
        let _ = walk(self, &mut |x| {
            n += 1 + match x {
                Sexp::Atom(a) => Bytes(a).size(),
                Sexp::List(l) => l.len().size(),
            };
            Ok(())
        });
        n
    }

    fn write(&self, w: &mut Writer<'_>) -> Result<(), Full> {
        walk(self, &mut |x| match x {
            Sexp::Atom(a) => {
                w.u8(0)?;
                Bytes(a).write(w)
            }
            Sexp::List(l) => {
                w.u8(1)?;
                l.len().write(w)
            }
        })
    }
}

impl BinRead<'_> for Sexp {
    fn read(r: &mut Reader<'_>) -> Result<Sexp, ReadError> {
        read_at(r, 0)
    }
}

impl BinShape for Sexp {
    fn shape() -> Shape {
        Shape::Def {
            key: "Sexplib0.Sexp.t",
            args: Vec::new(),
            body: || {
                Shape::Variant(vec![
                    ("Atom", vec![String::shape()]),
                    ("List", vec![Shape::Base("list", vec![Sexp::shape()])]),
                ])
            },
        }
    }
}

#[cfg(test)]
mod tests {
    use super::MAX_DEPTH;
    use crate::Sexp;
    use bin_prot::{ReadError, from_slice, to_vec};

    #[test]
    fn nesting_is_bounded() {
        let mut deep = Vec::new();
        for _ in 0..=MAX_DEPTH {
            deep.extend_from_slice(&[1, 1]);
        }
        deep.extend_from_slice(&[0, 0]);
        assert_eq!(
            from_slice::<Sexp>(&deep),
            Err(ReadError::Depth {
                ty: "Sexp",
                max: MAX_DEPTH
            })
        );
        let mut ok = Sexp::atom("x");
        for _ in 0..MAX_DEPTH {
            ok = Sexp::List(vec![ok]);
        }
        assert_eq!(from_slice::<Sexp>(&to_vec(&ok)), Ok(ok));
    }

    #[test]
    fn atoms_are_raw_bytes() {
        let s = Sexp::List(vec![Sexp::atom(vec![0xff, 0]), Sexp::List(Vec::new())]);
        assert_eq!(to_vec(&s), [1, 2, 0, 2, 0xff, 0, 1, 0]);
        assert_eq!(from_slice::<Sexp>(&to_vec(&s)), Ok(s));
    }
}
