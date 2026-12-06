use std::fmt::Write;

use proc_macro::{Delimiter, Spacing, TokenStream, TokenTree};

#[proc_macro_derive(SexpOf, attributes(sexp))]
pub fn derive_sexp_of(input: TokenStream) -> TokenStream {
    run(input, sexp_of)
}

#[proc_macro_derive(OfSexp, attributes(sexp))]
pub fn derive_of_sexp(input: TokenStream) -> TokenStream {
    run(input, of_sexp)
}

fn run(input: TokenStream, expand: fn(&Item) -> String) -> TokenStream {
    let code = match parse(input) {
        Ok(item) => expand(&item),
        Err(msg) => format!("::core::compile_error!({:?});", format!("sexp: {msg}")),
    };
    code.parse().expect("generated code is valid Rust")
}

enum Param {
    Lifetime(String),
    Type(String),
    Const { decl: String, name: String },
}

enum Mode {
    Required,
    Default(String),
    Option,
    List,
    Bool,
    OmitNil,
}

struct Field {
    name: String,
    key: String,
    mode: Mode,
}

enum Fields {
    Unit,
    Named(Vec<Field>),
    Tuple(usize),
}

struct Variant {
    name: String,
    key: String,
    alias: Option<String>,
    fields: Fields,
}

enum Body {
    Struct(Fields),
    Enum(Vec<Variant>),
}

struct Item {
    name: String,
    allow_extra_fields: bool,
    params: Vec<Param>,
    body: Body,
}

fn is_punct(t: Option<&TokenTree>, c: char) -> bool {
    matches!(t, Some(TokenTree::Punct(p)) if p.as_char() == c)
}

fn ident(t: Option<&TokenTree>) -> Option<String> {
    match t {
        Some(TokenTree::Ident(i)) => Some(i.to_string()),
        _ => None,
    }
}

fn group(t: Option<&TokenTree>, d: Delimiter) -> Option<Vec<TokenTree>> {
    match t {
        Some(TokenTree::Group(g)) if g.delimiter() == d => Some(g.stream().into_iter().collect()),
        _ => None,
    }
}

fn split(t: &[TokenTree], angles: bool) -> Vec<&[TokenTree]> {
    let mut parts = Vec::new();
    let (mut depth, mut start) = (0i32, 0);
    for (i, tt) in t.iter().enumerate() {
        let TokenTree::Punct(p) = tt else { continue };
        let arrow = i > 0
            && matches!(&t[i - 1], TokenTree::Punct(q) if q.as_char() == '-' && q.spacing() == Spacing::Joint);
        match p.as_char() {
            '<' if angles => depth += 1,
            '>' if angles && !arrow => depth -= 1,
            ',' if depth == 0 => {
                parts.push(&t[start..i]);
                start = i + 1;
            }
            _ => {}
        }
    }
    if start < t.len() {
        parts.push(&t[start..]);
    }
    parts
}

type Attrs = Vec<(String, Option<Vec<TokenTree>>)>;

// Leading #[...] and visibility; collects the contents of every #[sexp(...)].
fn attrs(t: &[TokenTree]) -> Result<(Attrs, usize), String> {
    let mut out = Vec::new();
    let mut i = 0;
    loop {
        if is_punct(t.get(i), '#')
            && let Some(attr) = group(t.get(i + 1), Delimiter::Bracket)
        {
            i += 2;
            if ident(attr.first()).as_deref() != Some("sexp") {
                continue;
            }
            let inner =
                group(attr.get(1), Delimiter::Parenthesis).ok_or("expected #[sexp(...)]")?;
            for part in split(&inner, false) {
                let key = ident(part.first()).ok_or("expected an attribute name")?;
                let value = match part {
                    [_] => None,
                    [_, eq, rest @ ..] if is_punct(Some(eq), '=') && !rest.is_empty() => {
                        Some(rest.to_vec())
                    }
                    _ => return Err(format!("malformed #[sexp({key} ...)]")),
                };
                out.push((key, value));
            }
        } else if ident(t.get(i)).as_deref() == Some("pub") {
            i += 1;
            if group(t.get(i), Delimiter::Parenthesis).is_some() {
                i += 1;
            }
        } else {
            return Ok((out, i));
        }
    }
}

fn string_lit(v: &[TokenTree]) -> Result<String, String> {
    let s = match v {
        [TokenTree::Literal(l)] => l.to_string(),
        _ => String::new(),
    };
    match s.strip_prefix('"').and_then(|s| s.strip_suffix('"')) {
        Some(s) if !s.contains('\\') => Ok(s.to_owned()),
        _ => Err("rename expects a plain string literal".to_owned()),
    }
}

fn unraw(name: &str) -> &str {
    name.strip_prefix("r#").unwrap_or(name)
}

fn field(f: &[TokenTree]) -> Result<Field, String> {
    let (attrs, i) = attrs(f)?;
    let name = ident(f.get(i)).ok_or("expected a field name")?;
    if !is_punct(f.get(i + 1), ':') {
        return Err("expected a field type".to_owned());
    }
    let mut key = unraw(&name).to_owned();
    let mut mode = Mode::Required;
    for (k, v) in attrs {
        let m = match (k.as_str(), v) {
            ("rename", Some(v)) => {
                key = string_lit(&v)?;
                continue;
            }
            ("default", Some(v)) => {
                Mode::Default(v.into_iter().collect::<TokenStream>().to_string())
            }
            ("option", None) => Mode::Option,
            ("list", None) => Mode::List,
            ("bool", None) => Mode::Bool,
            ("omit_nil", None) => Mode::OmitNil,
            (k, _) => return Err(format!("unknown field attribute {k}")),
        };
        if !matches!(mode, Mode::Required) {
            return Err(format!(
                "field {name} has more than one of default/option/list/bool/omit_nil"
            ));
        }
        mode = m;
    }
    Ok(Field { name, key, mode })
}

fn no_attrs(attrs: &Attrs, what: &str) -> Result<(), String> {
    match attrs.first() {
        Some((k, _)) => Err(format!("#[sexp({k})] is not supported on {what}")),
        None => Ok(()),
    }
}

fn parse_fields(t: Option<&TokenTree>) -> Result<Fields, String> {
    if let Some(body) = group(t, Delimiter::Brace) {
        let fields = split(&body, true)
            .into_iter()
            .map(field)
            .collect::<Result<_, _>>()?;
        return Ok(Fields::Named(fields));
    }
    if let Some(body) = group(t, Delimiter::Parenthesis) {
        let parts = split(&body, true);
        for p in &parts {
            no_attrs(&attrs(p)?.0, "tuple fields")?;
        }
        return Ok(Fields::Tuple(parts.len()));
    }
    Ok(Fields::Unit)
}

fn lower_first(s: &str) -> Option<String> {
    let mut c = s.chars();
    let first = c.next()?;
    first
        .is_ascii_uppercase()
        .then(|| format!("{}{}", first.to_ascii_lowercase(), c.as_str()))
}

fn parse_variants(t: Option<&TokenTree>) -> Result<Vec<Variant>, String> {
    let body = group(t, Delimiter::Brace).ok_or("expected an enum body")?;
    split(&body, false)
        .into_iter()
        .map(|v| {
            let (attrs, i) = attrs(v)?;
            let name = ident(v.get(i)).ok_or("expected a variant name")?;
            if is_punct(v.get(i + 1), '=') {
                return Err("explicit discriminants are not supported".to_owned());
            }
            let mut key = unraw(&name).to_owned();
            let mut alias = lower_first(&key);
            for (k, value) in attrs {
                match (k.as_str(), value) {
                    ("rename", Some(value)) => {
                        key = string_lit(&value)?;
                        alias = None;
                    }
                    (k, _) => return Err(format!("unknown variant attribute {k}")),
                }
            }
            Ok(Variant {
                name,
                key,
                alias,
                fields: parse_fields(v.get(i + 1))?,
            })
        })
        .collect()
}

fn parse_params(t: &[TokenTree]) -> Result<Vec<Param>, String> {
    split(t, true)
        .into_iter()
        .map(|p| match p {
            [TokenTree::Punct(q), TokenTree::Ident(i)] if q.as_char() == '\'' => {
                Ok(Param::Lifetime(format!("'{i}")))
            }
            [TokenTree::Ident(i)] => Ok(Param::Type(i.to_string())),
            [
                TokenTree::Ident(c),
                TokenTree::Ident(n),
                TokenTree::Punct(colon),
                ty @ ..,
            ] if c.to_string() == "const"
                && colon.as_char() == ':'
                && !ty.iter().any(|t| is_punct(Some(t), '=')) =>
            {
                let ty: Vec<String> = ty.iter().map(ToString::to_string).collect();
                Ok(Param::Const {
                    decl: format!("const {n}: {}", ty.join(" ")),
                    name: n.to_string(),
                })
            }
            _ => Err("bounds and defaults on generic parameters are not supported".to_owned()),
        })
        .collect()
}

fn parse(input: TokenStream) -> Result<Item, String> {
    let t: Vec<TokenTree> = input.into_iter().collect();
    let (attrs, mut i) = attrs(&t)?;
    let mut allow_extra_fields = false;
    for (k, v) in attrs {
        match (k.as_str(), v) {
            ("allow_extra_fields", None) => allow_extra_fields = true,
            (k, _) => return Err(format!("unknown container attribute {k}")),
        }
    }
    let kind = ident(t.get(i)).ok_or("expected struct or enum")?;
    let name = ident(t.get(i + 1)).ok_or("expected a type name")?;
    i += 2;
    let mut params = Vec::new();
    if is_punct(t.get(i), '<') {
        let mut depth = 0;
        let end = t[i..]
            .iter()
            .position(|tt| {
                depth += i32::from(is_punct(Some(tt), '<')) - i32::from(is_punct(Some(tt), '>'));
                depth == 0
            })
            .ok_or("unclosed generics")?;
        params = parse_params(&t[i + 1..i + end])?;
        i += end + 1;
    }
    if ident(t.get(i)).as_deref() == Some("where") {
        return Err("where clauses are not supported".to_owned());
    }
    let body = match kind.as_str() {
        "struct" => Body::Struct(parse_fields(t.get(i))?),
        "enum" => Body::Enum(parse_variants(t.get(i))?),
        _ => return Err("expected struct or enum".to_owned()),
    };
    Ok(Item {
        name,
        allow_extra_fields,
        params,
        body,
    })
}

const S: &str = "::sexp::Sexp";
const TO: &str = "::sexp::SexpOf::sexp_of";
const OF: &str = "::sexp::OfSexp::of_sexp";
const OK: &str = "::core::result::Result::Ok";
const ERR: &str = "::core::result::Result::Err";

fn header(item: &Item, tr: &str) -> String {
    let (mut decls, mut args, mut bounds) = (Vec::new(), Vec::new(), String::new());
    for p in &item.params {
        match p {
            Param::Lifetime(n) => {
                decls.push(n.as_str());
                args.push(n.as_str());
            }
            Param::Type(n) => {
                decls.push(n.as_str());
                args.push(n.as_str());
                write!(bounds, "{n}: {tr}, ").expect("String write");
            }
            Param::Const { decl, name } => {
                decls.push(decl.as_str());
                args.push(name.as_str());
            }
        }
    }
    format!(
        "#[automatically_derived] impl<{}> {tr} for {}<{}> where {bounds}",
        decls.join(", "),
        item.name,
        args.join(", ")
    )
}

fn caller(item: &Item) -> String {
    format!(
        "const __CALLER: &str = ::core::concat!(::core::module_path!(), \"::{}\");",
        unraw(&item.name)
    )
}

fn bind(i: usize) -> String {
    format!("__f{i}")
}

fn pattern(path: &str, fields: &Fields) -> String {
    match fields {
        Fields::Unit => path.to_owned(),
        Fields::Named(f) => {
            let b: Vec<String> = f
                .iter()
                .enumerate()
                .map(|(i, f)| format!("{}: {}", f.name, bind(i)))
                .collect();
            format!("{path} {{ {} }}", b.join(", "))
        }
        Fields::Tuple(n) => format!(
            "{path}({})",
            (0..*n).map(bind).collect::<Vec<_>>().join(", ")
        ),
    }
}

fn record_to(fields: &[Field]) -> String {
    let mut s = String::new();
    for (i, f) in fields.iter().enumerate() {
        let (b, k) = (bind(i), &f.key);
        let push = |v: &str| format!("__l.push({S}::field({k:?}, {v}));");
        let line = match f.mode {
            Mode::Required | Mode::Default(_) => push(&format!("{TO}({b})")),
            Mode::Option => format!(
                "if let ::core::option::Option::Some(__v) = {b} {{ {} }}",
                push(&format!("{TO}(__v)"))
            ),
            Mode::List => format!("if !{b}.is_empty() {{ {} }}", push(&format!("{TO}({b})"))),
            Mode::Bool => {
                format!("if *{b} {{ __l.push({S}::List(::std::vec![{S}::atom({k:?})])); }}")
            }
            Mode::OmitNil => format!(
                "{{ let __v = {TO}({b}); if __v != {S}::List(::std::vec::Vec::new()) {{ {} }} }}",
                push("__v")
            ),
        };
        s.push_str(&line);
    }
    s
}

fn sexp_of(item: &Item) -> String {
    let body = match &item.body {
        Body::Struct(Fields::Unit) => format!("{S}::List(::std::vec::Vec::new())"),
        Body::Struct(Fields::Tuple(1)) => format!("{TO}(&self.0)"),
        Body::Struct(f @ Fields::Tuple(n)) => format!(
            "let {} = self; {S}::List(::std::vec![{}])",
            pattern("Self", f),
            (0..*n)
                .map(|i| format!("{TO}({})", bind(i)))
                .collect::<Vec<_>>()
                .join(", ")
        ),
        Body::Struct(f @ Fields::Named(fields)) => format!(
            "let {} = self; let mut __l = ::std::vec::Vec::new(); {} {S}::List(__l)",
            pattern("Self", f),
            record_to(fields)
        ),
        Body::Enum(variants) if variants.is_empty() => "match *self {}".to_owned(),
        Body::Enum(variants) => {
            let mut arms = String::new();
            for v in variants {
                let pat = pattern(&format!("Self::{}", v.name), &v.fields);
                let tag = format!("{S}::atom({:?})", v.key);
                let e = match &v.fields {
                    Fields::Unit => tag,
                    Fields::Tuple(n) => {
                        let a: Vec<String> =
                            (0..*n).map(|i| format!("{TO}({})", bind(i))).collect();
                        format!("{S}::List(::std::vec![{tag}, {}])", a.join(", "))
                    }
                    Fields::Named(fields) => {
                        format!(
                            "{{ let mut __l = ::std::vec![{tag}]; {} {S}::List(__l) }}",
                            record_to(fields)
                        )
                    }
                };
                write!(arms, "{pat} => {e}, ").expect("String write");
            }
            format!("match self {{ {arms} }}")
        }
    };
    format!(
        "{} {{ fn sexp_of(&self) -> {S} {{ {body} }} }}",
        header(item, "::sexp::SexpOf")
    )
}

fn record_of(path: &str, fields: &[Field], open: &str) -> String {
    let kinds: Vec<String> = fields
        .iter()
        .map(|f| {
            let k = if matches!(f.mode, Mode::Bool) {
                "Bool"
            } else {
                "Value"
            };
            format!("({:?}, ::sexp::record::Kind::{k})", f.key)
        })
        .collect();
    let mut s = format!(
        "const __SPEC: &[(&str, ::sexp::record::Kind)] = &[{}]; let mut __r = {open}?; ",
        kinds.join(", ")
    );
    if fields.is_empty() {
        write!(s, "__r.finish()?; {OK}({path} {{}})").expect("String write");
        return s;
    }
    let mut arms = String::new();
    for (i, f) in fields.iter().enumerate() {
        let conv = match &f.mode {
            Mode::Required => format!("__r.required({i}, {OF})"),
            Mode::Default(e) => format!("__r.or_else({i}, {OF}, || {OK}({e}))"),
            Mode::Option => format!(
                "__r.or_else({i}, |__s| {OF}(__s).map(::core::option::Option::Some), || {OK}(::core::option::Option::None))"
            ),
            Mode::List => {
                format!("__r.or_else({i}, {OF}, || {OK}(::core::default::Default::default()))")
            }
            Mode::Bool => format!("__r.flag({i})"),
            Mode::OmitNil => {
                format!("__r.or_else({i}, {OF}, || {OF}(&{S}::List(::std::vec::Vec::new())))")
            }
        };
        writeln!(s, "let mut {} = ::core::option::Option::None;", bind(i)).expect("String write");
        write!(arms, "{i} => {} = {conv}?, ", bind(i)).expect("String write");
    }
    let binds: Vec<String> = (0..fields.len()).map(bind).collect();
    let somes: Vec<String> = binds
        .iter()
        .map(|b| format!("::core::option::Option::Some({b})"))
        .collect();
    let init: Vec<String> = fields
        .iter()
        .enumerate()
        .map(|(i, f)| format!("{}: {}", f.name, bind(i)))
        .collect();
    write!(
        s,
        "for __i in __r.order() {{ match __i {{ {arms} _ => {{}} }} }} \
         __r.finish()?; \
         let ({},) = ({},) else {{ ::core::unreachable!() }}; \
         {OK}({path} {{ {} }})",
        somes.join(", "),
        binds.join(", "),
        init.join(", ")
    )
    .expect("String write");
    s
}

fn tuple_of(path: &str, n: usize, items: &str) -> String {
    let a: Vec<String> = (0..n).map(|i| format!("{OF}(&{items}[{i}])?")).collect();
    format!("{path}({})", a.join(", "))
}

fn enum_of(item: &Item, variants: &[Variant]) -> String {
    if variants.is_empty() {
        return format!(
            "{ERR}(::sexp::OfSexpError::new(::std::format!(\"{{}}_of_sexp: trying to convert an empty type\", __CALLER), __sexp))"
        );
    }
    let sum = |k: &str| {
        format!("{ERR}(::sexp::record::sum_error(__CALLER, ::sexp::record::Sum::{k}, __sexp))")
    };
    let pat = |v: &Variant| {
        let mut p = format!("b{:?}", v.key);
        if let Some(a) = &v.alias {
            write!(p, " | b{a:?}").expect("String write");
        }
        p
    };
    let (mut atom, mut list) = (String::new(), String::new());
    for v in variants {
        let path = format!("Self::{}", v.name);
        let p = pat(v);
        match &v.fields {
            Fields::Unit => {
                write!(atom, "{p} => {OK}({path}), ").expect("String write");
                write!(list, "{p} => {}, ", sum("NoArgs")).expect("String write");
            }
            Fields::Tuple(n) => {
                write!(atom, "{p} => {}, ", sum("TakesArgs")).expect("String write");
                write!(
                    list,
                    "{p} => match __args {{ __a if __a.len() == {n} => {OK}({}), _ => {}, }}, ",
                    tuple_of(&path, *n, "__a"),
                    sum("IncorrectArgs(__tag)")
                )
                .expect("String write");
            }
            Fields::Named(fields) => {
                write!(atom, "{p} => {}, ", sum("TakesArgs")).expect("String write");
                let open = format!(
                    "::sexp::record::Record::fields(__CALLER, __sexp, __args, __SPEC, {})",
                    item.allow_extra_fields
                );
                write!(list, "{p} => {{ {} }}, ", record_of(&path, fields, &open))
                    .expect("String write");
            }
        }
    }
    format!(
        "match __sexp {{ \
             {S}::Atom(__a) => match __a.as_slice() {{ {atom} _ => {}, }}, \
             {S}::List(__l) => match __l.split_first() {{ \
                 ::core::option::Option::Some(({S}::Atom(__tag), __args)) => match __tag.as_slice() {{ {list} _ => {}, }}, \
                 ::core::option::Option::Some(({S}::List(_), _)) => {}, \
                 ::core::option::Option::None => {}, \
             }}, \
         }}",
        sum("Unexpected"),
        sum("Unexpected"),
        sum("NestedList"),
        sum("EmptyList")
    )
}

fn of_sexp(item: &Item) -> String {
    let body = match &item.body {
        Body::Struct(Fields::Unit) => {
            "<() as ::sexp::OfSexp>::of_sexp(__sexp).map(|()| Self)".to_owned()
        }
        Body::Struct(Fields::Tuple(1)) => format!("{OF}(__sexp).map(Self)"),
        Body::Struct(Fields::Tuple(n)) => format!(
            "match __sexp {{ {S}::List(__l) if __l.len() == {n} => {OK}({}), _ => {ERR}(::sexp::record::tuple_error(__CALLER, {n}, __sexp)), }}",
            tuple_of("Self", *n, "__l")
        ),
        Body::Struct(Fields::Named(fields)) => {
            let open = format!(
                "::sexp::record::Record::new(__CALLER, __sexp, __SPEC, {})",
                item.allow_extra_fields
            );
            record_of("Self", fields, &open)
        }
        Body::Enum(variants) => enum_of(item, variants),
    };
    let caller = match &item.body {
        Body::Struct(Fields::Unit | Fields::Tuple(1)) => String::new(),
        _ => caller(item),
    };
    format!(
        "{} {{ fn of_sexp(__sexp: &{S}) -> ::core::result::Result<Self, ::sexp::OfSexpError> {{ {caller} {body} }} }}",
        header(item, "::sexp::OfSexp")
    )
}
