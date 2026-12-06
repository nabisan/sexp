use std::fmt;
use std::mem;

use crate::Sexp;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Mode {
    Single,
    Many,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Pos {
    pub line: usize,
    pub col: usize,
    pub offset: usize,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Reason {
    CommentTokenInUnquotedAtom { pipe: bool },
    UnexpectedCharParsingDecEscape,
    UnexpectedCharParsingHexEscape,
    UnexpectedCharacterAfterCr { at_eof: bool },
    UnterminatedBlockComment,
    UnterminatedQuotedString,
    ClosedParenWithoutOpened,
    EscapeSequenceOutOfRange,
    NoSexpFoundInInput,
    SexpCommentWithoutSexp,
    TooManySexps,
    UnclosedParen,
}

impl Reason {
    pub fn message(self) -> &'static str {
        match self {
            Reason::UnexpectedCharParsingHexEscape => "unterminated hexadecimal escape sequence",
            Reason::UnexpectedCharParsingDecEscape => "unterminated decimal escape sequence",
            Reason::UnterminatedQuotedString => "unterminated quoted string",
            Reason::UnterminatedBlockComment => "unterminated block comment",
            Reason::EscapeSequenceOutOfRange => "escape sequence in quoted string out of range",
            Reason::UnclosedParen => "unclosed parentheses at end of input",
            Reason::TooManySexps => "s-expression followed by data",
            Reason::ClosedParenWithoutOpened => "unexpected character: ')'",
            Reason::CommentTokenInUnquotedAtom { pipe: true } => "illegal end of comment",
            Reason::CommentTokenInUnquotedAtom { pipe: false } => "comment tokens in unquoted atom",
            Reason::SexpCommentWithoutSexp => "unterminated sexp comment",
            Reason::UnexpectedCharacterAfterCr { at_eof: true } => {
                "unexpected end of input after carriage return"
            }
            Reason::UnexpectedCharacterAfterCr { at_eof: false } => {
                "unexpected character after carriage return"
            }
            Reason::NoSexpFoundInInput => "no s-expression found in input",
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct ParseError {
    pub pos: Pos,
    pub reason: Reason,
}

impl fmt::Display for ParseError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(
            f,
            "line {}, character {}: {}",
            self.pos.line,
            self.pos.col,
            self.reason.message()
        )
    }
}

impl std::error::Error for ParseError {}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum State {
    Whitespace,
    AfterCr,
    Atom,
    AtomHash,
    AtomPipe,
    LineComment,
    Hash,
    Quoted,
    Escape,
    EscapeCr,
    Dec1,
    Dec2,
    Hex1,
    Hex2,
    SkipIndent,
    Block,
    BlockPipe,
    BlockHash,
    BlockQuoted,
    BlockEscape,
    BlockEscapeCr,
    BlockDec1,
    BlockDec2,
    BlockHex1,
    BlockHex2,
    BlockSkipIndent,
}

const fn atom_byte(c: u8) -> bool {
    !matches!(
        c,
        b'\t' | b'\x0c' | b' ' | b'\n' | b'\r' | b'"' | b'#' | b'(' | b')' | b';' | b'|'
    )
}

const fn quoted_byte(c: u8) -> bool {
    !matches!(c, b'\n' | b'"' | b'\\')
}

fn hex(c: u8) -> Option<u32> {
    char::from(c).to_digit(16)
}

fn dec(c: u8) -> Option<u32> {
    c.is_ascii_digit().then(|| u32::from(c - b'0'))
}

type Emit<'a> = &'a mut dyn FnMut(Sexp);

#[derive(Debug)]
pub struct Parser {
    mode: Mode,
    state: State,
    atom: Vec<u8>,
    frames: Vec<Vec<Sexp>>,
    depth: usize,
    ignoring: Vec<usize>,
    block_depth: usize,
    escaped: u32,
    full_sexps: usize,
    line: usize,
    offset: usize,
    bol: usize,
    error: Option<ParseError>,
}

impl Parser {
    pub fn new(mode: Mode) -> Parser {
        Parser {
            mode,
            state: State::Whitespace,
            atom: Vec::new(),
            frames: Vec::new(),
            depth: 0,
            ignoring: Vec::new(),
            block_depth: 0,
            escaped: 0,
            full_sexps: 0,
            line: 1,
            offset: 0,
            bol: 0,
            error: None,
        }
    }

    fn fail(&mut self, reason: Reason) -> ParseError {
        let e = ParseError {
            pos: Pos {
                line: self.line,
                col: self.offset - self.bol,
                offset: self.offset,
            },
            reason,
        };
        self.error = Some(e);
        e
    }

    fn is_ignoring(&self) -> bool {
        !self.ignoring.is_empty()
    }

    fn check_new_sexp(&mut self) -> Result<(), ParseError> {
        if self.mode == Mode::Single && self.full_sexps > 0 && !self.is_ignoring() {
            return Err(self.fail(Reason::TooManySexps));
        }
        Ok(())
    }

    fn first(&mut self, c: u8) -> Result<(), ParseError> {
        self.check_new_sexp()?;
        self.atom.push(c);
        Ok(())
    }

    fn sexp_added(&mut self, v: Option<Sexp>, emit: Emit<'_>) -> Result<(), ParseError> {
        let is_comment = match self.ignoring.last() {
            Some(&d) if d > self.depth => return Err(self.fail(Reason::SexpCommentWithoutSexp)),
            Some(&d) if d == self.depth => {
                self.ignoring.pop();
                true
            }
            _ => false,
        };
        if !self.is_ignoring() && self.depth == 0 {
            if !is_comment {
                self.full_sexps += 1;
                if let Some(v) = v {
                    emit(v);
                }
            }
        } else if let Some(v) = v {
            self.frames.last_mut().expect("open frame").push(v);
        }
        Ok(())
    }

    fn push_atom(&mut self, emit: Emit<'_>) -> Result<(), ParseError> {
        let a = mem::take(&mut self.atom);
        let v = (!self.is_ignoring()).then(|| Sexp::Atom(a));
        self.sexp_added(v, emit)
    }

    fn open(&mut self) -> Result<(), ParseError> {
        self.check_new_sexp()?;
        self.depth += 1;
        if !self.is_ignoring() {
            self.frames.push(Vec::new());
        }
        Ok(())
    }

    fn close(&mut self, emit: Emit<'_>) -> Result<(), ParseError> {
        if self.depth == 0 {
            return Err(self.fail(Reason::ClosedParenWithoutOpened));
        }
        let v = if self.is_ignoring() {
            None
        } else {
            Some(Sexp::List(self.frames.pop().expect("open frame")))
        };
        self.depth -= 1;
        self.sexp_added(v, emit)
    }

    fn eoi_check(&mut self) -> Result<(), ParseError> {
        if self.depth > 0 {
            return Err(self.fail(Reason::UnclosedParen));
        }
        if self.is_ignoring() {
            return Err(self.fail(Reason::SexpCommentWithoutSexp));
        }
        if self.full_sexps == 0 && self.mode == Mode::Single {
            return Err(self.fail(Reason::NoSexpFoundInInput));
        }
        Ok(())
    }

    // Shared tail of Atom, AtomHash, AtomPipe and Hash: a delimiter ends the atom.
    fn end_atom(&mut self, c: u8, emit: Emit<'_>) -> Result<State, ParseError> {
        self.push_atom(emit)?;
        self.whitespace(c, emit)
    }

    fn whitespace(&mut self, c: u8, emit: Emit<'_>) -> Result<State, ParseError> {
        Ok(match c {
            b'\t' | b'\x0c' | b' ' | b'\n' => State::Whitespace,
            b'\r' => State::AfterCr,
            b'"' => {
                self.check_new_sexp()?;
                State::Quoted
            }
            b'#' => State::Hash,
            b'(' => {
                self.open()?;
                State::Whitespace
            }
            b')' => {
                self.close(emit)?;
                State::Whitespace
            }
            b';' => State::LineComment,
            b'|' => {
                self.first(c)?;
                State::AtomPipe
            }
            _ => {
                self.first(c)?;
                State::Atom
            }
        })
    }

    fn step(&mut self, c: u8, emit: Emit<'_>) -> Result<State, ParseError> {
        use State as S;
        match self.state {
            S::Whitespace => self.whitespace(c, emit),
            S::AfterCr | S::LineComment => self.line(c),
            S::Atom | S::AtomHash | S::AtomPipe => self.atom_char(c, emit),
            S::Hash => self.hash(c, emit),
            S::Quoted | S::SkipIndent | S::Escape | S::EscapeCr => self.quoted(c, emit),
            S::Block | S::BlockPipe | S::BlockHash => Ok(self.block(c)),
            S::BlockQuoted | S::BlockEscape | S::BlockEscapeCr | S::BlockSkipIndent => {
                Ok(self.block_quoted(c))
            }
            S::Dec1
            | S::Dec2
            | S::Hex1
            | S::Hex2
            | S::BlockDec1
            | S::BlockDec2
            | S::BlockHex1
            | S::BlockHex2 => self.numeric(c),
        }
    }

    fn line(&mut self, c: u8) -> Result<State, ParseError> {
        match (self.state, c) {
            (_, b'\n') => Ok(State::Whitespace),
            (State::AfterCr, _) => {
                Err(self.fail(Reason::UnexpectedCharacterAfterCr { at_eof: false }))
            }
            (_, b'\r') => Ok(State::AfterCr),
            _ => Ok(State::LineComment),
        }
    }

    fn atom_char(&mut self, c: u8, emit: Emit<'_>) -> Result<State, ParseError> {
        let next = match (self.state, c) {
            (State::AtomHash, b'|') | (State::AtomPipe, b'#') => {
                let pipe = self.atom == b"|";
                return Err(self.fail(Reason::CommentTokenInUnquotedAtom { pipe }));
            }
            (_, b'#') => State::AtomHash,
            (_, b'|') => State::AtomPipe,
            _ if atom_byte(c) => State::Atom,
            _ => return self.end_atom(c, emit),
        };
        self.atom.push(c);
        Ok(next)
    }

    fn hash(&mut self, c: u8, emit: Emit<'_>) -> Result<State, ParseError> {
        match c {
            b';' => {
                self.ignoring.push(self.depth);
                Ok(State::Whitespace)
            }
            b'|' => {
                self.block_depth += 1;
                Ok(State::Block)
            }
            _ => {
                self.first(b'#')?;
                self.state = State::Atom;
                self.atom_char(c, emit)
            }
        }
    }

    fn escape(&mut self, c: u8) -> Option<State> {
        let comment = self.state == State::BlockEscape;
        Some(match c {
            b'0'..=b'9' => {
                self.escaped = u32::from(c - b'0');
                if comment {
                    State::BlockDec1
                } else {
                    State::Dec1
                }
            }
            b'\n' if comment => State::BlockSkipIndent,
            b'\n' => State::SkipIndent,
            b'\r' if comment => State::BlockEscapeCr,
            b'\r' => State::EscapeCr,
            b'x' if comment => State::BlockHex1,
            b'x' => State::Hex1,
            _ => return None,
        })
    }

    fn quoted(&mut self, c: u8, emit: Emit<'_>) -> Result<State, ParseError> {
        use State as S;
        if self.state == S::Escape {
            if let Some(next) = self.escape(c) {
                return Ok(next);
            }
            let b = match c {
                b'n' => b'\n',
                b'r' => b'\r',
                b'b' => 8,
                b't' => b'\t',
                b'\\' | b'\'' | b'"' => c,
                _ => {
                    self.atom.push(b'\\');
                    c
                }
            };
            self.atom.push(b);
            return Ok(S::Quoted);
        }
        match (self.state, c) {
            (S::EscapeCr, b'\n') | (S::SkipIndent, b'\t' | b' ') => Ok(S::SkipIndent),
            (S::EscapeCr, _) => {
                self.atom.push(b'\r');
                self.state = S::Quoted;
                self.quoted(c, emit)
            }
            (_, b'"') => {
                let a = mem::take(&mut self.atom);
                let v = (!self.is_ignoring()).then(|| Sexp::Atom(a));
                self.sexp_added(v, emit)?;
                Ok(S::Whitespace)
            }
            (_, b'\\') => Ok(S::Escape),
            _ => {
                self.atom.push(c);
                Ok(S::Quoted)
            }
        }
    }

    fn block(&mut self, c: u8) -> State {
        match (self.state, c) {
            (_, b'"') => State::BlockQuoted,
            (State::BlockPipe, b'#') => {
                self.block_depth -= 1;
                if self.block_depth == 0 {
                    State::Whitespace
                } else {
                    State::Block
                }
            }
            (State::BlockHash, b'|') => {
                self.block_depth += 1;
                State::Block
            }
            (_, b'|') => State::BlockPipe,
            (_, b'#') => State::BlockHash,
            _ => State::Block,
        }
    }

    fn block_quoted(&mut self, c: u8) -> State {
        use State as S;
        if self.state == S::BlockEscape {
            return self.escape(c).unwrap_or(S::BlockQuoted);
        }
        match (self.state, c) {
            (S::BlockEscapeCr, b'\n') | (S::BlockSkipIndent, b'\t' | b' ') => S::BlockSkipIndent,
            (_, b'"') => S::Block,
            (_, b'\\') => S::BlockEscape,
            _ => S::BlockQuoted,
        }
    }

    fn numeric(&mut self, c: u8) -> Result<State, ParseError> {
        use State as S;
        let (next, radix) = match self.state {
            S::Dec1 => (S::Dec2, 10),
            S::BlockDec1 => (S::BlockDec2, 10),
            S::Dec2 => (S::Quoted, 10),
            S::BlockDec2 => (S::BlockQuoted, 10),
            S::Hex1 => (S::Hex2, 16),
            S::BlockHex1 => (S::BlockHex2, 16),
            S::Hex2 => (S::Quoted, 16),
            _ => (S::BlockQuoted, 16),
        };
        let digit = if radix == 10 { dec(c) } else { hex(c) };
        let Some(d) = digit else {
            return Err(self.fail(if radix == 10 {
                Reason::UnexpectedCharParsingDecEscape
            } else {
                Reason::UnexpectedCharParsingHexEscape
            }));
        };
        let v = self.escaped * radix + d;
        if !matches!(next, S::Quoted | S::BlockQuoted) {
            self.escaped = v;
            return Ok(next);
        }
        self.escaped = 0;
        let Ok(b) = u8::try_from(v) else {
            return Err(self.fail(Reason::EscapeSequenceOutOfRange));
        };
        if next == S::Quoted {
            self.atom.push(b);
        }
        Ok(next)
    }

    pub fn feed(&mut self, input: &[u8], on_sexp: &mut impl FnMut(Sexp)) -> Result<(), ParseError> {
        if let Some(e) = self.error {
            return Err(e);
        }
        let mut i = 0;
        while i < input.len() {
            let c = input[i];
            match self.state {
                State::Atom if atom_byte(c) => {
                    let n = input[i..].iter().take_while(|&&b| atom_byte(b)).count();
                    self.atom.extend_from_slice(&input[i..i + n]);
                    self.offset += n;
                    i += n;
                    continue;
                }
                State::Quoted if quoted_byte(c) => {
                    let n = input[i..].iter().take_while(|&&b| quoted_byte(b)).count();
                    self.atom.extend_from_slice(&input[i..i + n]);
                    self.offset += n;
                    i += n;
                    continue;
                }
                _ => {}
            }
            self.state = self.step(c, on_sexp)?;
            self.offset += 1;
            if c == b'\n' {
                self.bol = self.offset;
                self.line += 1;
            }
            i += 1;
        }
        Ok(())
    }

    pub fn eoi(&mut self, on_sexp: &mut impl FnMut(Sexp)) -> Result<(), ParseError> {
        use State as S;
        if let Some(e) = self.error {
            return Err(e);
        }
        match self.state {
            S::Whitespace | S::LineComment => {}
            S::AfterCr => {
                return Err(self.fail(Reason::UnexpectedCharacterAfterCr { at_eof: true }));
            }
            S::Atom | S::AtomHash | S::AtomPipe => self.push_atom(on_sexp)?,
            S::Hash => {
                self.first(b'#')?;
                self.push_atom(on_sexp)?;
            }
            S::Quoted
            | S::Escape
            | S::EscapeCr
            | S::Dec1
            | S::Dec2
            | S::Hex1
            | S::Hex2
            | S::SkipIndent => return Err(self.fail(Reason::UnterminatedQuotedString)),
            S::Block
            | S::BlockPipe
            | S::BlockHash
            | S::BlockQuoted
            | S::BlockEscape
            | S::BlockEscapeCr
            | S::BlockDec1
            | S::BlockDec2
            | S::BlockHex1
            | S::BlockHex2
            | S::BlockSkipIndent => return Err(self.fail(Reason::UnterminatedBlockComment)),
        }
        self.eoi_check()
    }
}

pub fn parse(input: &[u8]) -> Result<Sexp, ParseError> {
    let mut p = Parser::new(Mode::Single);
    let mut out = None;
    let mut keep = |s| out = Some(s);
    p.feed(input, &mut keep)?;
    p.eoi(&mut keep)?;
    Ok(out.expect("Single mode parsed one sexp"))
}

pub fn parse_many(input: &[u8]) -> Result<Vec<Sexp>, ParseError> {
    let mut p = Parser::new(Mode::Many);
    let mut out = Vec::new();
    let mut keep = |s| out.push(s);
    p.feed(input, &mut keep)?;
    p.eoi(&mut keep)?;
    Ok(out)
}
