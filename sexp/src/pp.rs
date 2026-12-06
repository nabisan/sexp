use std::borrow::Cow;
use std::collections::VecDeque;

const MARGIN: i64 = 78;
const MAX_INDENT: i64 = 68;
const INFINITY: i64 = 1_000_000_010;

#[derive(Clone, Copy, PartialEq, Eq)]
enum BoxKind {
    Hov,
    Box,
    Fits,
}

enum Token<'a> {
    Text(Cow<'a, str>),
    Begin(i64, BoxKind),
    End,
    Break { width: i64, offset: i64 },
    Newline,
}

struct Elem<'a> {
    size: i64,
    token: Token<'a>,
    length: i64,
}

struct Scan {
    left_total: i64,
    elem: Option<(u64, bool)>,
}

struct Open {
    kind: BoxKind,
    width: i64,
}

pub(crate) struct Pp<'a> {
    queue: VecDeque<Elem<'a>>,
    base: u64,
    scan: Vec<Scan>,
    boxes: Vec<Open>,
    space_left: i64,
    current_indent: i64,
    is_new_line: bool,
    left_total: i64,
    right_total: i64,
    depth: usize,
    out: String,
}

impl<'a> Pp<'a> {
    pub(crate) fn new() -> Pp<'a> {
        let mut pp = Pp {
            queue: VecDeque::new(),
            base: 0,
            scan: vec![Scan {
                left_total: -1,
                elem: None,
            }],
            boxes: Vec::new(),
            space_left: MARGIN,
            current_indent: 0,
            is_new_line: true,
            left_total: 1,
            right_total: 1,
            depth: 1,
            out: String::new(),
        };
        pp.queue.push_back(Elem {
            size: -1,
            token: Token::Begin(0, BoxKind::Hov),
            length: 0,
        });
        pp.scan.push(Scan {
            left_total: 1,
            elem: Some((0, false)),
        });
        pp
    }

    fn get(&mut self, id: u64) -> Option<&mut Elem<'a>> {
        let i = usize::try_from(id.checked_sub(self.base)?).ok()?;
        self.queue.get_mut(i)
    }

    fn newline(&mut self, offset: i64, width: i64) {
        self.out.push('\n');
        self.is_new_line = true;
        let indent = (MARGIN - width + offset).min(MAX_INDENT);
        self.current_indent = indent;
        self.space_left = MARGIN - indent;
        self.spaces(indent);
    }

    fn spaces(&mut self, n: i64) {
        self.out
            .extend(std::iter::repeat_n(' ', usize::try_from(n).unwrap_or(0)));
    }

    fn same_line(&mut self, width: i64) {
        self.space_left -= width;
        self.spaces(width);
    }

    fn force_break_line(&mut self) {
        match self.boxes.last() {
            None => self.out.push('\n'),
            Some(b) => {
                if b.width > self.space_left && b.kind != BoxKind::Fits {
                    self.newline(0, b.width);
                }
            }
        }
    }

    fn format(&mut self, size: i64, token: Token<'a>) {
        match token {
            Token::Text(s) => {
                self.space_left -= size;
                self.out.push_str(&s);
                self.is_new_line = false;
            }
            Token::Begin(off, kind) => {
                if MARGIN - self.space_left > MAX_INDENT {
                    self.force_break_line();
                }
                let width = self.space_left - off;
                let kind = if size > self.space_left {
                    kind
                } else {
                    BoxKind::Fits
                };
                self.boxes.push(Open { kind, width });
            }
            Token::End => {
                self.boxes.pop();
            }
            Token::Newline => match self.boxes.last() {
                None => self.out.push('\n'),
                Some(b) => {
                    let width = b.width;
                    self.newline(0, width);
                }
            },
            Token::Break { width, offset } => {
                let Some(b) = self.boxes.last() else { return };
                let bw = b.width;
                match b.kind {
                    BoxKind::Hov => {
                        if size > self.space_left {
                            self.newline(offset, bw);
                        } else {
                            self.same_line(width);
                        }
                    }
                    BoxKind::Box => {
                        if self.is_new_line {
                            self.same_line(width);
                        } else if size > self.space_left
                            || self.current_indent > MARGIN - bw + offset
                        {
                            self.newline(offset, bw);
                        } else {
                            self.same_line(width);
                        }
                    }
                    BoxKind::Fits => self.same_line(width),
                }
            }
        }
    }

    fn advance_left(&mut self) {
        while let Some(front) = self.queue.front() {
            let pending = self.right_total - self.left_total;
            if front.size < 0 && pending < self.space_left {
                return;
            }
            let e = self.queue.pop_front().expect("front exists");
            self.base += 1;
            let size = if e.size < 0 { INFINITY } else { e.size };
            self.format(size, e.token);
            self.left_total += e.length;
        }
    }

    fn enqueue(&mut self, e: Elem<'a>) -> u64 {
        self.right_total += e.length;
        self.queue.push_back(e);
        self.base + self.queue.len() as u64 - 1
    }

    fn set_size(&mut self, is_break: bool) {
        let Some(top) = self.scan.last() else { return };
        if top.left_total < self.left_total {
            self.scan.clear();
            self.scan.push(Scan {
                left_total: -1,
                elem: None,
            });
            return;
        }
        let Some((id, elem_is_break)) = top.elem else {
            return;
        };
        if elem_is_break != is_break {
            return;
        }
        let right_total = self.right_total;
        if let Some(e) = self.get(id) {
            e.size += right_total;
        }
        self.scan.pop();
    }

    fn scan_push(&mut self, set: bool, e: Elem<'a>) {
        let is_break = matches!(e.token, Token::Break { .. });
        let id = self.enqueue(e);
        if set {
            self.set_size(true);
        }
        self.scan.push(Scan {
            left_total: self.right_total,
            elem: Some((id, is_break)),
        });
    }

    pub(crate) fn open_box(&mut self, indent: i64) {
        self.depth += 1;
        let e = Elem {
            size: -self.right_total,
            token: Token::Begin(indent, BoxKind::Box),
            length: 0,
        };
        self.scan_push(false, e);
    }

    pub(crate) fn close_box(&mut self) {
        if self.depth > 1 {
            self.enqueue(Elem {
                size: 0,
                token: Token::End,
                length: 0,
            });
            self.set_size(true);
            self.set_size(false);
            self.depth -= 1;
        }
    }

    pub(crate) fn text(&mut self, s: impl Into<Cow<'a, str>>) {
        let s = s.into();
        let n = i64::try_from(s.len()).unwrap_or(INFINITY);
        self.enqueue(Elem {
            size: n,
            token: Token::Text(s),
            length: n,
        });
        self.advance_left();
    }

    pub(crate) fn space(&mut self) {
        let e = Elem {
            size: -self.right_total,
            token: Token::Break {
                width: 1,
                offset: 0,
            },
            length: 1,
        };
        self.scan_push(true, e);
    }

    pub(crate) fn force_newline(&mut self) {
        self.enqueue(Elem {
            size: 0,
            token: Token::Newline,
            length: 0,
        });
        self.advance_left();
    }

    pub(crate) fn finish(mut self) -> String {
        while self.depth > 1 {
            self.close_box();
        }
        self.right_total = INFINITY;
        self.advance_left();
        self.out
    }
}
