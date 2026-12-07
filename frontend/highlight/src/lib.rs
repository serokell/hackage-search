//! The structure of the pattern in the search field, compiled to WebAssembly.
//!
//! Patterns are parsed by regex-syntax, the parser of the backend, set up as
//! the backend sets it up, so the search field accepts and rejects the same
//! patterns as the search. See Note [Parser setup].
//!
//! The front end calls the exports in `wasm` on every change of the field, and
//! renders the pattern from the tokens and nodes. See render_pattern in
//! main.ts.

use regex_syntax::ast::{
    self, Ast, ClassBracketed, ClassSet, ClassSetBinaryOpKind, ClassSetItem, GroupKind, Literal,
    LiteralKind, Span, SpecialLiteralKind,
};

/// The kinds of tokens and nodes, mirrored in main.ts.
pub mod kind {
    // Tokens
    pub const LITERAL: u32 = 0;
    pub const ESCAPE: u32 = 1; // \n \t \x41 \u{1F600}: notation for a character
    pub const CLASS_PERL: u32 = 2; // \d \w \s and [:alpha:]
    pub const CLASS_UNICODE: u32 = 3; // \pL \p{Greek} \P{...}
    pub const CLASS_BRACKET: u32 = 4; // [ ] and the ^ of [^...]
    pub const CLASS_RANGE: u32 = 5; // the - of a-z
    pub const CLASS_OP: u32 = 6; // && -- ~~
    pub const GROUP: u32 = 7; // ( (?: (?i: (?P< > )
    pub const GROUP_NAME: u32 = 8;
    pub const FLAGS: u32 = 9; // (?i)
    pub const ALTERNATION: u32 = 10;
    pub const REPETITION: u32 = 11; // * + ? {n,m} and the lazy ?
    pub const ANCHOR: u32 = 12; // ^ $ \A \z \b \B \b{start}
    pub const DOT: u32 = 13;
    pub const COMMENT: u32 = 14; // # ... in x mode
    pub const ESCAPE_MARK: u32 = 15; // the \ of \. \[ \%, whose character is a LITERAL

    // Nodes
    pub const NODE_GROUP: u32 = 0;
    pub const NODE_CLASS: u32 = 1; // [...]
    pub const NODE_REPETITION: u32 = 2; // the operand and the operator
}

/// The leaves of the syntax tree, and the punctuation of its nodes.
/// Offsets are in UTF-16 code units, as JavaScript strings are indexed.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Token {
    pub start: u32,
    pub end: u32,
    pub kind: u32,
}

/// The nodes of the syntax tree that have children: they nest, and each token
/// is either inside of a node or outside of it.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Node {
    pub start: u32,
    pub end: u32,
    pub kind: u32,
    /// Not closed in the pattern, and so extends to its end; see
    /// Note [Preview]
    pub unclosed: bool,
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct Highlighting {
    /// Sorted and non-overlapping. Some parts of a pattern, such as
    /// whitespace in x mode, are not in any.
    pub tokens: Vec<Token>,
    /// Sorted so that each comes before those nested in it.
    pub nodes: Vec<Node>,
}

/* Note [Parser setup]
~~~~~~~~~~~~~~~~~~~~~~
The backend parses patterns with regex-syntax (check_syntax in
backend/core/src/lib.rs) with the options of grep-regex: nest_limit 249, octal
off, ignore_whitespace off. The options set by the backend (line_terminator,
ban_byte, size limits) only take effect after parsing. So the same is done
here.

Errors aren't reported here: the backend reports them when the pattern is
searched for, along with those of the checks that come after parsing, which
aren't done here, such as unknown Unicode classes like \p{Nonsense}.
*/

/* Note [Preview]
~~~~~~~~~~~~~~~~~
A pattern is mostly typed while it doesn't parse: right after `(`, everything
up to the matching `)` is in an unclosed group. So that its structure doesn't
disappear and come back as it's typed, a pattern with an error is shown as the
longest prefix that parses once its unclosed groups and classes are closed,
followed by the rest as plain text:

  * An unclosed group or class is closed by adding `)` or `]`, which isn't
    shown. Its node is marked as unclosed, and extends to the end.
  * Any other error cuts the prefix short at its start; or, if it's at the
    end, as in `\p{Gr`, a char before it.

The parser reports unclosed groups and classes only at the end, so the added
brackets change nothing before them. Error positions only decide how much of
the pattern is shown with its structure: what's searched for is the pattern
as it's typed, and the backend reports its errors.

Each step adds a bracket, at most as many as there are in the prefix, or cuts
the prefix short, so the loop ends. More brackets are needed if they're
swallowed, as in `(\` or by a comment in x mode, or are part of the class,
as in `[`, and then the prefix is cut short instead.
*/

pub fn highlight(pattern: &str) -> Highlighting {
    let offsets = Offsets::new(pattern);
    preview(pattern).map(|(src, parsed, len)| offsets.highlighting(&src, &parsed, len)).unwrap_or_default()
}

fn parse(pattern: &str) -> Result<ast::WithComments, ast::Error> {
    ast::parse::ParserBuilder::new()
        .nest_limit(249)
        .octal(false)
        .ignore_whitespace(false)
        .build()
        .parse_with_comments(pattern)
}

/// The string to show the structure of, the prefix of the pattern with the
/// brackets that close it, as parsed, and the length of the prefix. See
/// Note [Preview]
fn preview(pattern: &str) -> Option<(String, ast::WithComments, usize)> {
    let mut len = pattern.len();
    let mut closers = String::new();
    loop {
        let src = format!("{}{closers}", &pattern[..len]);
        let e = match parse(&src) {
            Ok(parsed) => return Some((src, parsed, len)),
            Err(e) => e,
        };
        let brackets = pattern[..len].matches(['(', '[']).count();
        match e.kind() {
            ast::ErrorKind::GroupUnclosed if closers.len() < brackets => closers.push(')'),
            ast::ErrorKind::ClassUnclosed if closers.len() < brackets => closers.push(']'),
            _ => {
                let start = e.span().start.offset;
                len = match pattern[..len].char_indices().next_back() {
                    _ if start < len && pattern.is_char_boundary(start) => start,
                    Some((before, _)) => before,
                    None => return None, // the empty pattern, which parses
                };
                closers.clear();
            }
        }
    }
}

/// Converts byte offsets into the parsed string (the pattern, or the part
/// shown of it, followed by the brackets that close it) to UTF-16 offsets
/// into the pattern. See Note [Preview]
struct Offsets {
    utf16: Vec<u32>, // by byte offset into the pattern, at char boundaries
}

impl Offsets {
    fn new(pattern: &str) -> Offsets {
        let mut utf16 = vec![0; pattern.len() + 1];
        let mut n = 0;
        for (i, c) in pattern.char_indices() {
            utf16[i] = n;
            n += c.len_utf16() as u32;
        }
        utf16[pattern.len()] = n;
        Offsets { utf16 }
    }

    /// `len` is that of the part of the pattern that was parsed. Nodes that
    /// end past it are unclosed, and extend to the end of the pattern.
    fn highlighting(&self, src: &str, parsed: &ast::WithComments, len: usize) -> Highlighting {
        let mut walker = Walker { src: src.as_bytes(), comments: &parsed.comments, tokens: vec![], nodes: vec![] };
        for comment in &parsed.comments {
            walker.span(&comment.span, kind::COMMENT);
        }
        walker.ast(&parsed.ast);
        let mut tokens: Vec<Token> = walker
            .tokens
            .into_iter()
            .map(|(start, end, kind)| (start.min(len), end.min(len), kind))
            .filter(|&(start, end, _)| start < end)
            .map(|(start, end, kind)| Token { start: self.utf16[start], end: self.utf16[end], kind })
            .collect();
        tokens.sort_by_key(|t| (t.start, std::cmp::Reverse(t.end)));
        // Not a comment inside of an escape, as in `\x{ 4 # c\n}` in x mode.
        let mut end = 0;
        tokens.retain(|t| {
            let outside = end <= t.start;
            end = end.max(t.end);
            outside
        });
        let pattern_end = self.utf16[self.utf16.len() - 1];
        let mut nodes: Vec<Node> = walker
            .nodes
            .into_iter()
            .filter(|&(start, ..)| start < len)
            .map(|(start, end, kind)| {
                let unclosed = end > len;
                let end = if unclosed { pattern_end } else { self.utf16[end] };
                Node { start: self.utf16[start], end, kind, unclosed }
            })
            .collect();
        nodes.sort_by_key(|n| (n.start, std::cmp::Reverse(n.end)));
        Highlighting { tokens, nodes }
    }
}

/// Collects tokens and nodes as byte offsets into the parsed string. Nodes
/// contribute only their own punctuation as tokens, so that tokens don't
/// overlap.
struct Walker<'a> {
    src: &'a [u8],
    comments: &'a [ast::Comment],
    tokens: Vec<(usize, usize, u32)>,
    nodes: Vec<(usize, usize, u32)>, // start, end, kind
}

impl Walker<'_> {
    fn push(&mut self, start: usize, end: usize, kind: u32) {
        if start < end {
            self.tokens.push((start, end, kind));
        }
    }

    fn span(&mut self, span: &Span, kind: u32) {
        self.push(span.start.offset, span.end.offset, kind);
    }

    fn node(&mut self, span: &Span, kind: u32) {
        self.nodes.push((span.start.offset, span.end.offset, kind));
    }

    /// Pushes the first occurrence of the operator between the two offsets
    /// outside of comments. In between, there is nothing else but whitespace
    /// and comments, which are only possible in x mode.
    fn operator(&mut self, from: usize, to: usize, op: &str, kind: u32) {
        let op = op.as_bytes();
        let mut i = from;
        while i + op.len() <= to {
            if let Some(c) = self.comments.iter().find(|c| c.span.start.offset == i) {
                i = c.span.end.offset;
            } else if &self.src[i..i + op.len()] == op {
                return self.push(i, i + op.len(), kind);
            } else {
                i += 1;
            }
        }
    }

    fn ast(&mut self, ast: &Ast) {
        match ast {
            Ast::Empty(_) => {}
            Ast::Flags(flags) => self.span(&flags.span, kind::FLAGS),
            Ast::Literal(literal) => self.literal(literal),
            Ast::Dot(span) => self.span(span, kind::DOT),
            Ast::Assertion(assertion) => self.span(&assertion.span, kind::ANCHOR),
            Ast::ClassUnicode(class) => self.span(&class.span, kind::CLASS_UNICODE),
            Ast::ClassPerl(class) => self.span(&class.span, kind::CLASS_PERL),
            Ast::ClassBracketed(class) => self.bracketed(class),
            Ast::Repetition(rep) => {
                self.node(&rep.span, kind::NODE_REPETITION);
                self.ast(&rep.ast);
                self.span(&rep.op.span, kind::REPETITION);
            }
            Ast::Group(group) => {
                let start = group.span.start.offset;
                let end = group.span.end.offset;
                self.node(&group.span, kind::NODE_GROUP);
                match &group.kind {
                    GroupKind::CaptureIndex(_) => self.push(start, start + 1, kind::GROUP),
                    // (?P<name> or (?<name>
                    GroupKind::CaptureName { name, .. } => {
                        self.push(start, name.span.start.offset, kind::GROUP);
                        self.span(&name.span, kind::GROUP_NAME);
                        self.push(name.span.end.offset, name.span.end.offset + 1, kind::GROUP);
                    }
                    // (?: or (?i-s: where the flags end before the colon
                    GroupKind::NonCapturing(flags) => self.push(start, flags.span.end.offset + 1, kind::GROUP),
                }
                self.ast(&group.ast);
                self.push(end - 1, end, kind::GROUP);
            }
            Ast::Alternation(alt) => {
                for (i, ast) in alt.asts.iter().enumerate() {
                    if i > 0 {
                        let from = alt.asts[i - 1].span().end.offset;
                        self.operator(from, ast.span().start.offset, "|", kind::ALTERNATION);
                    }
                    self.ast(ast);
                }
            }
            Ast::Concat(concat) => {
                for ast in &concat.asts {
                    self.ast(ast);
                }
            }
        }
    }

    /// A character matched as is is a LITERAL, even when escaped, so that
    /// notation and characters are told apart.
    fn literal(&mut self, literal: &Literal) {
        let start = literal.span.start.offset;
        let end = literal.span.end.offset;
        match literal.kind {
            LiteralKind::Verbatim => self.push(start, end, kind::LITERAL),
            LiteralKind::Meta | LiteralKind::Superfluous | LiteralKind::Special(SpecialLiteralKind::Space) => {
                self.push(start, start + 1, kind::ESCAPE_MARK);
                self.push(start + 1, end, kind::LITERAL);
            }
            _ => self.push(start, end, kind::ESCAPE),
        }
    }

    fn bracketed(&mut self, class: &ClassBracketed) {
        let start = class.span.start.offset;
        let end = class.span.end.offset;
        self.node(&class.span, kind::NODE_CLASS);
        self.push(start, start + 1, kind::CLASS_BRACKET);
        if class.negated {
            self.operator(start + 1, end - 1, "^", kind::CLASS_BRACKET);
        }
        self.class_set(&class.kind);
        self.push(end - 1, end, kind::CLASS_BRACKET);
    }

    fn class_set(&mut self, set: &ClassSet) {
        match set {
            ClassSet::Item(item) => self.class_set_item(item),
            ClassSet::BinaryOp(op) => {
                self.class_set(&op.lhs);
                let symbol = match op.kind {
                    ClassSetBinaryOpKind::Intersection => "&&",
                    ClassSetBinaryOpKind::Difference => "--",
                    ClassSetBinaryOpKind::SymmetricDifference => "~~",
                };
                self.operator(op.lhs.span().end.offset, op.rhs.span().start.offset, symbol, kind::CLASS_OP);
                self.class_set(&op.rhs);
            }
        }
    }

    fn class_set_item(&mut self, item: &ClassSetItem) {
        match item {
            ClassSetItem::Empty(_) => {}
            ClassSetItem::Literal(literal) => self.literal(literal),
            ClassSetItem::Range(range) => {
                self.literal(&range.start);
                self.operator(range.start.span.end.offset, range.end.span.start.offset, "-", kind::CLASS_RANGE);
                self.literal(&range.end);
            }
            ClassSetItem::Ascii(class) => self.span(&class.span, kind::CLASS_PERL),
            ClassSetItem::Unicode(class) => self.span(&class.span, kind::CLASS_UNICODE),
            ClassSetItem::Perl(class) => self.span(&class.span, kind::CLASS_PERL),
            ClassSetItem::Bracketed(class) => self.bracketed(class),
            ClassSetItem::Union(union) => {
                for item in &union.items {
                    self.class_set_item(item);
                }
            }
        }
    }
}

/// The interface to the front end: it writes the pattern as UTF-8 to the
/// buffer returned by `input`, then calls `highlight` and reads the result
/// from `output` before the next call.
///
/// The output is
///
///   [number of tokens, number of nodes,
///    start, end, kind (for each token)...,
///    start, end, kind, unclosed (for each node)...]
///
/// A panic traps (`panic = "abort"`), and the front end then starts a new
/// instance of the module, see load_parser in main.ts. There should be none:
/// see the test `no_panics`.
#[cfg(target_arch = "wasm32")]
mod wasm {
    use std::sync::Mutex;

    struct Buffers {
        input: Vec<u8>,
        output: Vec<u32>,
    }

    // There are no threads, so the lock is always free.
    static BUFFERS: Mutex<Buffers> = Mutex::new(Buffers { input: vec![], output: vec![] });

    fn buffers() -> std::sync::MutexGuard<'static, Buffers> {
        BUFFERS.lock().unwrap_or_else(|poisoned| poisoned.into_inner())
    }

    #[unsafe(no_mangle)]
    pub extern "C" fn input(len: usize) -> *mut u8 {
        let mut b = buffers();
        b.input.resize(len, 0);
        b.input.as_mut_ptr()
    }

    /// Returns the length of the output.
    #[unsafe(no_mangle)]
    pub extern "C" fn highlight() -> usize {
        let b = &mut *buffers();
        // From TextEncoder, so valid; a lone surrogate becomes U+FFFD, which
        // is also a single UTF-16 code unit, so the offsets are unaffected.
        let h = match std::str::from_utf8(&b.input) {
            Ok(pattern) => super::highlight(pattern),
            Err(_) => super::Highlighting::default(),
        };
        b.output.clear();
        b.output.extend([h.tokens.len() as u32, h.nodes.len() as u32]);
        for t in h.tokens {
            b.output.extend([t.start, t.end, t.kind]);
        }
        for n in h.nodes {
            b.output.extend([n.start, n.end, n.kind, n.unclosed as u32]);
        }
        b.output.len()
    }

    #[unsafe(no_mangle)]
    pub extern "C" fn output() -> *const u32 {
        buffers().output.as_ptr()
    }
}

#[cfg(test)]
mod tests {
    use super::kind::*;
    use super::*;

    // The tokens as (text, kind), to be readable.
    fn tokens(pattern: &str) -> Vec<(String, u32)> {
        let utf16: Vec<u16> = pattern.encode_utf16().collect();
        let tokens = highlight(pattern).tokens;
        for w in tokens.windows(2) {
            assert!(w[0].end <= w[1].start, "{pattern}: overlap {w:?}");
        }
        tokens
            .iter()
            .map(|t| {
                assert!(t.start < t.end && t.end as usize <= utf16.len(), "{pattern}: {t:?}");
                (String::from_utf16(&utf16[t.start as usize..t.end as usize]).unwrap(), t.kind)
            })
            .collect()
    }

    fn t(text: &str, kind: u32) -> (String, u32) {
        (text.to_owned(), kind)
    }

    #[test]
    fn groups_and_repetitions() {
        assert_eq!(
            tokens(r"a(b|c)+\d{2,3}"),
            [
                t("a", LITERAL),
                t("(", GROUP),
                t("b", LITERAL),
                t("|", ALTERNATION),
                t("c", LITERAL),
                t(")", GROUP),
                t("+", REPETITION),
                t(r"\d", CLASS_PERL),
                t("{2,3}", REPETITION),
            ]
        );
        assert_eq!(tokens("a*?"), [t("a", LITERAL), t("*?", REPETITION)]);
        assert_eq!(tokens("()"), [t("(", GROUP), t(")", GROUP)]);
        assert_eq!(
            tokens("(?i-s:a)(?m)"),
            [t("(?i-s:", GROUP), t("a", LITERAL), t(")", GROUP), t("(?m)", FLAGS)]
        );
    }

    // The nodes as (text, kind, unclosed).
    fn nodes(pattern: &str) -> Vec<(String, u32, bool)> {
        let utf16: Vec<u16> = pattern.encode_utf16().collect();
        let h = highlight(pattern);
        for w in h.nodes.windows(2) {
            assert!(w[0].end <= w[1].start || w[1].end <= w[0].end, "{pattern}: not nested {w:?}");
        }
        h.nodes
            .iter()
            .map(|n| (String::from_utf16(&utf16[n.start as usize..n.end as usize]).unwrap(), n.kind, n.unclosed))
            .collect()
    }

    fn n(text: &str, kind: u32) -> (String, u32, bool) {
        (text.to_owned(), kind, false)
    }

    fn unclosed(text: &str, kind: u32) -> (String, u32, bool) {
        (text.to_owned(), kind, true)
    }

    #[test]
    fn tree() {
        assert_eq!(
            nodes(r"ab+((?:c)|[^d])*?\d{2,3}"),
            [
                n("b+", NODE_REPETITION),
                n("((?:c)|[^d])*?", NODE_REPETITION),
                n("((?:c)|[^d])", NODE_GROUP),
                n("(?:c)", NODE_GROUP),
                n("[^d]", NODE_CLASS),
                n(r"\d{2,3}", NODE_REPETITION),
            ]
        );
        assert_eq!(
            nodes("(?P<x>[a[b]])(y)"),
            [n("(?P<x>[a[b]])", NODE_GROUP), n("[a[b]]", NODE_CLASS), n("[b]", NODE_CLASS), n("(y)", NODE_GROUP)]
        );
        assert_eq!(nodes("😀+"), [n("😀+", NODE_REPETITION)]);
    }

    // See Note [Preview]
    #[test]
    fn preview() {
        assert_eq!(nodes("a(b|[c"), [unclosed("(b|[c", NODE_GROUP), unclosed("[c", NODE_CLASS)]);
        assert_eq!(highlight("a(b|[c").tokens.len(), 6); // a ( b | [ c
        assert_eq!(nodes("(a{2"), [unclosed("(a{2", NODE_GROUP)]);
        // Cut short at an error.
        assert_eq!(nodes("(a)+b{2,1}(c)"), [n("(a)+", NODE_REPETITION), n("(a)", NODE_GROUP)]);
        assert_eq!(tokens("(a)+b{2,1}(c)").last(), Some(&t("b", LITERAL)));
        assert_eq!(nodes("((a)|*"), [unclosed("((a)|*", NODE_GROUP), n("(a)", NODE_GROUP)]);
        assert_eq!(nodes("foo(?"), [unclosed("(?", NODE_GROUP)]);
        assert_eq!(tokens("a)(b"), [t("a", LITERAL)]);
        // Or before the end, as what's at the end isn't finished.
        assert_eq!(tokens(r"foo\p{Gr"), [t("f", LITERAL), t("o", LITERAL), t("o", LITERAL)]);
        assert_eq!(tokens(r"a\"), [t("a", LITERAL)]);
        assert_eq!(tokens("a{2,"), [t("a", LITERAL)]);
        assert_eq!(nodes("foo(?P<na"), [unclosed("(?P<na", NODE_GROUP)]);
        // What is added swallowed by a comment, or by itself.
        assert_eq!(tokens("(?x)(a # comment"), [t("(?x)", FLAGS)]);
        assert_eq!(tokens("["), []);
        assert_eq!(highlight(")").tokens, []);
    }

    // A tiny xorshift generator, of patterns made of parts that are tricky
    // to parse.
    fn patterns(count: usize) -> impl Iterator<Item = String> {
        const PARTS: &[&str] = &[
            "(", ")", "[", "]", "{", "}", "\\", "^", "$", "-", "|", "*", "+", "?", ",", ":", "#", "\n", " ", "\t",
            "a", "2", "9", "x", "u", "U", "p", "P", "b", "B", "d", "<", ">", "=", "!", ".", "&&", "--", "~~", "L",
            "é", "😀", "(?x)", "(?-x)", "(?x:", "(?i", "(?s-x:", "(?P<", "(?<", "(?<n>", "[:alpha:]", "[:", "[:^",
            "\\p{", "\\P{", "\\x{", "\\u{", "\\U{", "\\b{", "\\b{start}", "\\x", "\\pL", "\\[", "\\]", "\\{", "\\}",
            "\\d", "\\#", "\\ ", "{2,3}", "{,", "Gre", "alp",
        ];
        let mut state: u64 = 0x2545F4914F6CDD1D;
        let mut next = move || {
            state ^= state << 13;
            state ^= state >> 7;
            state ^= state << 17;
            state
        };
        (0..count).map(move |_| {
            let len = next() % 12;
            (0..len).map(|_| PARTS[(next() % PARTS.len() as u64) as usize]).collect()
        })
    }

    // A panic traps, see load_parser in main.ts, and the preview loops, see
    // Note [Preview].
    #[test]
    fn no_panics() {
        for pattern in patterns(200_000) {
            highlight(&pattern);
        }
    }

    #[test]
    fn named_groups() {
        assert_eq!(
            tokens(r"(?P<year>\d{4})-(?<m>\d\d)"),
            [
                t("(?P<", GROUP),
                t("year", GROUP_NAME),
                t(">", GROUP),
                t(r"\d", CLASS_PERL),
                t("{4}", REPETITION),
                t(")", GROUP),
                t("-", LITERAL),
                t("(?<", GROUP),
                t("m", GROUP_NAME),
                t(">", GROUP),
                t(r"\d", CLASS_PERL),
                t(r"\d", CLASS_PERL),
                t(")", GROUP),
            ]
        );
    }

    #[test]
    fn classes() {
        assert_eq!(
            tokens("[a-z&&[^aeiou]]"),
            [
                t("[", CLASS_BRACKET),
                t("a", LITERAL),
                t("-", CLASS_RANGE),
                t("z", LITERAL),
                t("&&", CLASS_OP),
                t("[", CLASS_BRACKET),
                t("^", CLASS_BRACKET),
                t("a", LITERAL),
                t("e", LITERAL),
                t("i", LITERAL),
                t("o", LITERAL),
                t("u", LITERAL),
                t("]", CLASS_BRACKET),
                t("]", CLASS_BRACKET),
            ]
        );
        assert_eq!(
            tokens(r"[]\-[:alpha:]\pL--~~]"),
            [
                t("[", CLASS_BRACKET),
                t("]", LITERAL),
                t(r"\", ESCAPE_MARK),
                t("-", LITERAL),
                t("[:alpha:]", CLASS_PERL),
                t(r"\pL", CLASS_UNICODE),
                t("--", CLASS_OP),
                t("~~", CLASS_OP),
                t("]", CLASS_BRACKET),
            ]
        );
    }

    #[test]
    fn anchors_and_escapes() {
        assert_eq!(
            tokens(r"^\p{Greek}+$"),
            [t("^", ANCHOR), t(r"\p{Greek}", CLASS_UNICODE), t("+", REPETITION), t("$", ANCHOR)]
        );
        assert_eq!(
            tokens(r"\A\b.\.\n\x41\u{1F600}\z"),
            [
                t(r"\A", ANCHOR),
                t(r"\b", ANCHOR),
                t(".", DOT),
                t(r"\", ESCAPE_MARK),
                t(".", LITERAL),
                t(r"\n", ESCAPE),
                t(r"\x41", ESCAPE),
                t(r"\u{1F600}", ESCAPE),
                t(r"\z", ANCHOR),
            ]
        );
    }

    #[test]
    fn escaped_literals() {
        assert_eq!(
            tokens(r"\[\*\%\t"),
            [
                t(r"\", ESCAPE_MARK),
                t("[", LITERAL),
                t(r"\", ESCAPE_MARK),
                t("*", LITERAL),
                t(r"\", ESCAPE_MARK),
                t("%", LITERAL),
                t(r"\t", ESCAPE),
            ]
        );
        // An escaped space in x mode, where a space is otherwise ignored.
        assert_eq!(tokens(r"(?x)\ "), [t("(?x)", FLAGS), t(r"\", ESCAPE_MARK), t(" ", LITERAL)]);
    }

    #[test]
    fn x_mode() {
        assert_eq!(
            tokens("(?x) a \\s+ # comment\n"),
            [t("(?x)", FLAGS), t("a", LITERAL), t(r"\s", CLASS_PERL), t("+", REPETITION), t("# comment\n", COMMENT)]
        );
        assert_eq!(tokens("(?x) a # comment"), [t("(?x)", FLAGS), t("a", LITERAL), t("# comment", COMMENT)]);
        // The operators are found outside of comments.
        assert_eq!(
            tokens("(?x) a #|\n | [ ^ #^\n b - #-\n c x-z ]"),
            [
                t("(?x)", FLAGS),
                t("a", LITERAL),
                t("#|\n", COMMENT),
                t("|", ALTERNATION),
                t("[", CLASS_BRACKET),
                t("^", CLASS_BRACKET),
                t("#^\n", COMMENT),
                t("b", LITERAL),
                t("-", LITERAL), // not a range with spaces around it
                t("#-\n", COMMENT),
                t("c", LITERAL),
                t("x", LITERAL),
                t("-", CLASS_RANGE),
                t("z", LITERAL),
                t("]", CLASS_BRACKET),
            ]
        );
    }

    // See Note [Parser setup]
    #[test]
    fn nest_limit() {
        let nested = |n| "(".repeat(n) + &")".repeat(n);
        assert!(highlight(&nested(249)).nodes.iter().all(|n| !n.unclosed));
        // Cut short at the group past the limit, see Note [Preview]
        assert_eq!(highlight(&nested(250)).nodes.iter().filter(|n| n.unclosed).count(), 249);
    }

    #[test]
    fn utf16_offsets() {
        assert_eq!(tokens("é(x)"), [t("é", LITERAL), t("(", GROUP), t("x", LITERAL), t(")", GROUP)]);
        assert_eq!(tokens("日本+"), [t("日", LITERAL), t("本", LITERAL), t("+", REPETITION)]);
        assert_eq!(tokens("😀|a"), [t("😀", LITERAL), t("|", ALTERNATION), t("a", LITERAL)]);
        let raw = highlight("😀|a").tokens;
        assert_eq!((raw[1].start, raw[1].end), (2, 3));
        assert_eq!(nodes("é(😀"), [unclosed("(😀", NODE_GROUP)]);
    }
}
