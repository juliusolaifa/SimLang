//! Frozen Unicode 15.1 C01 lexical behavior; no host Unicode tables.
use super::{Diagnostic, MAX_TOKENS, Span, Token};
use std::collections::BTreeMap;
use std::sync::OnceLock;

struct Property {
    lo: u32,
    hi: u32,
    start: bool,
    cont: bool,
    forbidden: bool,
    ccc: u32,
}
struct Profile {
    properties: Vec<Property>,
    nfd: BTreeMap<u32, Vec<u32>>,
    compose: BTreeMap<(u32, u32), u32>,
}

impl Profile {
    fn load() -> Self {
        let properties: Vec<Property> = include_str!("../../../profiles/unicode/properties.tsv")
            .lines()
            .skip(1)
            .filter(|line| !line.is_empty())
            .map(|line| {
                let values: Vec<u32> = line
                    .split('\t')
                    .map(|s| s.parse().expect("pinned Unicode integer"))
                    .collect();
                assert_eq!(values.len(), 7, "pinned Unicode property columns");
                Property {
                    lo: values[0],
                    hi: values[1],
                    start: values[2] == 1,
                    cont: values[3] == 1,
                    forbidden: values[4] == 1,
                    ccc: values[5],
                }
            })
            .collect();
        assert_eq!(properties.first().expect("pinned Unicode properties").lo, 0);
        assert_eq!(
            properties.last().expect("pinned Unicode properties").hi,
            0x10ffff
        );
        assert!(
            properties
                .windows(2)
                .all(|rows| rows[0].hi + 1 == rows[1].lo)
        );
        let mut nfd = BTreeMap::new();
        for line in include_str!("../../../profiles/unicode/nfd.tsv")
            .lines()
            .skip(1)
            .filter(|line| !line.is_empty())
        {
            let (key, values) = line.split_once('\t').expect("pinned decomposition row");
            assert!(
                nfd.insert(
                    key.parse().expect("pinned decomposition key"),
                    values
                        .split(',')
                        .map(|s| s.parse().expect("pinned decomposition integer"))
                        .collect()
                )
                .is_none()
            );
        }
        let mut compose = BTreeMap::new();
        for line in include_str!("../../../profiles/unicode/compose.tsv")
            .lines()
            .skip(1)
            .filter(|line| !line.is_empty())
        {
            let values: Vec<u32> = line
                .split('\t')
                .map(|s| s.parse().expect("pinned composition integer"))
                .collect();
            assert_eq!(values.len(), 3);
            assert!(compose.insert((values[0], values[1]), values[2]).is_none());
        }
        Self {
            properties,
            nfd,
            compose,
        }
    }

    fn property(&self, cp: u32) -> &Property {
        let index = self.properties.partition_point(|row| row.lo <= cp) - 1;
        &self.properties[index]
    }

    fn pair(&self, a: u32, b: u32) -> Option<u32> {
        if (4352..4371).contains(&a) && (4449..4470).contains(&b) {
            Some(44032 + (a - 4352) * 588 + (b - 4449) * 28)
        } else if (44032..=55203).contains(&a) && (a - 44032) % 28 == 0 && (4520..4547).contains(&b)
        {
            Some(a + b - 4519)
        } else {
            self.compose.get(&(a, b)).copied()
        }
    }

    fn normalize(&self, input: &[char]) -> String {
        if input.iter().all(char::is_ascii) {
            return input.iter().collect();
        }
        let mut decomposed = Vec::new();
        for &ch in input {
            if let Some(parts) = self.nfd.get(&(ch as u32)) {
                decomposed.extend(parts.iter().copied());
            } else {
                decomposed.push(ch as u32);
            }
        }
        // Stable ordering inside each nonstarter segment is equivalent to the
        // reference's insertion sort, while bounding hostile combining runs.
        let mut start = 0;
        for index in 0..=decomposed.len() {
            if index == decomposed.len() || self.property(decomposed[index]).ccc == 0 {
                decomposed[start..index].sort_by_key(|cp| self.property(*cp).ccc);
                start = index + 1;
            }
        }
        let mut output = vec![decomposed[0]];
        let mut last = self.property(decomposed[0]).ccc;
        let mut starter = if last == 0 { Some(0) } else { None };
        for &cp in &decomposed[1..] {
            let ccc = self.property(cp).ccc;
            let composed = starter
                .filter(|_| last == 0 || last < ccc)
                .and_then(|index| self.pair(output[index], cp));
            if let Some(value) = composed {
                output[starter.expect("composition starter")] = value;
            } else {
                output.push(cp);
                if ccc == 0 {
                    starter = Some(output.len() - 1);
                }
                last = ccc;
            }
        }
        output
            .into_iter()
            .map(|cp| char::from_u32(cp).expect("pinned normalized scalar"))
            .collect()
    }
}

fn profile() -> &'static Profile {
    static PROFILE: OnceLock<Profile> = OnceLock::new();
    PROFILE.get_or_init(Profile::load)
}

fn position(prefix: &str) -> (usize, usize) {
    let (mut line, mut column, mut previous) = (1, 1, '\0');
    for (i, ch) in prefix.chars().enumerate() {
        if i == 0 && ch == '\u{feff}' {
            previous = ch;
            continue;
        }
        match ch {
            '\r' => {
                line += 1;
                column = 1;
            }
            '\n' => {
                if previous != '\r' {
                    line += 1;
                }
                column = 1;
            }
            _ => column += 1,
        }
        previous = ch;
    }
    (line, column)
}

pub(super) fn lex(bytes: &[u8]) -> Result<(String, Vec<Token>), Diagnostic> {
    let text = std::str::from_utf8(bytes).map_err(|error| {
        let start = error.valid_up_to();
        let prefix = std::str::from_utf8(&bytes[..start]).expect("validated UTF-8 prefix");
        let (line, column) = position(prefix);
        Diagnostic::new(
            "lex",
            "INVALID_UTF8",
            "invalid UTF-8",
            Span {
                byte_start: start,
                byte_end: start + 1,
                line,
                column,
            },
        )
    })?;
    let mut chars = Vec::new();
    let mut offsets = Vec::new();
    for (offset, ch) in text.char_indices() {
        chars.push(ch);
        offsets.push(offset);
    }
    offsets.push(text.len());
    let begin = usize::from(chars.first() == Some(&'\u{feff}'));
    let profile = profile();
    // The frozen source-wide forbidden check precedes tokenization, including
    // characters inside comments and strings.
    for index in begin..chars.len() {
        if profile.property(chars[index] as u32).forbidden {
            let (line, column) = position(&text[..offsets[index]]);
            return Err(Diagnostic::new(
                "lex",
                "FORBIDDEN_CODEPOINT",
                format!("forbidden U+{:04X}", chars[index] as u32),
                Span {
                    byte_start: offsets[index],
                    byte_end: offsets[index + 1],
                    line,
                    column,
                },
            ));
        }
    }
    let mut lexer = Lexer {
        text,
        chars,
        offsets,
        profile,
        index: begin,
        line: 1,
        column: 1,
        tokens: Vec::new(),
    };
    lexer.scan()?;
    Ok((text.to_owned(), lexer.tokens))
}

const KEYWORDS: &[&str] = &[
    "study",
    "aims",
    "design",
    "generate",
    "targets",
    "methods",
    "method",
    "output",
    "evaluate",
    "replication",
    "report",
    "execute",
    "where",
    "and",
    "or",
    "not",
    "in",
    "true",
    "false",
];
const DOMAINS: &[(&str, &str)] = &[
    ("ℝ", "Real"),
    ("ℝ₊", "PositiveReal"),
    ("ℝ₀₊", "NonnegativeReal"),
    ("ℤ", "Integer"),
    ("ℕ", "Natural"),
    ("ℕ₊", "PositiveInteger"),
    ("ℚ", "Rational"),
    ("𝔹", "Boolean"),
];
const COMPOUNDS: &[&str] = &["ℝ₀₊", "ℝ₊", "ℕ₊"];
const ALIASES: &[(char, &str)] = &[
    ('≤', "<="),
    ('≥', ">="),
    ('≠', "!="),
    ('−', "-"),
    ('×', "*"),
    ('÷', "/"),
    ('∧', "and"),
    ('∨', "or"),
    ('¬', "not"),
    ('∈', "in"),
    ('∉', "not in"),
    ('∪', "union_infix"),
    ('∩', "intersect_infix"),
];
const MATH: &[(char, &str)] = &[
    ('∑', "sum"),
    ('∏', "product"),
    ('∫', "integrate"),
    ('∇', "gradient"),
];
const SUPERSCRIPTS: &[char] = &['⁰', '¹', '²', '³', '⁴', '⁵', '⁶', '⁷', '⁸', '⁹'];
const OPERATORS: &[&str] = &[
    "::", "==", "!=", "<=", ">=", "=", "<", ">", "+", "-", "*", "/", "^", "@", "~", "|", ":", ".",
    ",", "(", ")", "[", "]", "{", "}",
];
const BAD_OPERATORS: &[&str] = &["<-", "**", "&&", "||", "%*%"];

struct Lexer<'a> {
    text: &'a str,
    chars: Vec<char>,
    offsets: Vec<usize>,
    profile: &'a Profile,
    index: usize,
    line: usize,
    column: usize,
    tokens: Vec<Token>,
}

impl Lexer<'_> {
    fn ch(&self, index: usize) -> char {
        self.chars.get(index).copied().unwrap_or('\0')
    }
    fn digit(&self, index: usize) -> bool {
        self.ch(index).is_ascii_digit()
    }
    fn cont(&self, index: usize) -> bool {
        self.chars
            .get(index)
            .is_some_and(|ch| self.profile.property(*ch as u32).cont)
    }
    fn piece(&self, first: usize, end: usize) -> &str {
        &self.text[self.offsets[first]..self.offsets[end]]
    }
    fn first_match<'b>(&self, items: &'b [&str]) -> Option<&'b str> {
        items
            .iter()
            .copied()
            .find(|s| self.text[self.offsets[self.index]..].starts_with(s))
    }
    fn error(&self, code: &'static str, message: impl Into<String>) -> Diagnostic {
        Diagnostic::new(
            "lex",
            code,
            message,
            Span {
                byte_start: self.offsets[self.index],
                byte_end: self.offsets[(self.index + 1).min(self.chars.len())],
                line: self.line,
                column: self.column,
            },
        )
    }
    fn emit(&mut self, kind: &'static str, value: String, end: usize) -> Result<(), Diagnostic> {
        if self.tokens.len() >= MAX_TOKENS {
            return Err(self.error("TOKEN_LIMIT", "token count exceeds native syntax profile"));
        }
        self.tokens.push(Token {
            kind,
            value,
            raw: self.piece(self.index, end).to_owned(),
            span: Span {
                byte_start: self.offsets[self.index],
                byte_end: self.offsets[end],
                line: self.line,
                column: self.column,
            },
        });
        self.column += end - self.index;
        self.index = end;
        Ok(())
    }

    fn scan(&mut self) -> Result<(), Diagnostic> {
        while self.index < self.chars.len() {
            let ch = self.ch(self.index);
            if ch == ' ' || ch == '\t' {
                self.index += 1;
                self.column += 1;
                continue;
            }
            if ch == '\r' || ch == '\n' {
                let end = self.index
                    + if ch == '\r' && self.ch(self.index + 1) == '\n' {
                        2
                    } else {
                        1
                    };
                self.emit("NEWLINE", "\n".to_owned(), end)?;
                self.line += 1;
                self.column = 1;
                continue;
            }
            if ch == '#' {
                while self.index < self.chars.len() && !matches!(self.ch(self.index), '\r' | '\n') {
                    self.index += 1;
                    self.column += 1;
                }
                continue;
            }
            if ch == '"' {
                let mut end = self.index + 1;
                let mut value = String::new();
                while end < self.chars.len() && self.ch(end) != '"' {
                    if matches!(self.ch(end), '\r' | '\n' | '\t') {
                        return Err(self.error("RAW_STRING_WHITESPACE", "raw whitespace in string"));
                    }
                    if self.ch(end) == '\\' {
                        end += 1;
                        let decoded = match self.ch(end) {
                            '"' => '"',
                            '\\' => '\\',
                            'n' => '\n',
                            't' => '\t',
                            'r' => '\r',
                            _ => return Err(self.error("INVALID_ESCAPE", "invalid escape")),
                        };
                        value.push(decoded);
                    } else {
                        value.push(self.ch(end));
                    }
                    end += 1;
                }
                if end >= self.chars.len() {
                    return Err(self.error("UNTERMINATED_STRING", "unterminated string"));
                }
                self.emit("STRING", value, end + 1)?;
                continue;
            }
            if SUPERSCRIPTS.contains(&ch) || matches!(ch, '⁺' | '⁻') {
                let start = self.index + usize::from(matches!(ch, '⁺' | '⁻'));
                let mut end = start;
                while end < self.chars.len() && SUPERSCRIPTS.contains(&self.ch(end)) {
                    end += 1;
                }
                if end == start {
                    return Err(self.error("SUPERSCRIPT_SIGN", "superscript sign requires digits"));
                }
                if end < self.chars.len() && (matches!(self.ch(end), '⁺' | '⁻') || self.cont(end))
                {
                    return Err(self.error("SUPERSCRIPT_BOUNDARY", "invalid superscript boundary"));
                }
                let digits: String = self.chars[start..end]
                    .iter()
                    .map(|c| {
                        char::from(
                            b'0' + SUPERSCRIPTS
                                .iter()
                                .position(|d| c == d)
                                .expect("superscript digit")
                                as u8,
                        )
                    })
                    .collect();
                let trimmed = digits.trim_start_matches('0');
                let mut value = if trimmed.is_empty() {
                    "0".to_owned()
                } else {
                    trimmed.to_owned()
                };
                if ch == '⁻' && value != "0" {
                    value.insert(0, '-');
                }
                self.emit("SUP_POWER", value, end)?;
                continue;
            }
            if self.digit(self.index) {
                let mut end = self.index + 1;
                while self.digit(end) {
                    end += 1;
                }
                if self.ch(end) == '.' && self.digit(end + 1) {
                    end += 2;
                    while self.digit(end) {
                        end += 1;
                    }
                }
                if matches!(self.ch(end), 'e' | 'E') {
                    let mut exp = end + 1;
                    if matches!(self.ch(exp), '+' | '-' | '−') {
                        exp += 1;
                    }
                    if self.digit(exp) {
                        end = exp + 1;
                        while self.digit(end) {
                            end += 1;
                        }
                    }
                }
                if end < self.chars.len() && (self.cont(end) || self.ch(end) == '.') {
                    return Err(self.error("NUMERIC_BOUNDARY", "invalid numeric boundary"));
                }
                self.emit("NUMBER", self.piece(self.index, end).replace('−', "-"), end)?;
                continue;
            }
            if matches!(ch, 'ℝ' | 'ℕ')
                && let Some(compound) = self.first_match(COMPOUNDS)
            {
                let end = self.index + compound.chars().count();
                if end < self.chars.len() && (self.cont(end) || self.ch(end) == '₊') {
                    return Err(self.error("DOMAIN_BOUNDARY", "invalid domain boundary"));
                }
                let value = DOMAINS
                    .iter()
                    .find(|(source, _)| *source == compound)
                    .expect("compound domain")
                    .1;
                self.emit("DOMAIN", value.to_owned(), end)?;
                continue;
            }
            if self.profile.property(ch as u32).start {
                let mut end = self.index + 1;
                while self.cont(end) {
                    end += 1;
                }
                let mut value = self.profile.normalize(&self.chars[self.index..end]);
                let normalized: Vec<char> = value.chars().collect();
                if !self.profile.property(normalized[0] as u32).start
                    || normalized[1..]
                        .iter()
                        .any(|c| !self.profile.property(*c as u32).cont)
                {
                    return Err(
                        self.error("NORMALIZED_IDENTIFIER", "invalid normalized identifier")
                    );
                }
                let kind;
                if let Some((_, name)) = DOMAINS.iter().find(|(source, _)| *source == value) {
                    kind = "DOMAIN";
                    value = (*name).to_owned();
                } else if DOMAINS.iter().any(|(_, name)| *name == value) {
                    kind = "DOMAIN";
                } else if value == "Inf" {
                    kind = "INFINITY";
                } else if KEYWORDS.contains(&value.as_str()) {
                    kind = "KEYWORD";
                } else {
                    kind = "NAME";
                }
                self.emit(kind, value, end)?;
                continue;
            }
            if let Some((_, name)) = MATH.iter().find(|(source, _)| *source == ch) {
                self.emit("MATH_CALL", (*name).to_owned(), self.index + 1)?;
                continue;
            }
            if ch == '∞' {
                self.emit("INFINITY", "Inf".to_owned(), self.index + 1)?;
                continue;
            }
            if let Some((_, value)) = ALIASES.iter().find(|(source, _)| *source == ch) {
                self.emit(
                    if KEYWORDS.contains(value) {
                        "KEYWORD"
                    } else {
                        "OP"
                    },
                    (*value).to_owned(),
                    self.index + 1,
                )?;
                continue;
            }
            if self.first_match(BAD_OPERATORS).is_some() {
                return Err(self.error("UNSUPPORTED_OPERATOR", "unsupported operator"));
            }
            if ch == '.' && self.digit(self.index + 1) {
                return Err(self.error("LEADING_DECIMAL_POINT", "leading decimal point"));
            }
            if let Some(op) = self.first_match(OPERATORS) {
                self.emit("OP", op.to_owned(), self.index + op.chars().count())?;
                continue;
            }
            return Err(self.error(
                "UNSUPPORTED_CODEPOINT",
                format!("unsupported U+{:04X}", ch as u32),
            ));
        }
        self.emit("EOF", String::new(), self.chars.len())
    }
}
