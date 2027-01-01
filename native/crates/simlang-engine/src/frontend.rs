//! Native C01 syntax inspection. This module does not type-check or execute source.

#[path = "lexer.rs"]
mod lexer;
#[path = "parser.rs"]
mod parser;

pub const MAX_SOURCE_BYTES: usize = 1_048_576;
pub const MAX_TOKENS: usize = 131_072;
pub const MAX_PARSE_DEPTH: usize = 100;
pub const MAX_AST_DEPTH: usize = 100;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Span {
    pub byte_start: usize,
    pub byte_end: usize,
    pub line: usize,
    pub column: usize,
}

impl Span {
    pub(crate) fn json(self) -> Json {
        Json::object(vec![
            ("byte_start", Json::number(self.byte_start)),
            ("byte_end", Json::number(self.byte_end)),
            ("line", Json::number(self.line)),
            ("column", Json::number(self.column)),
        ])
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Token {
    pub kind: &'static str,
    pub value: String,
    pub raw: String,
    pub span: Span,
}

impl Token {
    fn json(&self) -> Json {
        Json::object(vec![
            ("kind", Json::string(self.kind)),
            ("value", Json::string(&self.value)),
            ("raw", Json::string(&self.raw)),
            ("byte_start", Json::number(self.span.byte_start)),
            ("byte_end", Json::number(self.span.byte_end)),
            ("line", Json::number(self.span.line)),
            ("column", Json::number(self.span.column)),
        ])
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Diagnostic {
    pub stage: &'static str,
    pub code: &'static str,
    pub message: Box<str>,
    pub span: Span,
    pub actual_kind: Option<&'static str>,
    pub actual_value: Option<Box<str>>,
}

impl Diagnostic {
    pub(crate) fn new(
        stage: &'static str,
        code: &'static str,
        message: impl Into<String>,
        span: Span,
    ) -> Self {
        Self {
            stage,
            code,
            message: message.into().into_boxed_str(),
            span,
            actual_kind: None,
            actual_value: None,
        }
    }

    pub fn to_json(&self) -> String {
        let mut fields = vec![
            ("status", Json::string("Refused")),
            ("stage", Json::string(self.stage)),
            ("code", Json::string(self.code)),
            ("message", Json::string(&self.message)),
            ("byte_start", Json::number(self.span.byte_start)),
            ("byte_end", Json::number(self.span.byte_end)),
            ("line", Json::number(self.span.line)),
            ("column", Json::number(self.span.column)),
            ("scientific_typing", Json::Bool(false)),
            ("plan_ready", Json::Bool(false)),
            ("dispatch_authorized", Json::Bool(false)),
        ];
        if let Some(kind) = self.actual_kind {
            fields.push(("actual_kind", Json::string(kind)));
        }
        if let Some(value) = &self.actual_value {
            fields.push(("actual_value", Json::string(value)));
        }
        Json::object(fields).render()
    }
}

impl std::fmt::Display for Diagnostic {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(
            f,
            "{}: {} at {}:{} (byte {})",
            self.code, self.message, self.span.line, self.span.column, self.span.byte_start
        )
    }
}

impl std::error::Error for Diagnostic {}

#[derive(Clone, Debug)]
pub struct Inspection {
    source: String,
    pub tokens: Vec<Token>,
    ast: Json,
}

impl Inspection {
    /// Located syntax for the in-process C02 checker. It carries no authority.
    pub(crate) fn ast(&self) -> &Json {
        &self.ast
    }

    /// Exact decoded UTF-8 text, including any original BOM or newline spelling.
    pub(crate) fn raw_source(&self) -> &str {
        &self.source
    }

    pub fn to_json(&self) -> String {
        Json::object(vec![
            (
                "schema",
                Json::string("SimLang-Native-SyntaxInspection-v0.1"),
            ),
            ("status", Json::string("Parsed")),
            ("unicode_profile", Json::string("15.1.0")),
            ("scientific_typing", Json::Bool(false)),
            ("plan_ready", Json::Bool(false)),
            ("dispatch_authorized", Json::Bool(false)),
            (
                "source",
                Json::object(vec![
                    ("byte_length", Json::number(self.source.len())),
                    ("text", Json::string(&self.source)),
                ]),
            ),
            (
                "tokens",
                Json::Array(self.tokens.iter().map(Token::json).collect()),
            ),
            ("ast", self.ast.clone()),
        ])
        .render()
    }
}

/// Parse the frozen module grammar within explicit native resource bounds.
/// Success is syntax inspection only, never mathematical/scientific validation.
pub fn inspect(source: &[u8]) -> Result<Inspection, Diagnostic> {
    if source.len() > MAX_SOURCE_BYTES {
        return Err(Diagnostic::new(
            "source",
            "SOURCE_LIMIT",
            "source exceeds 1048576 bytes",
            Span {
                byte_start: 0,
                byte_end: 0,
                line: 1,
                column: 1,
            },
        ));
    }
    let (text, tokens) = lexer::lex(source)?;
    let ast = parser::parse(&tokens)?;
    Ok(Inspection {
        source: text,
        tokens,
        ast,
    })
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) enum Json {
    Null,
    Bool(bool),
    Number(usize),
    String(String),
    Array(Vec<Json>),
    Object(Vec<(String, Json)>),
    Node {
        fields: Vec<(String, Json)>,
        depth: usize,
    },
}

impl Json {
    pub(crate) fn string(value: impl AsRef<str>) -> Self {
        Self::String(value.as_ref().to_owned())
    }
    pub(crate) fn number(value: usize) -> Self {
        Self::Number(value)
    }
    pub(crate) fn object(fields: Vec<(&str, Json)>) -> Self {
        Self::Object(
            fields
                .into_iter()
                .map(|(key, value)| (key.to_owned(), value))
                .collect(),
        )
    }
    pub(crate) fn node(fields: Vec<(&str, Json)>, depth: usize) -> Self {
        Self::Node {
            fields: fields
                .into_iter()
                .map(|(key, value)| (key.to_owned(), value))
                .collect(),
            depth,
        }
    }
    pub(crate) fn ast_depth(&self) -> usize {
        match self {
            Self::Node { depth, .. } => *depth,
            Self::Array(values) => values.iter().map(Self::ast_depth).max().unwrap_or(0),
            Self::Object(fields) => fields
                .iter()
                .map(|(_, value)| value.ast_depth())
                .max()
                .unwrap_or(0),
            _ => 0,
        }
    }
    pub(crate) fn get(&self, key: &str) -> Option<&Json> {
        match self {
            Self::Object(fields) | Self::Node { fields, .. } => fields
                .iter()
                .find(|(name, _)| name == key)
                .map(|(_, value)| value),
            _ => None,
        }
    }
    pub(crate) fn as_str(&self) -> Option<&str> {
        if let Self::String(value) = self {
            Some(value)
        } else {
            None
        }
    }
    pub(crate) fn as_array(&self) -> Option<&[Json]> {
        if let Self::Array(value) = self {
            Some(value)
        } else {
            None
        }
    }
    pub(crate) fn as_number(&self) -> Option<usize> {
        if let Self::Number(value) = self {
            Some(*value)
        } else {
            None
        }
    }
    pub(crate) fn render(&self) -> String {
        let mut output = String::new();
        self.write(&mut output);
        output
    }
    fn write(&self, output: &mut String) {
        match self {
            Self::Null => output.push_str("null"),
            Self::Bool(value) => output.push_str(if *value { "true" } else { "false" }),
            Self::Number(value) => output.push_str(&value.to_string()),
            Self::String(value) => write_string(value, output),
            Self::Array(values) => {
                output.push('[');
                for (i, value) in values.iter().enumerate() {
                    if i != 0 {
                        output.push(',');
                    }
                    value.write(output);
                }
                output.push(']');
            }
            Self::Object(fields) | Self::Node { fields, .. } => {
                output.push('{');
                for (i, (key, value)) in fields.iter().enumerate() {
                    if i != 0 {
                        output.push(',');
                    }
                    write_string(key, output);
                    output.push(':');
                    value.write(output);
                }
                output.push('}');
            }
        }
    }
}

fn write_string(value: &str, output: &mut String) {
    use std::fmt::Write;
    output.push('"');
    for ch in value.chars() {
        match ch {
            '"' => output.push_str("\\\""),
            '\\' => output.push_str("\\\\"),
            '\n' => output.push_str("\\n"),
            '\r' => output.push_str("\\r"),
            '\t' => output.push_str("\\t"),
            '\u{08}' => output.push_str("\\b"),
            '\u{0c}' => output.push_str("\\f"),
            ch if ch < '\u{20}' => {
                write!(output, "\\u{:04x}", ch as u32).expect("write to String");
            }
            ch => output.push(ch),
        }
    }
    output.push('"');
}
