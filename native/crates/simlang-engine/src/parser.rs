//! Structural module parser corresponding to the frozen reference grammar.
use super::{Diagnostic, Json, MAX_AST_DEPTH, MAX_PARSE_DEPTH, Span, Token};
use std::collections::BTreeSet;

type Result<T> = std::result::Result<T, Diagnostic>;

pub(super) fn parse(tokens: &[Token]) -> Result<Json> {
    // Newlines inside parentheses and brackets are logical continuations. The
    // original token stream remains in Inspection with its original spans.
    let mut stack = Vec::new();
    let mut logical = Vec::new();
    for token in tokens {
        if token.kind != "NEWLINE" || stack.is_empty() {
            logical.push(token.clone());
        }
        if token.kind == "OP" {
            if token.value == "(" {
                stack.push(")");
            }
            if token.value == "[" {
                stack.push("]");
            }
            if stack.last().is_some_and(|closer| *closer == token.value) {
                stack.pop();
            }
        }
    }
    let mut parser = Parser {
        tokens: logical,
        index: 0,
        depth: 0,
        report_mode: false,
    };
    parser.module()
}

#[derive(Clone, Copy)]
enum Statement {
    Binding,
    Design,
    Generator(bool),
    Local(bool),
    Metric,
    Evaluation,
    Replication,
    Aim,
    Report,
    InlineMethod,
    Component,
}

struct Parser {
    tokens: Vec<Token>,
    index: usize,
    depth: usize,
    report_mode: bool,
}

impl Parser {
    fn token(&self, offset: usize) -> &Token {
        &self.tokens[(self.index + offset).min(self.tokens.len() - 1)]
    }
    fn at(&self, kind: &str, value: Option<&str>, offset: usize) -> bool {
        self.token(offset).kind == kind
            && value.is_none_or(|value| self.token(offset).value == value)
    }
    fn op(&self, value: &str) -> bool {
        self.at("OP", Some(value), 0)
    }
    fn kw(&self, value: &str) -> bool {
        self.at("KEYWORD", Some(value), 0)
    }
    fn context(&self, value: &str) -> bool {
        self.at("NAME", Some(value), 0)
    }
    fn error_at(&self, code: &'static str, message: impl Into<String>, index: usize) -> Diagnostic {
        let token = &self.tokens[index.min(self.tokens.len() - 1)];
        let mut error = Diagnostic::new("parse", code, message, token.span);
        error.actual_kind = Some(token.kind);
        error.actual_value = Some(token.value.clone().into_boxed_str());
        error
    }
    fn error(&self, code: &'static str, message: impl Into<String>) -> Diagnostic {
        self.error_at(code, message, self.index)
    }
    fn pop(&mut self) -> Result<usize> {
        if self.at("EOF", None, 0) {
            return Err(self.error("UNEXPECTED_EOF", "unexpected end of source"));
        }
        let current = self.index;
        self.index += 1;
        Ok(current)
    }
    fn expect(&mut self, kind: &str, value: Option<&str>) -> Result<usize> {
        if !self.at(kind, value, 0) {
            return Err(self.error(
                "EXPECTED_TOKEN",
                format!("expected {kind} {}", value.unwrap_or("")),
            ));
        }
        self.pop()
    }
    fn take(&mut self, kind: &str, value: Option<&str>) -> Result<bool> {
        if self.at(kind, value, 0) {
            self.pop()?;
            Ok(true)
        } else {
            Ok(false)
        }
    }
    fn take_op(&mut self, value: &str) -> Result<bool> {
        self.take("OP", Some(value))
    }
    fn skip_newlines(&mut self) -> Result<()> {
        while self.at("NEWLINE", None, 0) {
            self.pop()?;
        }
        Ok(())
    }
    fn span(&self, start: usize) -> Span {
        let first = self.tokens[start].span;
        Span {
            byte_end: self.tokens[self.index.saturating_sub(1).max(start)]
                .span
                .byte_end,
            ..first
        }
    }
    fn node(&self, tag: &str, start: usize, fields: Vec<(&str, Json)>) -> Result<Json> {
        let depth = 1 + fields
            .iter()
            .map(|(_, value)| value.ast_depth())
            .max()
            .unwrap_or(0);
        if depth > MAX_AST_DEPTH {
            return Err(self.error_at(
                "AST_DEPTH_LIMIT",
                "AST nesting exceeds native syntax profile",
                start,
            ));
        }
        let mut result = vec![
            ("tag", Json::string(tag)),
            ("span", self.span(start).json()),
        ];
        result.extend(fields);
        Ok(Json::node(result, depth))
    }
    fn name(&mut self) -> Result<String> {
        let index = self.expect("NAME", None)?;
        Ok(self.tokens[index].value.clone())
    }
    fn terminal(&self) -> &str {
        if matches!(self.token(0).kind, "OP" | "KEYWORD") {
            &self.token(0).value
        } else {
            ""
        }
    }
    fn enter(&mut self) -> Result<()> {
        self.depth += 1;
        if self.depth > MAX_PARSE_DEPTH {
            Err(self.error("DEPTH_LIMIT", "parser nesting budget exceeded"))
        } else {
            Ok(())
        }
    }

    fn expression(&mut self) -> Result<Json> {
        self.enter()?;
        let result = self.disjunction();
        self.depth -= 1;
        result
    }
    fn tier(&mut self, next: fn(&mut Self) -> Result<Json>, operators: &[&str]) -> Result<Json> {
        let start = self.index;
        let mut value = next(self)?;
        while operators.contains(&self.terminal()) {
            let operator = self.token(0).value.clone();
            self.pop()?;
            let right = next(self)?;
            value = self.node(
                "binary",
                start,
                vec![
                    ("operator", Json::string(operator)),
                    ("left", value),
                    ("right", right),
                ],
            )?;
        }
        Ok(value)
    }
    fn disjunction(&mut self) -> Result<Json> {
        self.tier(Self::conjunction, &["or"])
    }
    fn conjunction(&mut self) -> Result<Json> {
        self.tier(Self::negation, &["and"])
    }
    fn negation(&mut self) -> Result<Json> {
        self.enter()?;
        let start = self.index;
        let result = if self.take("KEYWORD", Some("not"))? {
            let operand = self.negation()?;
            self.node(
                "unary",
                start,
                vec![("operator", Json::string("not")), ("operand", operand)],
            )
        } else {
            self.comparison()
        };
        self.depth -= 1;
        result
    }
    fn comparison(&mut self) -> Result<Json> {
        let start = self.index;
        let left = self.union()?;
        let mut operator = self.terminal().to_owned();
        if self.kw("not") && self.at("KEYWORD", Some("in"), 1) {
            self.pop()?;
            self.pop()?;
            operator = "not in".to_owned();
        } else if ["==", "!=", "<", "<=", ">", ">=", "in", "not in"].contains(&operator.as_str()) {
            self.pop()?;
        } else {
            return Ok(left);
        }
        let right = self.union()?;
        self.node(
            "binary",
            start,
            vec![
                ("operator", Json::string(operator)),
                ("left", left),
                ("right", right),
            ],
        )
    }
    fn union(&mut self) -> Result<Json> {
        self.tier(Self::intersection, &["union_infix"])
    }
    fn intersection(&mut self) -> Result<Json> {
        self.tier(Self::addition, &["intersect_infix"])
    }
    fn addition(&mut self) -> Result<Json> {
        self.tier(Self::multiplication, &["+", "-"])
    }
    fn multiplication(&mut self) -> Result<Json> {
        self.tier(Self::plain_unary, &["*", "/", "@"])
    }
    fn plain_unary(&mut self) -> Result<Json> {
        self.unary(false)
    }
    fn unary(&mut self, caret: bool) -> Result<Json> {
        self.enter()?;
        let start = self.index;
        let result = if self.op("+") || self.op("-") {
            let operator = self.token(0).value.clone();
            self.pop()?;
            let operand = self.unary(caret)?;
            self.node(
                "unary",
                start,
                vec![("operator", Json::string(operator)), ("operand", operand)],
            )
        } else {
            self.power(caret)
        };
        self.depth -= 1;
        result
    }
    fn power(&mut self, caret: bool) -> Result<Json> {
        let start = self.index;
        let base = self.postfix()?;
        if self.at("SUP_POWER", None, 0) {
            if caret {
                return Err(self.error("MIXED_POWER", "group mixed exponent notation"));
            }
            if self.tokens[self.index - 1].span.byte_end != self.token(0).span.byte_start {
                return Err(self.error("DETACHED_SUPERSCRIPT", "superscript must attach"));
            }
            let exponent = self.token(0).value.clone();
            self.pop()?;
            if self.op("^") || self.at("SUP_POWER", None, 0) {
                return Err(self.error("MIXED_POWER", "group mixed exponent notation"));
            }
            return self.node(
                "superscript_power",
                start,
                vec![("base", base), ("exponent", Json::string(exponent))],
            );
        }
        if self.take_op("^")? {
            let right = self.unary(true)?;
            return self.node(
                "binary",
                start,
                vec![
                    ("operator", Json::string("^")),
                    ("left", base),
                    ("right", right),
                ],
            );
        }
        Ok(base)
    }
    fn postfix(&mut self) -> Result<Json> {
        let start = self.index;
        let mut value = self.primary()?;
        loop {
            if self.take_op("(")? {
                if !direct(&value) {
                    return Err(self.error_at(
                        "INDIRECT_CALL",
                        "only direct calls are admitted",
                        start,
                    ));
                }
                let mut arguments = Vec::new();
                let mut named = BTreeSet::new();
                if !self.op(")") {
                    loop {
                        let argument_start = self.index;
                        let name = if self.at("NAME", None, 0) && self.at("OP", Some("="), 1) {
                            let name_value = self.name()?;
                            self.pop()?;
                            if !named.insert(name_value.clone()) {
                                return Err(self.error_at(
                                    "DUPLICATE_ARGUMENT",
                                    "duplicate named argument",
                                    argument_start,
                                ));
                            }
                            Json::string(name_value)
                        } else {
                            if !named.is_empty() {
                                return Err(self.error(
                                    "ARGUMENT_ORDER",
                                    "positional argument follows named argument",
                                ));
                            }
                            Json::Null
                        };
                        let expression = self.expression()?;
                        arguments.push(self.node(
                            "argument",
                            argument_start,
                            vec![("name", name), ("expression", expression)],
                        )?);
                        if !self.take_op(",")? {
                            break;
                        }
                    }
                }
                self.expect("OP", Some(")"))?;
                value = self.node(
                    "call",
                    start,
                    vec![("callee", value), ("arguments", Json::Array(arguments))],
                )?;
            } else if self.take_op("[")? {
                let mut selectors = Vec::new();
                loop {
                    let selector_start = self.index;
                    let selector = if self.take_op(":")? {
                        self.node("all", selector_start, vec![])?
                    } else {
                        self.expression()?
                    };
                    selectors.push(selector);
                    if !self.take_op(",")? {
                        break;
                    }
                }
                self.expect("OP", Some("]"))?;
                value = self.node(
                    "index",
                    start,
                    vec![("object", value), ("selectors", Json::Array(selectors))],
                )?;
            } else if self.take_op(".")? {
                let name = self.name()?;
                value = self.node(
                    "field",
                    start,
                    vec![("object", value), ("name", Json::string(name))],
                )?;
            } else {
                break;
            }
        }
        Ok(value)
    }
    fn primary(&mut self) -> Result<Json> {
        let start = self.index;
        let kind = self.token(0).kind;
        let value = self.token(0).value.clone();
        if ["NUMBER", "STRING", "DOMAIN", "INFINITY"].contains(&kind) {
            self.pop()?;
            return self.node(
                &kind.to_ascii_lowercase(),
                start,
                vec![("value", Json::string(value))],
            );
        }
        if kind == "KEYWORD" && (value == "true" || value == "false") {
            self.pop()?;
            return self.node(
                "boolean",
                start,
                vec![("value", Json::Bool(value == "true"))],
            );
        }
        if self.kw("targets") && self.at("OP", Some("."), 1) {
            self.pop()?;
            self.pop()?;
            let name = self.name()?;
            return self.node("target_identity", start, vec![("name", Json::string(name))]);
        }
        if self.report_mode && self.kw("method") {
            self.pop()?;
            return self.node("report_axis", start, vec![("name", Json::string(value))]);
        }
        if kind == "NAME" || kind == "MATH_CALL" {
            self.pop()?;
            if kind == "NAME" && self.take_op("::")? {
                let name = self.name()?;
                return self.node(
                    "qualified",
                    start,
                    vec![
                        ("namespace", Json::string(value)),
                        ("name", Json::string(name)),
                    ],
                );
            }
            if kind == "MATH_CALL" || value == "𝔼" || value == "ℙ" {
                if !self.op("(") {
                    return Err(self.error_at(
                        "MATH_CALL_REQUIRED",
                        "mathematical callable requires arguments",
                        start,
                    ));
                }
                let name = if value == "𝔼" {
                    "expectation"
                } else if value == "ℙ" {
                    "probability"
                } else {
                    &value
                };
                return self.node("math_callable", start, vec![("name", Json::string(name))]);
            }
            return self.node("name", start, vec![("name", Json::string(value))]);
        }
        if self.take_op("(")? {
            let expression = self.expression()?;
            self.expect("OP", Some(")"))?;
            return self.node("group", start, vec![("expression", expression)]);
        }
        if self.take_op("[")? {
            let mut items = Vec::new();
            if !self.op("]") {
                loop {
                    items.push(self.expression()?);
                    if !self.take_op(",")? {
                        break;
                    }
                }
            }
            self.expect("OP", Some("]"))?;
            return self.node("sequence", start, vec![("items", Json::Array(items))]);
        }
        Err(self.error("EXPECTED_EXPRESSION", "expected expression"))
    }

    fn block(&mut self, statement: Statement) -> Result<Json> {
        self.expect("OP", Some("{"))?;
        self.skip_newlines()?;
        let mut statements = Vec::new();
        while !self.op("}") {
            statements.push(self.statement(statement)?);
            if !self.op("}") {
                self.expect("NEWLINE", None)?;
                self.skip_newlines()?;
            }
        }
        self.expect("OP", Some("}"))?;
        Ok(Json::Array(statements))
    }
    fn statement(&mut self, statement: Statement) -> Result<Json> {
        match statement {
            Statement::Binding => self.binding("binding", false, self.index),
            Statement::Design => self.design_statement(),
            Statement::Generator(template) => self.generator_statement(template),
            Statement::Local(template) => self.local_statement(template),
            Statement::Metric => self.metric_statement(),
            Statement::Evaluation => self.evaluation_statement(),
            Statement::Replication => self.replication_statement(),
            Statement::Aim => self.aim(),
            Statement::Report => self.report_statement(),
            Statement::InlineMethod => self.inline_method(),
            Statement::Component => self.component(),
        }
    }
    fn rhs(&mut self) -> Result<Json> {
        self.expect("OP", Some("="))?;
        self.skip_newlines()?;
        self.expression()
    }
    fn binding(&mut self, tag: &str, required_type: bool, start: usize) -> Result<Json> {
        let name = self.name()?;
        let kind = if self.take_op(":")? {
            self.expression()?
        } else if required_type {
            return Err(self.error("TYPE_REQUIRED", "type annotation required"));
        } else {
            Json::Null
        };
        let expression = self.rhs()?;
        self.node(
            tag,
            start,
            vec![
                ("name", Json::string(name)),
                ("type", kind),
                ("expression", expression),
            ],
        )
    }
    fn slot(&mut self, tag: &str) -> Result<Json> {
        let start = self.index;
        self.expect("NAME", Some(tag))?;
        let name = self.name()?;
        self.expect("OP", Some(":"))?;
        let kind = self.expression()?;
        self.node(
            &format!("{tag}_slot"),
            start,
            vec![("name", Json::string(name)), ("type", kind)],
        )
    }
    fn names_list(&mut self) -> Result<Json> {
        let mut names = vec![Json::string(self.name()?)];
        while self.take_op(",")? {
            names.push(Json::string(self.name()?));
        }
        Ok(Json::Array(names))
    }
    fn directive(&mut self, name: &str) -> Result<Json> {
        let start = self.index;
        self.expect("NAME", Some(name))?;
        self.expect("OP", Some("("))?;
        let names = self.names_list()?;
        self.expect("OP", Some(")"))?;
        self.node(name, start, vec![("names", names)])
    }
    fn design_statement(&mut self) -> Result<Json> {
        let start = self.index;
        if self.take("KEYWORD", Some("where"))? {
            let expression = self.expression()?;
            return self.node("where", start, vec![("expression", expression)]);
        }
        if self.context("public") && self.at("OP", Some("("), 1) {
            return self.directive("public");
        }
        self.binding("binding", false, start)
    }
    fn generator_statement(&mut self, template: bool) -> Result<Json> {
        let start = self.index;
        if template && self.context("input") && self.at("NAME", None, 1) {
            return self.slot("input");
        }
        if self.context("observe") && self.at("OP", Some("("), 1) {
            return self.directive("observe");
        }
        if self.at("NAME", None, 0) && (self.at("OP", Some("~"), 1) || self.at("OP", Some("|"), 1))
        {
            let name = self.name()?;
            let parents = if self.take_op("|")? {
                self.names_list()?
            } else {
                Json::Null
            };
            self.expect("OP", Some("~"))?;
            let law = self.expression()?;
            let count = if self.take_op(":")? {
                self.expression()?
            } else {
                Json::Null
            };
            return self.node(
                "draw",
                start,
                vec![
                    ("name", Json::string(name)),
                    ("parents", parents),
                    ("law", law),
                    ("count", count),
                ],
            );
        }
        self.binding("binding", false, start)
    }
    fn local_statement(&mut self, template: bool) -> Result<Json> {
        let start = self.index;
        if self.take("KEYWORD", Some("output"))? {
            return self.binding("output", true, start);
        }
        if template && self.context("input") && self.at("NAME", None, 1) {
            return self.slot("input");
        }
        if template && self.context("target") && self.at("NAME", None, 1) {
            return self.slot("target");
        }
        self.binding("binding", false, start)
    }
    fn metric_statement(&mut self) -> Result<Json> {
        if self.context("input") && self.at("NAME", None, 1) {
            return self.slot("input");
        }
        if self.context("target") && self.at("NAME", None, 1) {
            return self.slot("target");
        }
        self.binding("binding", false, self.index)
    }
    fn evaluation_statement(&mut self) -> Result<Json> {
        let start = self.index;
        let (name, expression) = if self.at("NAME", None, 0) && self.at("OP", Some("="), 1) {
            (Json::string(self.name()?), self.rhs()?)
        } else {
            (Json::Null, self.expression()?)
        };
        self.node(
            "evaluation",
            start,
            vec![("name", name), ("expression", expression)],
        )
    }
    fn replication_statement(&mut self) -> Result<Json> {
        let start = self.index;
        if self.context("until") && !self.at("OP", Some("="), 1) && !self.at("OP", Some(":"), 1) {
            self.pop()?;
            let expression = self.expression()?;
            return self.node("until", start, vec![("expression", expression)]);
        }
        self.binding("binding", false, start)
    }
    fn aim(&mut self) -> Result<Json> {
        let start = self.index;
        let index = self.expect("STRING", None)?;
        self.node(
            "aim",
            start,
            vec![("value", Json::string(&self.tokens[index].value))],
        )
    }
    fn report_statement(&mut self) -> Result<Json> {
        let start = self.index;
        if self.at("NAME", None, 0) && (self.at("OP", Some("="), 1) || self.at("OP", Some(":"), 1))
        {
            return self.binding("binding", false, start);
        }
        let expression = self.expression()?;
        self.node("report_expression", start, vec![("expression", expression)])
    }
    fn inline_method(&mut self) -> Result<Json> {
        let start = self.index;
        self.expect("KEYWORD", Some("method"))?;
        let name = self.name()?;
        if self.op("=") {
            let expression = self.rhs()?;
            return self.node(
                "method_reference",
                start,
                vec![("name", Json::string(name)), ("expression", expression)],
            );
        }
        let body = self.block(Statement::Local(false))?;
        self.node(
            "inline_method",
            start,
            vec![("name", Json::string(name)), ("body", body)],
        )
    }
    fn component(&mut self) -> Result<Json> {
        let start = self.index;
        let value = self.token(0).value.clone();
        if self.kw("method") {
            return self.inline_method();
        }
        if self.context("operation") {
            self.pop()?;
            let name = self.name()?;
            let body = self.block(Statement::Local(false))?;
            return self.node(
                "operation",
                start,
                vec![("name", Json::string(name)), ("body", body)],
            );
        }
        if self.kw("methods") {
            self.pop()?;
            let body = self.block(Statement::InlineMethod)?;
            return self.node("methods", start, vec![("body", body)]);
        }
        if self.token(0).kind != "KEYWORD"
            || ![
                "aims",
                "design",
                "generate",
                "targets",
                "evaluate",
                "replication",
            ]
            .contains(&value.as_str())
        {
            return Err(self.error("EXPECTED_COMPONENT", "expected study component"));
        }
        self.pop()?;
        if matches!(value.as_str(), "design" | "generate") && self.op("=") {
            let expression = self.rhs()?;
            return self.node(
                &format!("{value}_reference"),
                start,
                vec![("expression", expression)],
            );
        }
        let body = if value == "targets" {
            self.target_block()?
        } else {
            let statement = match value.as_str() {
                "aims" => Statement::Aim,
                "design" => Statement::Design,
                "generate" => Statement::Generator(false),
                "evaluate" => Statement::Evaluation,
                "replication" => Statement::Replication,
                _ => unreachable!(),
            };
            self.block(statement)?
        };
        self.node(&value, start, vec![("body", body)])
    }
    fn target_block(&mut self) -> Result<Json> {
        self.expect("OP", Some("{"))?;
        self.skip_newlines()?;
        let mut targets = Vec::new();
        while !self.op("}") {
            targets.push(self.binding("target", true, self.index)?);
            if !self.op("}") {
                self.expect("NEWLINE", None)?;
                self.skip_newlines()?;
            }
        }
        self.expect("OP", Some("}"))?;
        Ok(Json::Array(targets))
    }
    fn declaration(&mut self) -> Result<Json> {
        let start = self.index;
        let value = self.token(0).value.clone();
        if self.context("metric") {
            self.pop()?;
        } else {
            if self.token(0).kind != "KEYWORD"
                || !["study", "design", "generate", "method", "execute", "report"]
                    .contains(&value.as_str())
            {
                return Err(self.error("EXPECTED_DECLARATION", "expected module declaration"));
            }
            self.pop()?;
        }
        let name = self.name()?;
        if value == "design" && self.op("=") {
            let expression = self.rhs()?;
            return self.node(
                "design_declaration_reference",
                start,
                vec![("name", Json::string(name)), ("expression", expression)],
            );
        }
        let statement = match value.as_str() {
            "study" => Statement::Component,
            "design" => Statement::Design,
            "generate" => Statement::Generator(true),
            "method" => Statement::Local(true),
            "metric" => Statement::Metric,
            "execute" => Statement::Binding,
            "report" => Statement::Report,
            _ => unreachable!(),
        };
        let previous_report_mode = self.report_mode;
        self.report_mode = value == "report";
        let body_result = self.block(statement);
        self.report_mode = previous_report_mode;
        let body = body_result?;
        self.node(
            &format!("{value}_declaration"),
            start,
            vec![("name", Json::string(name)), ("body", body)],
        )
    }
    fn validate_study(&self, study: &Json) -> Result<()> {
        let body = study
            .get("body")
            .and_then(Json::as_array)
            .expect("study body");
        let position = study
            .get("span")
            .and_then(|span| span.get("byte_start"))
            .and_then(Json::as_number)
            .expect("study span");
        let start = self
            .tokens
            .iter()
            .position(|token| token.span.byte_start == position)
            .expect("located study");
        let roles = [
            "aims",
            "design",
            "generate",
            "targets",
            "evaluate",
            "replication",
        ];
        for role in roles {
            let count = body
                .iter()
                .filter(|node| {
                    node.get("tag")
                        .and_then(Json::as_str)
                        .is_some_and(|tag| tag.strip_suffix("_reference").unwrap_or(tag) == role)
                })
                .count();
            if count != 1 {
                return Err(self.error_at(
                    "STUDY_COMPONENTS",
                    "study requires exactly six singleton components",
                    start,
                ));
            }
        }
        let mut methods = Vec::new();
        let mut names = Vec::new();
        for component in body {
            match component
                .get("tag")
                .and_then(Json::as_str)
                .expect("component tag")
            {
                "inline_method" | "method_reference" => methods.push(component),
                "methods" => methods.extend(
                    component
                        .get("body")
                        .and_then(Json::as_array)
                        .expect("methods body")
                        .iter(),
                ),
                "operation" => names.push(
                    component
                        .get("name")
                        .and_then(Json::as_str)
                        .expect("operation name"),
                ),
                _ => (),
            }
        }
        if methods.is_empty() {
            return Err(self.error_at(
                "STUDY_METHOD_REQUIRED",
                "study requires at least one method",
                start,
            ));
        }
        names.extend(methods.iter().map(|method| {
            method
                .get("name")
                .and_then(Json::as_str)
                .expect("method name")
        }));
        let mut unique = BTreeSet::new();
        if names.iter().any(|name| !unique.insert(*name)) {
            return Err(self.error_at(
                "DUPLICATE_PROCEDURE",
                "duplicate method or operation",
                start,
            ));
        }
        Ok(())
    }
    fn module(&mut self) -> Result<Json> {
        self.skip_newlines()?;
        if self.at("EOF", None, 0) {
            return Err(self.error("EMPTY_MODULE", "module must contain a declaration"));
        }
        let mut declarations = Vec::new();
        while !self.at("EOF", None, 0) {
            let declaration = self.declaration()?;
            if declaration.get("tag").and_then(Json::as_str) == Some("study_declaration") {
                self.validate_study(&declaration)?;
            }
            declarations.push(declaration);
            if !self.at("EOF", None, 0) {
                self.expect("NEWLINE", None)?;
                self.skip_newlines()?;
            }
        }
        let first = declarations
            .first()
            .expect("nonempty module")
            .get("span")
            .expect("declaration span");
        let last = declarations
            .last()
            .expect("nonempty module")
            .get("span")
            .expect("declaration span");
        let span = Json::object(vec![
            (
                "byte_start",
                first.get("byte_start").expect("span start").clone(),
            ),
            ("byte_end", last.get("byte_end").expect("span end").clone()),
            ("line", first.get("line").expect("span line").clone()),
            ("column", first.get("column").expect("span column").clone()),
        ]);
        let tree = Json::object(vec![
            ("tag", Json::string("module")),
            ("span", span),
            ("declarations", Json::Array(declarations)),
        ]);
        Ok(Json::object(vec![
            ("schema", Json::string("SimLang-AST-v0.1")),
            ("mode", Json::string("module")),
            ("tree", tree),
        ]))
    }
}

fn direct(node: &Json) -> bool {
    let mut current = node;
    while current.get("tag").and_then(Json::as_str) == Some("group") {
        current = current.get("expression").expect("group expression");
    }
    matches!(
        current.get("tag").and_then(Json::as_str),
        Some("name" | "domain" | "qualified" | "math_callable")
    )
}
