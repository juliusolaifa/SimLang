//! Source-derived, bounded scientific checking. No realization or store access.
//!
//! This module consumes the engine's located AST. Descriptors are constructed
//! from that AST, never accepted as caller-supplied authorization metadata.

mod inference;
mod inference_reports;

use crate::exact::Exact;
use crate::frontend::{Diagnostic, Json, Span};
use crate::ordered_rows;
use crate::registered_fit::{self, FitCall, Projection};
use crate::regression::{Family, Model};
use std::collections::{BTreeMap, BTreeSet};

use crate::checked::{
    MAX_DESCRIPTOR_BYTES, MAX_DRAW_COUNT, MAX_EDGES, MAX_FACTORS, MAX_ID_BYTES, MAX_METHODS,
    MAX_NODES, MAX_REPLICATES, MAX_SCENARIOS,
};
pub use crate::checked::{PlanDiagnostic, VerifiedDocument, check_and_plan, check_targets};

type Result<T> = std::result::Result<T, Diagnostic>;

#[derive(Clone, Debug)]
pub(crate) struct BindingResult {
    pub scientific: Json,
    pub execution: Json,
    pub reporting: Json,
    pub selected_study: String,
    pub scenario_count: usize,
    pub replicates: u64,
    pub words_per_scenario: Vec<u64>,
    pub method_count: usize,
}

#[derive(Clone, Debug, PartialEq, Eq)]
struct Type {
    domain: String,
    shape: Vec<usize>,
}

impl Type {
    fn scalar(domain: &str) -> Self {
        Self {
            domain: domain.to_owned(),
            shape: Vec::new(),
        }
    }
    fn numeric(&self) -> bool {
        matches!(
            self.domain.as_str(),
            "Real"
                | "PositiveReal"
                | "NonnegativeReal"
                | "Integer"
                | "Natural"
                | "PositiveInteger"
                | "Rational"
                | "Probability"
        )
    }
    fn scalar_numeric(&self) -> bool {
        self.shape.is_empty() && self.numeric()
    }
    fn carrier(&self) -> &'static str {
        match self.domain.as_str() {
            "Integer" | "Natural" | "PositiveInteger" => "exact_integer",
            "Boolean" | "Hypothesis" => "boolean",
            "StudentT" | "Normal" | "PointMass" | "Bernoulli" | "Binomial" | "Poisson" => "law",
            "Interval" => "interval",
            registered_fit::DOMAIN => "registered_fit",
            registered_fit::STANDARD_ERRORS_DOMAIN => "registered_regression_standard_errors",
            _ => "real",
        }
    }
    fn json(&self) -> Json {
        Json::object(vec![
            (
                "kind",
                Json::string(if self.shape.is_empty() {
                    "scalar"
                } else {
                    "array"
                }),
            ),
            ("domain", Json::string(&self.domain)),
            (
                "shape",
                Json::Array(self.shape.iter().map(|n| Json::number(*n)).collect()),
            ),
        ])
    }
    fn graph(&self, kind: &str, target: Option<&str>) -> Json {
        Json::object(vec![
            ("kind", Json::string(kind)),
            ("carrier", Json::string(self.carrier())),
            ("domain", Json::string(&self.domain)),
            ("target", target.map(Json::string).unwrap_or(Json::Null)),
            (
                "shape",
                Json::Array(self.shape.iter().map(|n| Json::number(*n)).collect()),
            ),
        ])
    }
}

#[derive(Clone, Debug)]
struct Port {
    producer: String,
    name: String,
    ty: Json,
}

#[derive(Clone, Debug)]
struct Value {
    ty: Type,
    exact: Option<Exact>,
    boolean: Option<bool>,
    dependencies: BTreeMap<String, Port>,
}

impl Value {
    fn typed(ty: Type) -> Self {
        Self {
            ty,
            exact: None,
            boolean: None,
            dependencies: BTreeMap::new(),
        }
    }
    fn with_port(mut self, name: &str, port: Port) -> Self {
        self.dependencies = BTreeMap::from([(name.to_owned(), port)]);
        self
    }
    fn value_json(&self) -> Json {
        if let Some(value) = &self.exact {
            Json::string(value.canonical())
        } else if let Some(value) = self.boolean {
            Json::Bool(value)
        } else {
            Json::Null
        }
    }
}

#[derive(Clone, Debug)]
struct Factor {
    name: String,
    ty: Type,
    values: Vec<Value>,
    public: bool,
}

#[derive(Clone)]
struct Target {
    name: String,
    identity: String,
    ty: Type,
    port: Port,
    definition_name: Option<String>,
    hypothesis: Option<bool>,
}

#[derive(Default)]
struct Builder {
    nodes: Vec<Json>,
    grants: Vec<Json>,
    obligations: Vec<Json>,
    construction_bytes: usize,
}

impl Builder {
    fn reserve(&mut self, bytes: usize) -> Result<()> {
        let total = self.construction_bytes.saturating_add(bytes);
        need(
            total <= MAX_DESCRIPTOR_BYTES,
            &Json::Null,
            "DESCRIPTOR_LIMIT",
            "checked descriptor construction exceeds the cumulative 32 MiB budget",
        )?;
        self.construction_bytes = total;
        Ok(())
    }
    fn node(
        &mut self,
        id: &str,
        operation: &str,
        output: &str,
        ty: Json,
        inputs: Vec<(String, Port, &'static str)>,
    ) -> Result<Port> {
        need(
            self.nodes.len() < MAX_NODES,
            &Json::Null,
            "PLAN_NODE_LIMIT",
            "checked graph exceeds the 16384-node construction budget",
        )?;
        need(
            self.grants.len().saturating_add(inputs.len()) <= MAX_EDGES,
            &Json::Null,
            "PLAN_EDGE_LIMIT",
            "checked graph exceeds the 65536-edge construction budget",
        )?;
        need(
            id.len() <= MAX_ID_BYTES,
            &Json::Null,
            "PLAN_IDENTIFIER_LIMIT",
            "expanded graph identity exceeds the 8192-byte profile",
        )?;
        let mut bytes = json_size_bound(&ty)
            .saturating_add(256)
            .saturating_add(string_size_bound(id))
            .saturating_add(string_size_bound(operation))
            .saturating_add(string_size_bound(output));
        for (name, source, kind) in &inputs {
            // Both the exact grant record and its input occurrence retain these
            // identities. Reserve an upper bound before allocating either.
            let repeated = source
                .producer
                .len()
                .saturating_add(source.name.len())
                .saturating_add(id.len())
                .saturating_add(name.len());
            bytes = bytes
                .saturating_add(repeated.saturating_mul(24))
                .saturating_add(string_size_bound(kind).saturating_mul(2))
                .saturating_add(json_size_bound(&source.ty))
                .saturating_add(1536);
        }
        self.reserve(bytes)?;
        let mut bound = Vec::new();
        for (name, source, kind) in inputs {
            let grant = key("grant", &[&source.producer, &source.name, id, &name]);
            need(
                grant.len() <= MAX_ID_BYTES,
                &Json::Null,
                "PLAN_IDENTIFIER_LIMIT",
                "expanded grant identity exceeds the 8192-byte profile",
            )?;
            self.grants.push(Json::object(vec![
                ("id", Json::string(&grant)),
                ("producer", Json::string(&source.producer)),
                ("port", Json::string(&source.name)),
                ("consumer", Json::string(id)),
                ("kind", Json::string(kind)),
            ]));
            bound.push(Json::object(vec![
                ("name", Json::string(name)),
                ("producer", Json::string(source.producer)),
                ("port", Json::string(source.name)),
                ("type", source.ty),
                ("grant", Json::string(grant)),
                ("required_grant", Json::string(kind)),
            ]));
        }
        self.nodes.push(Json::object(vec![
            ("id", Json::string(id)),
            ("operation", Json::string(operation)),
            ("revision", Json::string("r1")),
            (
                "outputs",
                Json::Array(vec![Json::object(vec![
                    ("name", Json::string(output)),
                    ("type", ty.clone()),
                ])]),
            ),
            ("inputs", Json::Array(bound)),
            ("realized", Json::Bool(false)),
        ]));
        Ok(Port {
            producer: id.to_owned(),
            name: output.to_owned(),
            ty,
        })
    }
    fn obligation(
        &mut self,
        scope: &str,
        code: &str,
        status: &str,
        expression: &Json,
    ) -> Result<()> {
        self.reserve(
            json_size_bound(expression)
                .saturating_add(string_size_bound(scope))
                .saturating_add(string_size_bound(code))
                .saturating_add(string_size_bound(status))
                .saturating_add(256),
        )?;
        self.obligations.push(Json::object(vec![
            ("scope", Json::string(scope)),
            ("code", Json::string(code)),
            ("status", Json::string(status)),
            ("expression", payload(expression)),
        ]));
        Ok(())
    }
}

// JSON control-character escaping expands each input byte at most sixfold.
// Saturation makes an overflow a profile refusal instead of an allocation.
fn string_size_bound(value: &str) -> usize {
    value.len().saturating_mul(6).saturating_add(2)
}
fn json_size_bound(value: &Json) -> usize {
    match value {
        Json::Null | Json::Bool(_) => 5,
        Json::Number(_) => 20,
        Json::String(value) => string_size_bound(value),
        Json::Array(values) => values.iter().fold(2usize, |n, value| {
            n.saturating_add(json_size_bound(value)).saturating_add(1)
        }),
        Json::Object(fields) | Json::Node { fields, .. } => fields
            .iter()
            .filter(|(name, _)| name != "span")
            .fold(2usize, |n, (name, value)| {
                n.saturating_add(string_size_bound(name))
                    .saturating_add(json_size_bound(value))
                    .saturating_add(2)
            }),
    }
}

fn key(kind: &str, parts: &[&str]) -> String {
    let mut value = format!("{}:{kind}", kind.len());
    for part in parts {
        value.push_str(&format!("|{}:{part}", part.len()));
    }
    value
}
fn tag(node: &Json) -> &str {
    node.get("tag").and_then(Json::as_str).unwrap_or("")
}
fn text<'a>(node: &'a Json, field: &str) -> &'a str {
    node.get(field).and_then(Json::as_str).unwrap_or("")
}
fn array<'a>(node: &'a Json, field: &str) -> &'a [Json] {
    node.get(field).and_then(Json::as_array).unwrap_or(&[])
}
fn child<'a>(node: &'a Json, field: &str) -> &'a Json {
    node.get(field).unwrap_or(&Json::Null)
}
fn ungroup(mut node: &Json) -> &Json {
    while tag(node) == "group" {
        node = child(node, "expression");
    }
    node
}
fn span(node: &Json) -> Span {
    let at = child(node, "span");
    Span {
        byte_start: at.get("byte_start").and_then(Json::as_number).unwrap_or(0),
        byte_end: at.get("byte_end").and_then(Json::as_number).unwrap_or(0),
        line: at.get("line").and_then(Json::as_number).unwrap_or(1),
        column: at.get("column").and_then(Json::as_number).unwrap_or(1),
    }
}
fn error(node: &Json, code: &'static str, message: impl Into<String>) -> Diagnostic {
    let capability = matches!(
        code,
        "SOURCE_PROFILE"
            | "STUDY_PROFILE"
            | "DESIGN_PROFILE"
            | "DESIGN_LIMIT"
            | "SCENARIO_LIMIT"
            | "METHOD_LIMIT"
            | "GENERATOR_PROFILE"
            | "SAMPLER_PROFILE"
            | "ROW_SOURCE_SHAPE"
            | "ROW_PARAMETER_PROFILE"
            | "METHOD_BODY_PROFILE"
            | "TYPE_PROFILE"
            | "OUTPUT_ROLE_PROFILE"
            | "OPERATION_PROFILE"
            | "EXPRESSION_PROFILE"
            | "EVALUATION_PROFILE"
            | "UNCERTAINTY_PROFILE"
            | "BACKEND_PROFILE"
            | "REPORT_PROFILE"
            | "POWER_PROFILE"
            | "EXACT_VALUE_PROFILE"
            | "DIMENSION_LIMIT"
            | "DRAW_COUNT_LIMIT"
            | "REPLICATION_LIMIT"
            | "SEED_PROFILE"
            | "LOCAL_PROFILE"
            | "TARGET_VALUE_PROFILE"
            | "DESCRIPTOR_LIMIT"
            | "PLAN_NODE_LIMIT"
            | "PLAN_EDGE_LIMIT"
            | "PLAN_IDENTIFIER_LIMIT"
    );
    Diagnostic::new(
        if capability {
            "capability"
        } else {
            "scientific_check"
        },
        code,
        message,
        span(node),
    )
}
fn need(ok: bool, node: &Json, code: &'static str, message: impl Into<String>) -> Result<()> {
    if ok {
        Ok(())
    } else {
        Err(error(node, code, message))
    }
}

/// Source locations and decimal spelling belong to source custody, not to the
/// normalized scientific expression. Ordering of named declarations is retained.
fn payload(node: &Json) -> Json {
    match node {
        Json::Node { fields, .. } | Json::Object(fields) => {
            let numeric = tag(node) == "number";
            Json::Object(
                fields
                    .iter()
                    .filter(|(name, _)| name != "span")
                    .map(|(name, value)| {
                        let value = if numeric && name == "value" {
                            value
                                .as_str()
                                .and_then(|s| Exact::parse(s).ok())
                                .map(|n| Json::string(n.canonical()))
                                .unwrap_or_else(|| payload(value))
                        } else {
                            payload(value)
                        };
                        (name.clone(), value)
                    })
                    .collect(),
            )
        }
        Json::Array(values) => Json::Array(values.iter().map(payload).collect()),
        _ => node.clone(),
    }
}

fn domain_implies(actual: &str, expected: &str) -> bool {
    actual == expected
        || match actual {
            "PositiveInteger" => matches!(
                expected,
                "Natural" | "Integer" | "PositiveReal" | "NonnegativeReal" | "Rational" | "Real"
            ),
            "Natural" => matches!(
                expected,
                "Integer" | "NonnegativeReal" | "Rational" | "Real"
            ),
            "Integer" => matches!(expected, "Rational" | "Real"),
            "PositiveReal" => matches!(expected, "NonnegativeReal" | "Real"),
            "NonnegativeReal" | "Rational" => expected == "Real",
            "Probability" => matches!(expected, "NonnegativeReal" | "Real"),
            _ => false,
        }
}

fn membership(domain: &str, value: &Value) -> bool {
    if domain == "Boolean" {
        return value.boolean.is_some();
    }
    let Some(n) = &value.exact else {
        return false;
    };
    match domain {
        "Real" | "Rational" => true,
        "PositiveReal" => n.is_positive(),
        "NonnegativeReal" => n.is_nonnegative(),
        "Integer" => n.is_integer(),
        "Natural" => n.is_integer() && n.is_nonnegative(),
        "PositiveInteger" => n.is_integer() && n.is_positive(),
        "Probability" => {
            n.is_nonnegative()
                && Exact::parse("1")
                    .and_then(|one| one.checked_sub(n))
                    .is_ok_and(|x| x.is_nonnegative())
        }
        _ => false,
    }
}

fn exact(node: &Json, literal: &str) -> Result<Exact> {
    Exact::parse(literal).map_err(|e| error(node, "EXACT_VALUE_PROFILE", e.to_string()))
}
fn literal(node: &Json) -> Result<Value> {
    let node = ungroup(node);
    if tag(node) == "boolean" {
        return Ok(Value {
            ty: Type::scalar("Boolean"),
            exact: None,
            boolean: match child(node, "value") {
                Json::Bool(value) => Some(*value),
                _ => None,
            },
            dependencies: BTreeMap::new(),
        });
    }
    let number = if tag(node) == "number" {
        exact(node, text(node, "value"))?
    } else if tag(node) == "unary"
        && matches!(text(node, "operator"), "+" | "-")
        && tag(child(node, "operand")) == "number"
    {
        let n = exact(node, text(child(node, "operand"), "value"))?;
        if text(node, "operator") == "-" {
            exact(node, "0")?
                .checked_sub(&n)
                .map_err(|e| error(node, "EXACT_VALUE_PROFILE", e.to_string()))?
        } else {
            n
        }
    } else {
        return Err(error(
            node,
            "SCALAR_LITERAL_PROFILE",
            "an exact scalar number or Boolean literal is required",
        ));
    };
    let domain = if tag(node) == "unary" && text(node, "operator") == "-" {
        // The frozen expression rule gives unary negation a Real carrier;
        // exact membership may still establish a narrower formal input type.
        "Real"
    } else if number.is_integer() {
        if number.is_positive() {
            "PositiveInteger"
        } else if number.is_nonnegative() {
            "Natural"
        } else {
            "Integer"
        }
    } else if number.is_positive() {
        "PositiveReal"
    } else {
        "Rational"
    };
    Ok(Value {
        ty: Type::scalar(domain),
        exact: Some(number),
        boolean: None,
        dependencies: BTreeMap::new(),
    })
}

fn arguments<'a>(call: &'a Json, parameters: &[&str]) -> Result<Vec<&'a Json>> {
    need(
        tag(call) == "call",
        call,
        "CALL_PROFILE",
        "a direct registered call is required",
    )?;
    let mut bound = vec![None; parameters.len()];
    let mut position = 0;
    for arg in array(call, "arguments") {
        let name = child(arg, "name").as_str();
        let index = if let Some(name) = name {
            parameters
                .iter()
                .position(|p| *p == name)
                .ok_or_else(|| error(arg, "ARGUMENT", format!("unknown argument {name}")))?
        } else {
            let index = position;
            position += 1;
            index
        };
        need(index < bound.len(), arg, "ARITY", "too many arguments")?;
        need(
            bound[index].is_none(),
            arg,
            "ARGUMENT",
            "duplicate argument binding",
        )?;
        bound[index] = Some(child(arg, "expression"));
    }
    need(
        bound.iter().all(Option::is_some),
        call,
        "ARITY",
        "missing required argument",
    )?;
    Ok(bound.into_iter().map(Option::unwrap).collect())
}

/// Binding shape of the adopted balanced product law, with names resolved
/// from the source instead of the study label or the operand values.
struct OrderedRowSource<'a> {
    predictors: &'a str,
    count: &'a Json,
    model: &'a Json,
    intercept: &'a Json,
    slope: &'a Json,
}

fn balanced_row_source<'a>(
    law: &'a Json,
    draw: &'a Json,
    bindings: &[&'a Json],
    observed: &BTreeSet<String>,
    factors: &[Factor],
) -> Result<OrderedRowSource<'a>> {
    need(
        bindings.len() == 2 && matches!(child(draw, "count"), Json::Null),
        law,
        "ROW_SOURCE_SHAPE",
        "ordered responses require two preceding bindings and an implicit row extent",
    )?;
    let predictor = text(bindings[0], "name");
    let eta = text(bindings[1], "name");
    let response = text(draw, "name");
    need(
        [predictor, eta, response]
            .into_iter()
            .collect::<BTreeSet<_>>()
            .len()
            == 3
            && !factors.iter().any(|f| {
                [predictor, eta, response, "repeat_blocks", ordered_rows::LAW]
                    .contains(&f.name.as_str())
            })
            && bindings
                .iter()
                .all(|b| matches!(child(b, "type"), Json::Null))
            && observed.len() == 2
            && observed.contains(predictor)
            && observed.contains(response),
        law,
        "ROW_SOURCE_SHAPE",
        "the registered effect must observe its distinct ordered predictor and response only",
    )?;
    let repeats = ungroup(child(bindings[0], "expression"));
    need(
        tag(child(repeats, "callee")) == "name"
            && text(child(repeats, "callee"), "name") == "repeat_blocks",
        repeats,
        "ROW_SOURCE_SHAPE",
        "expected the registered repeat_blocks predictor",
    )?;
    let repeat = arguments(repeats, &["n", "left", "right"])?;
    let left = ungroup(repeat[1]);
    let right = ungroup(repeat[2]);
    need(
        tag(left) == "unary"
            && text(left, "operator") == "-"
            && tag(ungroup(child(left, "operand"))) == "number"
            && Exact::parse(text(ungroup(child(left, "operand")), "value"))
                .ok()
                .and_then(|v| v.to_u64())
                == Some(1)
            && tag(right) == "number"
            && Exact::parse(text(right, "value"))
                .ok()
                .and_then(|v| v.to_u64())
                == Some(1),
        repeats,
        "ROW_SOURCE_SHAPE",
        "predictor blocks must contain minus one followed by plus one",
    )?;
    let expression = ungroup(child(bindings[1], "expression"));
    let product = ungroup(child(expression, "right"));
    let design = ungroup(child(product, "right"));
    let args = arguments(law, &["model", "mean", "variance"])?;
    let eta_arg = ungroup(args[1]);
    let variance = ungroup(args[2]);
    need(
        tag(expression) == "binary"
            && text(expression, "operator") == "+"
            && tag(product) == "binary"
            && text(product, "operator") == "*"
            && tag(design) == "name"
            && text(design, "name") == predictor
            && tag(eta_arg) == "name"
            && text(eta_arg, "name") == eta
            && tag(variance) == "number"
            && Exact::parse(text(variance, "value"))
                .ok()
                .and_then(|v| v.to_u64())
                == Some(1),
        law,
        "ROW_SOURCE_SHAPE",
        "expected intercept plus slope times the exact predictor and a unit configuration",
    )?;
    let count = ungroup(repeat[0]);
    let model = ungroup(args[0]);
    let intercept = ungroup(child(expression, "left"));
    let slope = ungroup(child(product, "left"));
    let dependencies = [count, model, intercept, slope];
    need(
        dependencies.iter().all(|d| tag(d) == "name")
            && dependencies
                .iter()
                .map(|d| text(d, "name"))
                .collect::<BTreeSet<_>>()
                .len()
                == 4
            && dependencies.iter().enumerate().all(|(i, d)| {
                factors
                    .iter()
                    .any(|f| f.name == text(d, "name") && f.public == (i < 2))
            }),
        law,
        "ROW_INFORMATION_SCOPE",
        "ordered regression requires public size and model and protected intercept and slope factors",
    )?;
    Ok(OrderedRowSource {
        predictors: predictor,
        count,
        model,
        intercept,
        slope,
    })
}

struct BoundGenerator {
    descriptor: Json,
    observed: BTreeMap<String, Value>,
    observations: Vec<Json>,
    words: u64,
}

fn bind_ordered_rows(
    source: &OrderedRowSource<'_>,
    draw: &Json,
    row: &BTreeMap<String, Value>,
    builder: &mut Builder,
    scenario_id: &str,
) -> Result<BoundGenerator> {
    let count = infer(source.count, row, builder, scenario_id)?;
    let model = infer(source.model, row, builder, scenario_id)?;
    let intercept = infer(source.intercept, row, builder, scenario_id)?;
    let slope = infer(source.slope, row, builder, scenario_id)?;
    let n = count.exact.as_ref().and_then(Exact::to_u64).unwrap_or(0) as usize;
    let exact = |value: &Value| {
        value.exact.clone().ok_or_else(|| {
            error(
                draw,
                "ROW_PARAMETER_PROFILE",
                "row parameters require exact scalar declarations",
            )
        })
    };
    let law = ordered_rows::RowLaw::new(n, &exact(&model)?, &exact(&intercept)?, &exact(&slope)?)
        .ok_or_else(|| {
        error(
            draw,
            "ROW_PARAMETER_PROFILE",
            "outside the adopted A3/A4 size, model or parameter domain",
        )
    })?;
    let words = (n * law.words_per_row()) as u64;
    let name = text(draw, "name");
    let draw_id = key("draw", &[scenario_id, name]);
    let ty = Type {
        domain: "Real".to_owned(),
        shape: vec![n],
    };
    let mut inputs = dependencies(&count, "internal");
    for value in [&model, &intercept, &slope] {
        inputs.extend(dependencies(value, "internal"));
    }
    let raw = builder.node(
        &draw_id,
        ordered_rows::OPERATION,
        name,
        ty.graph("ordinary", None),
        inputs,
    )?;
    let mut observed = BTreeMap::new();
    let mut declarations = Vec::new();
    for (name, operation, producer, inputs) in [
        (
            source.predictors,
            "observe_fixed_rows",
            key("observed", &[scenario_id, source.predictors]),
            dependencies(&count, "internal"),
        ),
        (
            name,
            "observe_projection",
            raw.producer.clone(),
            vec![("draw".to_owned(), raw.clone(), "internal")],
        ),
    ] {
        let projection = builder.node(
            &key("observed", &[scenario_id, name]),
            operation,
            name,
            ty.graph("ordinary", None),
            inputs,
        )?;
        declarations.push(Json::object(vec![
            ("name", Json::string(name)),
            ("type", ty.json()),
            ("producer", Json::string(producer)),
            ("projection", Json::string(&projection.producer)),
            ("raw_parameter_access", Json::Bool(false)),
            ("realized", Json::Bool(false)),
        ]));
        observed.insert(
            name.to_owned(),
            Value::typed(ty.clone()).with_port(name, projection),
        );
    }
    builder.obligation(
        scenario_id,
        "ORDERED_ROW_NUMERICAL_SAMPLER",
        "pending_native_realization_qualification",
        draw,
    )?;
    let descriptor = Json::object(vec![
        ("name", Json::string(name)),
        ("producer", Json::string(draw_id)),
        ("law", Json::string(ordered_rows::LAW)),
        ("law_revision", Json::string("r1")),
        ("row_model", model.value_json()),
        ("row_intercept", intercept.value_json()),
        ("row_slope", slope.value_json()),
        ("predictors", Json::string(source.predictors)),
        ("count", Json::number(n)),
        ("type", ty.json()),
        ("words_per_unit", Json::string(words.to_string())),
        ("words_consumed", Json::number(0)),
        ("realization", Json::string("pending")),
    ]);
    Ok(BoundGenerator {
        descriptor,
        observed,
        observations: declarations,
        words,
    })
}

fn combine(left: &Value, right: &Value) -> BTreeMap<String, Port> {
    let mut deps = left.dependencies.clone();
    deps.extend(right.dependencies.clone());
    deps
}

fn requirement(
    builder: &mut Builder,
    scope: &str,
    code: &str,
    domain: &str,
    value: &Value,
    at: &Json,
) -> Result<()> {
    need(
        value.ty.scalar_numeric(),
        at,
        "NUMERIC_TYPE",
        "a numeric scalar is required",
    )?;
    let satisfied = if value.exact.is_some() {
        membership(domain, value)
    } else {
        domain_implies(&value.ty.domain, domain)
    };
    if value.exact.is_some() && !satisfied {
        return Err(error(
            at,
            "DOMAIN_VIOLATION",
            format!("{code}: operand violates {domain}"),
        ));
    }
    builder.obligation(
        scope,
        code,
        if satisfied {
            "satisfied"
        } else {
            "pending_realization"
        },
        at,
    )?;
    Ok(())
}

fn scalar_law_parameters(
    args: &[&Json],
    env: &BTreeMap<String, Value>,
    builder: &mut Builder,
    scope: &str,
) -> Result<(Vec<Exact>, BTreeMap<String, Port>)> {
    let mut exact_values = Vec::with_capacity(args.len());
    let mut dependencies = BTreeMap::new();
    for arg in args {
        let value = infer(arg, env, builder, scope)?;
        let exact = value.exact.ok_or_else(|| {
            error(
                arg,
                "LAW_PARAMETER_TYPE",
                "the bounded scalar law requires an exact numeric parameter",
            )
        })?;
        exact_values.push(exact);
        dependencies.extend(value.dependencies);
    }
    Ok((exact_values, dependencies))
}

fn infer(
    node: &Json,
    env: &BTreeMap<String, Value>,
    builder: &mut Builder,
    scope: &str,
) -> Result<Value> {
    let node = ungroup(node);
    match tag(node) {
        "number" | "boolean" => literal(node),
        "name" => env.get(text(node, "name")).cloned().ok_or_else(|| {
            error(
                node,
                "UNBOUND_NAME",
                format!(
                    "undeclared or unauthorized mathematical name {}",
                    text(node, "name")
                ),
            )
        }),
        "target_identity" => Err(error(
            node,
            "TARGET_VALUE",
            "target identities are descriptive bindings and cannot be mathematical values",
        )),
        "field" => Err(error(
            node,
            "AMBIENT_SOURCE",
            "method expressions may read only their explicitly bound inputs and prior locals",
        )),
        "unary" => {
            let op = text(node, "operator");
            need(
                matches!(op, "+" | "-"),
                node,
                "OPERATION_PROFILE",
                "only numeric signs are supported by this checked expression profile",
            )?;
            let mut value = infer(child(node, "operand"), env, builder, scope)?;
            need(
                value.ty.scalar_numeric(),
                node,
                "NUMERIC_TYPE",
                "numeric scalar sign operand required",
            )?;
            if op == "-" {
                value.exact = value
                    .exact
                    .as_ref()
                    .map(|x| {
                        exact(node, "0")?
                            .checked_sub(x)
                            .map_err(|e| error(node, "EXACT_VALUE_PROFILE", e.to_string()))
                    })
                    .transpose()?;
                value.ty = Type::scalar("Real");
            }
            Ok(value)
        }
        "binary" | "superscript_power" => {
            let superscript = tag(node) == "superscript_power";
            let op = if superscript {
                "^"
            } else {
                text(node, "operator")
            };
            need(
                matches!(op, "+" | "-" | "*" | "/" | "^"),
                node,
                "OPERATION_PROFILE",
                format!("operation {op} is outside the scalar arithmetic profile"),
            )?;
            let left = infer(
                child(node, if superscript { "base" } else { "left" }),
                env,
                builder,
                scope,
            )?;
            let right = if superscript {
                let x = exact(node, text(node, "exponent"))?;
                Value {
                    ty: Type::scalar("Integer"),
                    exact: Some(x),
                    boolean: None,
                    dependencies: BTreeMap::new(),
                }
            } else {
                infer(child(node, "right"), env, builder, scope)?
            };
            need(
                left.ty.scalar_numeric() && right.ty.scalar_numeric(),
                node,
                "NUMERIC_TYPE",
                "this expression profile requires numeric scalar arithmetic operands",
            )?;
            let mut domain = "Real";
            if matches!(op, "+" | "*")
                && domain_implies(&left.ty.domain, "NonnegativeReal")
                && domain_implies(&right.ty.domain, "NonnegativeReal")
            {
                domain = if domain_implies(&left.ty.domain, "PositiveReal")
                    && domain_implies(&right.ty.domain, "PositiveReal")
                {
                    "PositiveReal"
                } else {
                    "NonnegativeReal"
                };
            }
            if op == "/" {
                let nonzero = right
                    .exact
                    .as_ref()
                    .map(|x| x.is_positive() || !x.is_nonnegative());
                need(
                    nonzero != Some(false),
                    node,
                    "DOMAIN_VIOLATION",
                    "division by exact zero is forbidden",
                )?;
                builder.obligation(
                    scope,
                    "NONZERO",
                    if nonzero == Some(true) || domain_implies(&right.ty.domain, "PositiveReal") {
                        "satisfied"
                    } else {
                        "pending_realization"
                    },
                    node,
                )?;
            }
            let exponent = if op == "^" {
                let r = right.exact.as_ref().ok_or_else(|| {
                    error(
                        node,
                        "POWER_PROFILE",
                        "the bounded power profile requires an exact integer exponent",
                    )
                })?;
                need(
                    r.is_integer(),
                    node,
                    "POWER_PROFILE",
                    "the bounded power profile requires an exact integer exponent",
                )?;
                let signed = r
                    .canonical()
                    .split('/')
                    .next()
                    .unwrap_or("")
                    .parse::<i32>()
                    .map_err(|_| {
                        error(
                            node,
                            "POWER_PROFILE",
                            "power exponent exceeds the bounded exact integer profile",
                        )
                    })?;
                need(
                    (-32..=32).contains(&signed),
                    node,
                    "POWER_PROFILE",
                    "power exponent must lie from -32 through 32",
                )?;
                let positive = left.exact.as_ref().is_some_and(Exact::is_positive)
                    || domain_implies(&left.ty.domain, "PositiveReal");
                let known_zero = left
                    .exact
                    .as_ref()
                    .is_some_and(|x| x.is_nonnegative() && !x.is_positive());
                need(
                    !(known_zero && signed <= 0),
                    node,
                    "DOMAIN_VIOLATION",
                    "zero to a nonpositive exponent is not a real value",
                )?;
                builder.obligation(
                    scope,
                    "REAL_POWER_DOMAIN",
                    if positive || signed > 0 {
                        "satisfied"
                    } else {
                        "pending_realization"
                    },
                    node,
                )?;
                domain = if positive {
                    "PositiveReal"
                } else if signed % 2 == 0 {
                    "NonnegativeReal"
                } else {
                    "Real"
                };
                Some(signed)
            } else {
                None
            };
            let value = if let (Some(a), Some(b)) = (&left.exact, &right.exact) {
                Some(
                    match op {
                        "+" => a.checked_add(b),
                        "-" => a.checked_sub(b),
                        "*" => a.checked_mul(b),
                        "/" => a.checked_div(b),
                        "^" => a.powi(exponent.unwrap()),
                        _ => unreachable!(),
                    }
                    .map_err(|e| error(node, "EXACT_VALUE_PROFILE", e.to_string()))?,
                )
            } else {
                None
            };
            Ok(Value {
                ty: Type::scalar(domain),
                exact: value,
                boolean: None,
                dependencies: combine(&left, &right),
            })
        }
        "call" => {
            let callee = ungroup(child(node, "callee"));
            need(
                tag(callee) == "name",
                node,
                "OPERATION_PROFILE",
                "qualified or external calls are outside this checked profile",
            )?;
            let op = text(callee, "name");
            need(
                !env.contains_key(op),
                callee,
                "SHADOWED_OPERATION",
                "a scoped mathematical binding shadows this registered operation; scalar values are not callable",
            )?;
            match op {
                "coefficient_coordinate"
                | "standard_error_coordinate"
                | "residual_degrees_of_freedom"
                | "coefficients"
                | "model_standard_errors" => {
                    let projection =
                        registered_fit::projection_name(op).expect("registered projection");
                    let (fit, _) =
                        registered_fit::parse_projection(node, projection).ok_or_else(|| {
                            error(
                                node,
                                "FIT_PROJECTION",
                                "a registered fit and exact coordinate required",
                            )
                        })?;
                    let fitted = env
                        .get(fit)
                        .filter(|value| value.ty.domain == registered_fit::DOMAIN)
                        .ok_or_else(|| {
                            error(
                                node,
                                "FIT_PROJECTION",
                                "registered same-method fit operand required",
                            )
                        })?;
                    Ok(Value {
                        ty: match projection {
                            Projection::Estimate => Type::scalar("Real"),
                            Projection::StandardError => Type::scalar("PositiveReal"),
                            Projection::ResidualDf => Type::scalar("PositiveInteger"),
                            Projection::Coefficients => Type {
                                domain: "Real".into(),
                                shape: vec![2],
                            },
                            Projection::ModelStandardErrors => Type {
                                domain: registered_fit::STANDARD_ERRORS_DOMAIN.into(),
                                shape: vec![2],
                            },
                        },
                        exact: None,
                        boolean: None,
                        dependencies: fitted.dependencies.clone(),
                    })
                }
                "mean" | "sd" | "variance" => {
                    let args = arguments(node, &["x"])?;
                    let input = infer(args[0], env, builder, scope)?;
                    if let Some(family) = crate::probability::Family::named(&input.ty.domain)
                        && matches!(op, "mean" | "variance")
                    {
                        return Ok(Value {
                            ty: Type::scalar(if op == "variance" {
                                "NonnegativeReal"
                            } else {
                                match family {
                                    crate::probability::Family::Bernoulli => "Probability",
                                    crate::probability::Family::Binomial
                                    | crate::probability::Family::Poisson => "NonnegativeReal",
                                    _ => "Real",
                                }
                            }),
                            exact: None,
                            boolean: None,
                            dependencies: input.dependencies,
                        });
                    }
                    need(
                        op != "variance",
                        node,
                        "LAW_QUERY_PROFILE",
                        "variance currently requires a registered scalar law descriptor",
                    )?;
                    need(
                        input.ty.numeric() && input.ty.shape.len() == 1,
                        node,
                        "REDUCTION_TYPE",
                        "a numeric vector is required",
                    )?;
                    let minimum = if op == "sd" { 2 } else { 1 };
                    need(
                        input.ty.shape[0] >= minimum,
                        node,
                        "COLLECTION_SIZE",
                        format!("{op} requires at least {minimum} observations"),
                    )?;
                    builder.obligation(
                        scope,
                        if op == "sd" {
                            "SD_MINIMUM_COUNT"
                        } else {
                            "NONEMPTY"
                        },
                        "satisfied",
                        node,
                    )?;
                    Ok(Value {
                        ty: Type::scalar(if op == "sd" {
                            "NonnegativeReal"
                        } else {
                            "Real"
                        }),
                        exact: None,
                        boolean: None,
                        dependencies: input.dependencies,
                    })
                }
                "sqrt" => {
                    let args = arguments(node, &["x"])?;
                    let input = infer(args[0], env, builder, scope)?;
                    requirement(
                        builder,
                        scope,
                        "DOMAIN_NonnegativeReal",
                        "NonnegativeReal",
                        &input,
                        node,
                    )?;
                    Ok(Value {
                        ty: Type::scalar("NonnegativeReal"),
                        exact: None,
                        boolean: None,
                        dependencies: input.dependencies,
                    })
                }
                "PointMass" | "Bernoulli" | "Binomial" | "Poisson" => {
                    let family =
                        crate::probability::Family::named(op).expect("registered scalar law");
                    let args = arguments(node, family.parameters())?;
                    let (values, dependencies) = scalar_law_parameters(&args, env, builder, scope)?;
                    crate::probability::ScalarLaw::new(family, values).map_err(|code| {
                        error(
                            node,
                            code,
                            "parameter lies outside the registered exact or represented law domain",
                        )
                    })?;
                    Ok(Value {
                        ty: Type::scalar(op),
                        exact: None,
                        boolean: None,
                        dependencies,
                    })
                }
                "mass" | "cdf" => {
                    let args = arguments(node, &["D", "x"])?;
                    let distribution = infer(args[0], env, builder, scope)?;
                    let threshold = infer(args[1], env, builder, scope)?;
                    need(
                        crate::probability::Family::named(&distribution.ty.domain).is_some()
                            && threshold.exact.is_some(),
                        node,
                        "LAW_QUERY_PROFILE",
                        "a registered scalar law and an exact scalar threshold are required",
                    )?;
                    Ok(Value {
                        ty: Type::scalar("Probability"),
                        exact: None,
                        boolean: None,
                        dependencies: combine(&distribution, &threshold),
                    })
                }
                "StudentT" => {
                    let args = arguments(node, &["df"])?;
                    let input = infer(args[0], env, builder, scope)?;
                    requirement(
                        builder,
                        scope,
                        "DOMAIN_PositiveReal",
                        "PositiveReal",
                        &input,
                        node,
                    )?;
                    Ok(Value {
                        ty: Type::scalar("StudentT"),
                        exact: None,
                        boolean: None,
                        dependencies: input.dependencies,
                    })
                }
                "Normal" => {
                    let args = arguments(node, &["mean", "variance"])?;
                    let mean = infer(args[0], env, builder, scope)?;
                    let variance = infer(args[1], env, builder, scope)?;
                    requirement(builder, scope, "DOMAIN_Real", "Real", &mean, node)?;
                    requirement(
                        builder,
                        scope,
                        "DOMAIN_PositiveReal",
                        "PositiveReal",
                        &variance,
                        node,
                    )?;
                    Ok(Value {
                        ty: Type::scalar("Normal"),
                        exact: None,
                        boolean: None,
                        dependencies: combine(&mean, &variance),
                    })
                }
                "quantile" => {
                    let args = arguments(node, &["D", "p"])?;
                    let distribution = infer(args[0], env, builder, scope)?;
                    let family = crate::probability::Family::named(&distribution.ty.domain);
                    need(
                        matches!(distribution.ty.domain.as_str(), "StudentT" | "Normal")
                            || family.is_some(),
                        node,
                        "QUANTILE_LAW",
                        "a registered scalar law descriptor is required",
                    )?;
                    let probability = infer(args[1], env, builder, scope)?;
                    requirement(
                        builder,
                        scope,
                        "DOMAIN_Probability",
                        "Probability",
                        &probability,
                        node,
                    )?;
                    let p = probability.exact.as_ref().ok_or_else(|| {
                        error(
                            node,
                            "QUANTILE_PROFILE",
                            "a resolved exact interior probability is required",
                        )
                    })?;
                    let one_minus = exact(node, "1")?
                        .checked_sub(p)
                        .map_err(|e| error(node, "EXACT_VALUE_PROFILE", e.to_string()))?;
                    need(
                        p.is_positive() && one_minus.is_positive(),
                        node,
                        "QUANTILE_PROFILE",
                        "quantile probability must be strictly between zero and one",
                    )?;
                    builder.obligation(
                        scope,
                        "QUANTILE_INTERIOR_PROBABILITY",
                        "satisfied",
                        node,
                    )?;
                    Ok(Value {
                        ty: Type::scalar(family.map_or("Real", |family| family.result_domain())),
                        exact: None,
                        boolean: None,
                        dependencies: combine(&distribution, &probability),
                    })
                }
                "interval" => {
                    let args = arguments(node, &["a", "b"])?;
                    let lower = infer(args[0], env, builder, scope)?;
                    let upper = infer(args[1], env, builder, scope)?;
                    need(
                        lower.ty.scalar_numeric() && upper.ty.scalar_numeric(),
                        node,
                        "INTERVAL_TYPE",
                        "closed interval endpoints must be numeric scalars",
                    )?;
                    let known_order = if let (Some(a), Some(b)) = (&lower.exact, &upper.exact) {
                        Some(
                            b.checked_sub(a)
                                .map_err(|e| error(node, "EXACT_VALUE_PROFILE", e.to_string()))?
                                .is_nonnegative(),
                        )
                    } else {
                        None
                    };
                    need(
                        known_order != Some(false),
                        node,
                        "INTERVAL_ORDER",
                        "closed interval endpoints are reversed",
                    )?;
                    builder.obligation(
                        scope,
                        "INTERVAL_ORDER",
                        if known_order == Some(true) {
                            "satisfied"
                        } else {
                            "pending_realization"
                        },
                        node,
                    )?;
                    Ok(Value {
                        ty: Type::scalar("Interval"),
                        exact: None,
                        boolean: None,
                        dependencies: combine(&lower, &upper),
                    })
                }
                _ => Err(error(
                    node,
                    "OPERATION_PROFILE",
                    format!("{op} is not in the registered native checked expression profile"),
                )),
            }
        }
        _ => Err(error(
            node,
            "EXPRESSION_PROFILE",
            format!(
                "expression form {} is outside the native checked profile",
                tag(node)
            ),
        )),
    }
}

fn target_type(node: &Json, builder: &mut Builder, scope: &str) -> Result<Type> {
    let node = ungroup(node);
    if tag(node) == "name" && text(node, "name") == "Hypothesis" {
        return Ok(Type::scalar("Hypothesis"));
    }
    parse_type(node, &BTreeMap::new(), builder, scope)
}

fn parse_type(
    node: &Json,
    dimensions: &BTreeMap<String, Value>,
    builder: &mut Builder,
    scope: &str,
) -> Result<Type> {
    let node = ungroup(node);
    let (domain, args) = if tag(node) == "domain" {
        (text(node, "value"), &[][..])
    } else if tag(node) == "call" && tag(child(node, "callee")) == "domain" {
        (
            text(child(node, "callee"), "value"),
            array(node, "arguments"),
        )
    } else {
        return Err(error(
            node,
            "TYPE_PROFILE",
            "a scalar domain or one-dimensional ordinary numeric array is required",
        ));
    };
    need(
        matches!(
            domain,
            "Real"
                | "PositiveReal"
                | "NonnegativeReal"
                | "Integer"
                | "Natural"
                | "PositiveInteger"
                | "Rational"
                | "Probability"
                | "Boolean"
        ),
        node,
        "TYPE_PROFILE",
        "unsupported mathematical domain",
    )?;
    need(
        args.len() <= 1 && (args.is_empty() || domain != "Boolean" && domain != "Probability"),
        node,
        "TYPE_PROFILE",
        "only ordinary numeric vectors are supported in this increment",
    )?;
    let mut shape = Vec::new();
    for arg in args {
        need(
            matches!(child(arg, "name"), Json::Null),
            arg,
            "TYPE_ARGUMENT",
            "dependent dimensions must be positional",
        )?;
        let dimension = infer(child(arg, "expression"), dimensions, builder, scope)?;
        let n = dimension.exact.as_ref().and_then(Exact::to_u64).ok_or_else(|| error(arg, "DIMENSION_SOURCE", "dependent extent requires a resolved exact nonnegative integer from explicit scalar inputs"))?;
        need(
            n <= MAX_DRAW_COUNT,
            arg,
            "DIMENSION_LIMIT",
            "vector extent exceeds the bounded 4096-element profile",
        )?;
        shape.push(n as usize);
    }
    Ok(Type {
        domain: domain.to_owned(),
        shape,
    })
}

fn match_type(actual: &Value, expected: &Type, at: &Json) -> Result<()> {
    need(
        actual.ty.shape == expected.shape,
        at,
        "INPUT_SHAPE",
        "actual and declared dimensions differ",
    )?;
    need(
        (actual.ty.domain == "Boolean") == (expected.domain == "Boolean"),
        at,
        "INPUT_TYPE",
        "Boolean and numeric carriers cannot be interchanged",
    )?;
    let proved = if actual.exact.is_some() || actual.boolean.is_some() {
        membership(&expected.domain, actual)
    } else {
        domain_implies(&actual.ty.domain, &expected.domain)
    };
    need(
        proved,
        at,
        "INPUT_DOMAIN",
        "the actual input does not establish its declared domain",
    )
}

fn dependencies(value: &Value, kind: &'static str) -> Vec<(String, Port, &'static str)> {
    value
        .dependencies
        .iter()
        .map(|(name, source)| (name.clone(), source.clone(), kind))
        .collect()
}

fn design(node: &Json, builder: &mut Builder) -> Result<Vec<Factor>> {
    let mut factors = Vec::new();
    let mut names = BTreeSet::new();
    let mut public = BTreeSet::new();
    for entry in array(node, "body") {
        match tag(entry) {
            "binding" => {
                let name = text(entry, "name");
                need(
                    names.insert(name.to_owned()),
                    entry,
                    "DUPLICATE_FACTOR",
                    "design factors must have unique names",
                )?;
                let ty = parse_type(child(entry, "type"), &BTreeMap::new(), builder, "design")?;
                need(
                    ty.shape.is_empty(),
                    entry,
                    "DESIGN_PROFILE",
                    "the checked design profile has scalar factors",
                )?;
                let expression = ungroup(child(entry, "expression"));
                let expressions = if tag(expression) == "sequence" {
                    array(expression, "items").iter().collect::<Vec<_>>()
                } else {
                    vec![expression]
                };
                need(
                    !expressions.is_empty(),
                    expression,
                    "EMPTY_DESIGN",
                    "empty factor collections do not establish a checked scientific design",
                )?;
                let mut values = Vec::new();
                let mut exact_values = BTreeSet::new();
                for expression in expressions {
                    let mut value = literal(expression)?;
                    match_type(&value, &ty, expression)?;
                    need(
                        exact_values.insert(value.value_json().render()),
                        expression,
                        "DUPLICATE_FACTOR_VALUE",
                        "duplicate factor values are outside the bounded design profile",
                    )?;
                    value.ty = ty.clone();
                    values.push(value);
                }
                factors.push(Factor {
                    name: name.to_owned(),
                    ty,
                    values,
                    public: false,
                });
            }
            "public" => {
                for name in array(entry, "names") {
                    let name = name.as_str().unwrap_or("");
                    need(
                        public.insert(name.to_owned()),
                        entry,
                        "DUPLICATE_PUBLIC",
                        "duplicate public design projection",
                    )?;
                }
            }
            _ => {
                return Err(error(
                    entry,
                    "DESIGN_PROFILE",
                    "the checked design profile supports typed literal factors, finite grids and explicit public projections",
                ));
            }
        }
    }
    need(
        !factors.is_empty() && factors.len() <= MAX_FACTORS,
        node,
        "DESIGN_LIMIT",
        "one through sixteen typed design factors are required",
    )?;
    need(
        public.iter().all(|name| names.contains(name)),
        node,
        "PUBLIC_SOURCE",
        "public(...) must name a declared design factor",
    )?;
    for factor in &mut factors {
        factor.public = public.contains(&factor.name);
    }
    let scenarios = factors
        .iter()
        .try_fold(1usize, |n, f| n.checked_mul(f.values.len()))
        .ok_or_else(|| error(node, "SCENARIO_LIMIT", "design grid size overflow"))?;
    need(
        scenarios <= MAX_SCENARIOS,
        node,
        "SCENARIO_LIMIT",
        "the checked design profile permits at most 256 scenarios",
    )?;
    Ok(factors)
}

fn design_rows(factors: &[Factor]) -> Vec<BTreeMap<String, Value>> {
    let mut rows = vec![BTreeMap::new()];
    // The first declared factor varies fastest, matching the finite R design.
    for factor in factors {
        let mut next = Vec::new();
        for value in &factor.values {
            for row in &rows {
                let mut row = row.clone();
                row.insert(factor.name.clone(), value.clone());
                next.push(row);
            }
        }
        rows = next;
    }
    rows
}

fn expression_names(node: &Json, names: &mut BTreeSet<String>) {
    let node = ungroup(node);
    if tag(node) == "name" {
        names.insert(text(node, "name").to_owned());
        return;
    }
    match node {
        Json::Node { fields, .. } | Json::Object(fields) => {
            for (name, value) in fields {
                if name != "span" && name != "callee" {
                    expression_names(value, names);
                }
            }
        }
        Json::Array(values) => {
            for value in values {
                expression_names(value, names);
            }
        }
        _ => {}
    }
}

fn target_truth_sources(targets: &Json) -> BTreeSet<String> {
    let mut sources = BTreeSet::new();
    for target in array(targets, "body") {
        expression_names(child(target, "expression"), &mut sources);
    }
    sources
}

fn reject_target_values(node: &Json, targets: &BTreeSet<String>) -> Result<()> {
    let mut names = BTreeSet::new();
    expression_names(node, &mut names);
    need(
        names.is_disjoint(targets),
        node,
        "TARGET_VALUE",
        "a formal target is a descriptive identity and cannot be read as a mathematical value",
    )
}

fn requests(
    declarations: &[Json],
    study_names: &BTreeSet<String>,
    selected: &str,
    evaluation_names: &BTreeSet<String>,
) -> Result<(Json, Json)> {
    let mut seen = BTreeSet::new();
    let mut execution = Json::Null;
    let mut reporting = Json::Null;
    let mut execute_store = None;
    let mut report_store = None;
    for declaration in declarations {
        let kind = tag(declaration);
        if !matches!(kind, "execute_declaration" | "report_declaration") {
            continue;
        }
        let name = text(declaration, "name");
        need(
            study_names.contains(name),
            declaration,
            "REQUEST_STUDY",
            "execute/report requests must name a study in this source module",
        )?;
        need(
            seen.insert((kind.to_owned(), name.to_owned())),
            declaration,
            "DUPLICATE_REQUEST",
            "at most one execute and one report request may bind each study",
        )?;
        if name != selected {
            continue;
        }
        let mut fields = BTreeMap::new();
        let mut tables = Vec::new();
        for entry in array(declaration, "body") {
            if tag(entry) == "binding" {
                let field = text(entry, "name");
                need(
                    fields
                        .insert(field.to_owned(), child(entry, "expression"))
                        .is_none(),
                    entry,
                    "DUPLICATE_REQUEST_FIELD",
                    "request fields are immutable and unique",
                )?;
                need(
                    matches!(child(entry, "type"), Json::Null),
                    entry,
                    "REQUEST_PROFILE",
                    "request fields cannot carry mathematical annotations",
                )?;
            } else if kind == "report_declaration" && tag(entry) == "report_expression" {
                let call = ungroup(child(entry, "expression"));
                need(
                    tag(call) == "call"
                        && tag(child(call, "callee")) == "name"
                        && text(child(call, "callee"), "name") == "table",
                    entry,
                    "REPORT_PROFILE",
                    "the checked report profile supports explicit table(evaluation, ...) requests",
                )?;
                let mut columns = Vec::new();
                let mut unique = BTreeSet::new();
                for argument in array(call, "arguments") {
                    let expression = ungroup(child(argument, "expression"));
                    let column = text(expression, "name");
                    need(
                        matches!(child(argument, "name"), Json::Null)
                            && tag(expression) == "name"
                            && evaluation_names.contains(column),
                        argument,
                        "REPORT_EVALUATION",
                        "a report table must name checked evaluations of the selected study",
                    )?;
                    need(
                        unique.insert(column.to_owned()),
                        argument,
                        "REPORT_EVALUATION",
                        "report table columns must be unique",
                    )?;
                    columns.push(Json::string(column));
                }
                need(
                    !columns.is_empty(),
                    call,
                    "REPORT_PROFILE",
                    "an explicit nonempty table is required",
                )?;
                tables.push(Json::Array(columns));
            } else {
                return Err(error(
                    entry,
                    "REQUEST_PROFILE",
                    "unsupported execution or report request entry",
                ));
            }
        }
        let field_string = |name: &str| -> Result<String> {
            let value = fields.get(name).copied().ok_or_else(|| {
                error(
                    declaration,
                    "REQUEST_FIELD",
                    format!("missing request field {name}"),
                )
            })?;
            let value = ungroup(value);
            need(
                tag(value) == "string" && !text(value, "value").is_empty(),
                value,
                "REQUEST_FIELD",
                format!("{name} requires a nonempty literal string"),
            )?;
            Ok(text(value, "value").to_owned())
        };
        let store = field_string("store")?;
        if kind == "execute_declaration" {
            need(
                fields.len() == 2 && fields.contains_key("backend"),
                declaration,
                "EXECUTION_PROFILE",
                "execution binding requires exactly backend and store",
            )?;
            let backend = ungroup(fields["backend"]);
            need(
                tag(backend) == "name" && text(backend, "name") == "serial",
                backend,
                "BACKEND_PROFILE",
                "only the prospective serial execution binding is checked in this increment",
            )?;
            execute_store = Some(store.clone());
            execution = Json::object(vec![
                ("study", Json::string(selected)),
                ("backend", Json::string("serial")),
                ("store", Json::string(store)),
                (
                    "binding_status",
                    Json::string("source_bound_prospective_request"),
                ),
                ("store_opened", Json::Bool(false)),
                ("dispatch_authorized", Json::Bool(false)),
            ]);
        } else {
            need(
                fields.len() == 2 && fields.contains_key("snapshot"),
                declaration,
                "REPORT_PROFILE",
                "report binding requires exactly store, snapshot, and explicit tables",
            )?;
            need(
                !tables.is_empty(),
                declaration,
                "REPORT_PROFILE",
                "a report request must contain a table",
            )?;
            let snapshot = field_string("snapshot")?;
            report_store = Some(store.clone());
            reporting = Json::object(vec![
                ("study", Json::string(selected)),
                ("store", Json::string(store)),
                ("snapshot", Json::string(snapshot)),
                ("tables", Json::Array(tables)),
                (
                    "binding_status",
                    Json::string("source_bound_prospective_request"),
                ),
                ("snapshot_materialized", Json::Bool(false)),
            ]);
        }
    }
    if let (Some(execute), Some(report)) = (execute_store, report_store) {
        need(
            execute == report,
            &Json::Null,
            "REQUEST_STORE_MISMATCH",
            "paired execute/report requests name different stores",
        )?;
    }
    Ok((execution, reporting))
}

fn replication(node: &Json) -> Result<(u64, u64, Json)> {
    let mut fields = BTreeMap::new();
    for binding in array(node, "body") {
        need(
            tag(binding) == "binding" && matches!(child(binding, "type"), Json::Null),
            binding,
            "REPLICATION_PROFILE",
            "fixed replication requires unannotated seed and replicates bindings",
        )?;
        need(
            fields
                .insert(text(binding, "name"), child(binding, "expression"))
                .is_none(),
            binding,
            "REPLICATION_PROFILE",
            "replication fields must be unique",
        )?;
    }
    need(
        fields.len() == 2 && fields.contains_key("seed") && fields.contains_key("replicates"),
        node,
        "REPLICATION_PROFILE",
        "the checked profile requires exactly seed and replicates",
    )?;
    let seed_value = literal(fields["seed"])?;
    let replicate_value = literal(fields["replicates"])?;
    let seed = seed_value
        .exact
        .as_ref()
        .and_then(Exact::to_u64)
        .ok_or_else(|| {
            error(
                fields["seed"],
                "SEED_PROFILE",
                "seed must be an exact integer in the adopted reference RNG profile",
            )
        })?;
    need(
        seed <= u64::from(crate::rng::MAX_SEED),
        fields["seed"],
        "SEED_PROFILE",
        "seed exceeds the adopted MRG32k3a reference range 0 through 2147483647",
    )?;
    let replicates = replicate_value
        .exact
        .as_ref()
        .and_then(Exact::to_u64)
        .ok_or_else(|| {
            error(
                fields["replicates"],
                "REPLICATION_PROFILE",
                "replicates must be a resolved exact positive integer",
            )
        })?;
    need(
        (1..=MAX_REPLICATES).contains(&replicates),
        fields["replicates"],
        "REPLICATION_LIMIT",
        "fixed replication permits one through 1000000 declared units per scenario",
    )?;
    Ok((
        seed,
        replicates,
        Json::object(vec![
            ("policy", Json::string("fixed")),
            ("seed", seed_value.value_json()),
            ("replicates", replicate_value.value_json()),
            (
                "population",
                Json::string("complete_declared_eligible_cohort"),
            ),
            ("unit_realization", Json::string("pending")),
        ]),
    ))
}

fn bind_fit(
    expression: &Json,
    inputs: &[Json],
    env: &BTreeMap<String, Value>,
    row_scope: Option<(&str, &str, &str)>,
) -> Result<Value> {
    let call = FitCall::parse(expression).ok_or_else(|| {
        error(
            expression,
            "FIT_MODEL_PROFILE",
            "only registered native y ~ x and y ~ 1 model forms are supported",
        )
    })?;
    let (predictor, response, model_factor) = row_scope.ok_or_else(|| {
        error(
            expression,
            "FIT_OBSERVATION_SCOPE",
            "native regression requires the registered ordered observation pair",
        )
    })?;
    for (formal, origin, name) in [
        (call.predictor_formal, "observed", predictor),
        (call.response_formal, "observed", response),
        (call.family_formal, "context", model_factor),
    ] {
        need(
            inputs.iter().any(|input| {
                let source = child(input, "source");
                text(input, "name") == formal
                    && text(source, "form") == origin
                    && text(source, "name") == name
            }),
            expression,
            "FIT_OBSERVATION_SCOPE",
            "model and observed operands must come from the exact registered projections of this occurrence",
        )?;
    }
    let mut fitted = Value::typed(Type::scalar(registered_fit::DOMAIN));
    for formal in [
        call.predictor_formal,
        call.response_formal,
        call.family_formal,
    ] {
        fitted.dependencies.extend(env[formal].dependencies.clone());
    }
    Ok(fitted)
}

#[derive(Clone, Copy, PartialEq, Eq)]
struct FitProjection<'a> {
    fit: &'a str,
    coordinate: usize,
    kind: Projection,
}

fn fit_projection<'a>(
    expression: &'a Json,
    locals: &BTreeMap<String, FitProjection<'a>>,
) -> Option<FitProjection<'a>> {
    let node = ungroup(expression);
    if tag(node) == "name" {
        return locals.get(text(node, "name")).copied();
    }
    let kind = registered_fit::projection_name(text(child(node, "callee"), "name"))?;
    let (fit, coordinate) = registered_fit::parse_projection(node, kind)?;
    Some(FitProjection {
        fit,
        coordinate,
        kind,
    })
}

#[allow(clippy::too_many_arguments)]
fn fitted_bound<'a>(
    bound: &'a Json,
    sign: &str,
    env: &BTreeMap<String, Value>,
    locals: &BTreeMap<String, FitProjection<'a>>,
    definitions: &BTreeMap<String, &'a Json>,
    builder: &mut Builder,
    scope: &str,
) -> Result<(&'a str, &'static str)> {
    let refuse = || {
        error(
            bound,
            "FIT_INFERENCE_PROFILE",
            "expected a registered 95% Student or Wald bound on the slope of one full fit",
        )
    };
    let node = ungroup(bound);
    need(
        tag(node) == "binary" && text(node, "operator") == sign,
        node,
        "FIT_INFERENCE_PROFILE",
        "opposite registered confidence bound signs required",
    )?;
    let estimate = fit_projection(child(node, "left"), locals).ok_or_else(refuse)?;
    let product = ungroup(child(node, "right"));
    let se = fit_projection(child(product, "right"), locals).ok_or_else(refuse)?;
    need(
        tag(product) == "binary"
            && text(product, "operator") == "*"
            && estimate.kind == Projection::Estimate
            && se.kind == Projection::StandardError
            && estimate.fit == se.fit
            && estimate.coordinate == 1
            && se.coordinate == 1,
        bound,
        "FIT_INFERENCE_PROFILE",
        "fit, estimated slope and SE must match the registered bound",
    )?;
    let q = ungroup(child(product, "left"));
    let q = if tag(q) == "name" {
        ungroup(definitions.get(text(q, "name")).ok_or_else(refuse)?)
    } else {
        q
    };
    need(
        text(child(q, "callee"), "name") == "quantile",
        q,
        "FIT_INFERENCE_PROFILE",
        "registered confidence bound requires a quantile",
    )?;
    let args = arguments(q, &["D", "p"])?;
    let probability = infer(args[1], env, builder, scope)?;
    need(
        probability.exact == Some(exact(q, "39/40")?),
        q,
        "FIT_INFERENCE_PROFILE",
        "registered slope confidence requires the exact 0.975 quantile",
    )?;
    let law = ungroup(args[0]);
    let procedure = match text(child(law, "callee"), "name") {
        "Normal" => {
            let args = arguments(law, &["mean", "variance"])?;
            let mean = infer(args[0], env, builder, scope)?;
            let variance = infer(args[1], env, builder, scope)?;
            need(
                mean.exact == Some(exact(q, "0")?) && variance.exact == Some(exact(q, "1")?),
                law,
                "FIT_INFERENCE_PROFILE",
                "Wald slope inference requires the standard Normal law",
            )?;
            "wald"
        }
        "StudentT" => {
            let args = arguments(law, &["df"])?;
            let df = fit_projection(args[0], locals).ok_or_else(refuse)?;
            need(
                df.fit == estimate.fit && df.kind == Projection::ResidualDf,
                law,
                "FIT_INFERENCE_PROFILE",
                "Student law must consume the same fit's residual rank information",
            )?;
            "student"
        }
        _ => return Err(refuse()),
    };
    Ok((estimate.fit, procedure))
}

/// One admitted conditional form: equality of the verified public model
/// formal to a registered family code, with a null scientific alternative.
#[derive(Clone, Copy)]
struct FamilyGuard<'a> {
    selector: &'a str,
    required: u64,
    selected: bool,
}
impl FamilyGuard<'_> {
    fn expression(self, source: &Json, selected_expression: Json) -> Json {
        Json::object(vec![
            ("tag", Json::string("registered_family_case")),
            ("selector", Json::string(self.selector)),
            ("required_model", Json::number(self.required as usize)),
            ("selected", Json::Bool(self.selected)),
            ("source_expression", payload(source)),
            (
                "selected_expression",
                if self.selected {
                    selected_expression
                } else {
                    Json::Null
                },
            ),
        ])
    }
}

fn named_call(node: &Json, name: &str) -> bool {
    let node = ungroup(node);
    let callee = ungroup(child(node, "callee"));
    tag(node) == "call" && tag(callee) == "name" && text(callee, "name") == name
}

fn family_case<'a>(
    expression: &'a Json,
    env: &BTreeMap<String, Value>,
    origins: &BTreeMap<String, (Json, &str)>,
    model_factor: Option<&str>,
) -> Result<(Option<FamilyGuard<'a>>, &'a Json)> {
    if !named_call(expression, "if") {
        return Ok((None, expression));
    }
    need(
        !env.contains_key("if"),
        expression,
        "SHADOWED_OPERATION",
        "a scoped value shadows the conditional operation",
    )?;
    let expression = ungroup(expression);
    let args = arguments(expression, &["condition", "yes", "no"])?;
    let condition = ungroup(args[0]);
    let left = ungroup(child(condition, "left"));
    let right = ungroup(child(condition, "right"));
    let selector = text(left, "name");
    need(
        tag(condition) == "binary"
            && text(condition, "operator") == "=="
            && tag(left) == "name"
            && tag(right) == "number",
        condition,
        "CONDITIONAL_CONDITION",
        "registered family selection requires equality of a formal to a literal code",
    )?;
    need(
        model_factor.is_some_and(|model| {
            origins.get(selector).is_some_and(|(source, _)| {
                text(source, "form") == "context" && text(source, "name") == model
            })
        }),
        condition,
        "CONDITIONAL_SELECTOR",
        "conditional selector must be the exact authorized public model input",
    )?;
    let required = literal(right)?
        .exact
        .as_ref()
        .and_then(Exact::to_u64)
        .filter(|code| registered_fit::family(*code).is_some())
        .ok_or_else(|| {
            error(
                right,
                "CONDITIONAL_FAMILY",
                "expected registered family code 1 or 2",
            )
        })?;
    let actual = env
        .get(selector)
        .filter(|v| v.ty == Type::scalar("PositiveInteger"))
        .and_then(|value| value.exact.as_ref())
        .and_then(Exact::to_u64)
        .filter(|code| registered_fit::family(*code).is_some())
        .ok_or_else(|| {
            error(
                left,
                "CONDITIONAL_SELECTOR",
                "selector must bind an exact registered integer model",
            )
        })?;
    let alternative = ungroup(args[2]);
    need(
        named_call(alternative, "not_applicable")
            && array(alternative, "arguments").is_empty()
            && !env.contains_key("not_applicable"),
        alternative,
        "CONDITIONAL_ALTERNATIVE",
        "registered conditional alternative must be the unshadowed nullary not_applicable()",
    )?;
    Ok((
        Some(FamilyGuard {
            selector,
            required,
            selected: actual == required,
        }),
        args[1],
    ))
}

fn ordered_coefficient_operand(
    expression: &Json,
    methods: &BTreeMap<String, MethodResult>,
) -> bool {
    let expression = ungroup(expression);
    let object = ungroup(child(expression, "object"));
    if tag(expression) != "field" || tag(object) != "name" {
        return false;
    }
    methods
        .get(text(object, "name"))
        .and_then(|method| method.ports.get(text(expression, "name")))
        .is_some_and(|(port, role, _)| {
            role == "Estimate"
                && text(&port.ty, "domain") == "Real"
                && array(&port.ty, "shape") == [Json::number(2)]
        })
}

/// Register one original error carrier per fitted output and keep the named
/// reductions (including paired contrasts and MCSE) at the cohort boundary.
fn coefficient_evaluations(
    declarations: &[Json],
    methods: &BTreeMap<String, MethodResult>,
    targets: &BTreeMap<String, Target>,
    scenario: &str,
    builder: &mut Builder,
) -> Result<(Vec<Json>, Vec<Json>)> {
    let mut physical = Vec::new();
    let mut requested = Vec::new();
    let mut by_port = BTreeMap::new();
    let mut by_request = BTreeMap::new();
    for declaration in declarations {
        let name = text(declaration, "name");
        let call = ungroup(child(declaration, "expression"));
        let callee = ungroup(child(call, "callee"));
        let operation = text(callee, "name");
        need(
            tag(call) == "call" && tag(callee) == "name",
            call,
            "EVALUATION_PROFILE",
            "a direct registered coefficient metric is required",
        )?;
        let args = array(call, "arguments");
        let expected = if operation == "paired_difference" {
            2
        } else {
            1
        };
        need(
            args.len() == expected && args.iter().all(|arg| child(arg, "name") == &Json::Null),
            call,
            "EVALUATION_ARGUMENT",
            "registered coefficient requests use positional operands",
        )?;
        let operand = ungroup(child(&args[0], "expression"));
        let (target_id, selections, base_operation) = match operation {
            "bias" | "mse" | "rmse" | "failure_rate" => {
                need(
                    ordered_coefficient_operand(operand, methods),
                    operand,
                    "EVALUATION_ROLE",
                    "a registered ordered coefficient estimate port is required",
                )?;
                let producer_name = text(ungroup(child(operand, "object")), "name");
                let output_name = text(operand, "name");
                let (port, _, target_id) = &methods[producer_name].ports[output_name];
                let target = targets
                    .values()
                    .find(|target| target.identity == *target_id)
                    .expect("target belongs to this scenario");
                need(
                    target.ty.domain == "Real" && target.ty.shape == [2],
                    operand,
                    "EVALUATION_TARGET",
                    "coefficient evaluation requires the original ordered target",
                )?;
                let selected = if let Some(selection) = by_port.get(&port.producer) {
                    *selection
                } else {
                    builder.node(
                        &key("evaluation", &[scenario, name]),
                        "metric.coefficient_error",
                        name,
                        target.ty.graph("metric", Some(target_id)),
                        vec![
                            ("operand".to_owned(), port.clone(), "internal"),
                            ("reference".to_owned(), target.port.clone(), "reference"),
                        ],
                    )?;
                    physical.push(Json::object(vec![
                        ("name", Json::string(name)),
                        ("operation", Json::string("coefficient_error")),
                        ("producer", Json::string(producer_name)),
                        ("output", Json::string(output_name)),
                        ("producer_identity", Json::string(&port.producer)),
                        ("target", Json::string(target_id)),
                        ("target_name", Json::string(&target.name)),
                        ("uncertainty", Json::string("none")),
                        ("population", Json::string("eligible")),
                        (
                            "denominator_policy",
                            Json::string("complete_declared_eligible_cohort"),
                        ),
                        ("missing_operands", Json::string("withhold_point_estimate")),
                        ("value", Json::Null),
                        ("scientific_admission", Json::Bool(false)),
                    ]));
                    by_port.insert(port.producer.clone(), name);
                    name
                };
                (target_id.as_str(), vec![selected], operation)
            }
            "paired_difference" | "mcse" => {
                let resolve =
                    |operand: &Json| {
                        by_request.get(text(operand, "name")).filter(|_| tag(operand) == "name")
                        .ok_or_else(|| error(operand, "EVALUATION_DEPENDENCY",
                            "cohort reductions must refer to a preceding named source request"))
                    };
                let (target, selected, base): &(&str, Vec<&str>, &str) = resolve(operand)?;
                if operation == "paired_difference" {
                    let (other_target, other_selected, other_base) =
                        resolve(ungroup(child(&args[1], "expression")))?;
                    need(
                        *base == "bias"
                            && *other_base == "bias"
                            && target == other_target
                            && selected.len() == 1
                            && other_selected.len() == 1
                            && selected != other_selected,
                        call,
                        "EVALUATION_PAIRED_COHORT",
                        "paired coefficient bias requires distinct ports for the same scenario target",
                    )?;
                    (*target, vec![selected[0], other_selected[0]], operation)
                } else {
                    need(
                        matches!(*base, "bias" | "mse" | "rmse" | "paired_difference")
                            && text(operand, "name") != name,
                        call,
                        "UNCERTAINTY_PROFILE",
                        "registered uncertainty requires a coefficient performance request",
                    )?;
                    // Only requests with a point-estimate operation belong in the
                    // lookup used by other reductions.
                    (*target, selected.clone(), *base)
                }
            }
            _ => {
                return Err(error(
                    call,
                    "EVALUATION_PROFILE",
                    "operation is outside the registered coefficient metric profile",
                ));
            }
        };
        requested.push(Json::object(vec![
            ("name", Json::string(name)),
            ("operation", Json::string(operation)),
            ("base_operation", Json::string(base_operation)),
            ("target", Json::string(target_id)),
            (
                "materializations",
                Json::Array(selections.iter().map(Json::string).collect()),
            ),
            ("source_expression", payload(call)),
        ]));
        if operation != "mcse" {
            by_request.insert(name, (target_id, selections, base_operation));
        }
    }
    Ok((physical, requested))
}

// A shared operation publishes ordinary scalar ports from the selected unit's
// observed projections. Ports are immutable and may use earlier ports in the
// same block. Method consumers receive only explicitly named port bindings.
#[derive(Default)]
struct SharedOperation {
    name: String,
    ports: BTreeMap<String, Value>,
    declarations: Vec<Json>,
}

fn bind_shared_operation(
    declaration: Option<&Json>,
    observed: &BTreeMap<String, Value>,
    scenario: &str,
    builder: &mut Builder,
) -> Result<SharedOperation> {
    let Some(declaration) = declaration else {
        return Ok(SharedOperation::default());
    };
    let name = text(declaration, "name");
    let body = array(declaration, "body");
    need(
        !body.is_empty() && body.len() <= 16,
        declaration,
        "SHARED_OPERATION_PROFILE",
        "a shared operation requires one through sixteen ordinary scalar ports",
    )?;
    let scope = key("operation", &[scenario, name]);
    let mut operation = SharedOperation {
        name: name.to_owned(),
        ..SharedOperation::default()
    };
    let mut env = observed.clone();
    for output in body {
        let port_name = text(output, "name");
        need(
            tag(output) == "output" && !env.contains_key(port_name),
            output,
            "SHARED_OPERATION_PORT",
            "shared outputs must be distinct typed ports and must not shadow observations",
        )?;
        let ty = parse_type(child(output, "type"), &BTreeMap::new(), builder, &scope)?;
        let expression = child(output, "expression");
        let value = infer(expression, &env, builder, &scope)?;
        need(
            ty.scalar_numeric() && !value.dependencies.is_empty(),
            output,
            "SHARED_OPERATION_PORT",
            "a shared port must be a scalar number derived from observed data or prior ports",
        )?;
        match_type(&value, &ty, output)?;
        let inputs = value
            .dependencies
            .into_iter()
            .map(|(input, source)| {
                let kind = if observed.contains_key(&input) {
                    "observed"
                } else {
                    "internal"
                };
                (input, source, kind)
            })
            .collect();
        let producer = key("shared_output", &[&scope, port_name]);
        let port = builder.node(
            &producer,
            "shared_expression",
            port_name,
            ty.graph("ordinary", None),
            inputs,
        )?;
        let value = Value::typed(ty.clone()).with_port(port_name, port);
        env.insert(port_name.to_owned(), value.clone());
        operation.ports.insert(port_name.to_owned(), value);
        operation.declarations.push(Json::object(vec![
            ("operation", Json::string(name)),
            ("name", Json::string(port_name)),
            ("producer", Json::string(producer)),
            ("type", ty.json()),
            ("expression", payload(expression)),
        ]));
    }
    Ok(operation)
}

struct MethodResult {
    descriptor: Json,
    ports: BTreeMap<String, (Port, String, String)>,
}

#[allow(clippy::too_many_arguments)]
fn method(
    definition: &Json,
    invocation: &Json,
    scope: &str,
    factors: &[Factor],
    values: &BTreeMap<String, Value>,
    observed: &BTreeMap<String, Value>,
    shared: &SharedOperation,
    targets: &BTreeMap<String, Target>,
    truth_sources: &BTreeSet<String>,
    row_scope: Option<(&str, &str, &str, &str)>,
    targets_only: bool,
    builder: &mut Builder,
) -> Result<MethodResult> {
    let call = ungroup(child(invocation, "expression"));
    let mut slots = BTreeMap::new();
    let mut ordered_slots = Vec::new();
    for declaration in array(definition, "body") {
        if matches!(tag(declaration), "input_slot" | "target_slot") {
            let name = text(declaration, "name");
            need(
                slots.insert(name.to_owned(), declaration).is_none(),
                declaration,
                "DUPLICATE_FORMAL",
                "method formal inputs and targets must have distinct names",
            )?;
            ordered_slots.push(name.to_owned());
        }
    }
    let mut args = BTreeMap::new();
    for arg in array(call, "arguments") {
        let name = child(arg, "name").as_str().ok_or_else(|| {
            error(
                arg,
                "METHOD_ARGUMENT",
                "all method actuals must be explicitly named",
            )
        })?;
        need(
            args.insert(name.to_owned(), child(arg, "expression"))
                .is_none(),
            arg,
            "METHOD_ARGUMENT",
            "each formal requires exactly one actual",
        )?;
    }
    need(
        args.len() == slots.len() && args.keys().eq(slots.keys()),
        call,
        "METHOD_ARGUMENT",
        "method invocation requires exactly the declared named formal inputs and targets",
    )?;
    let public: BTreeSet<_> = factors
        .iter()
        .filter(|f| f.public)
        .map(|f| f.name.as_str())
        .collect();
    let mut actuals = BTreeMap::new();
    let mut origins = BTreeMap::new();
    let mut target_formals = BTreeMap::new();
    let mut dimensions = BTreeMap::new();
    for name in &ordered_slots {
        let formal = slots[name];
        let actual = ungroup(args[name]);
        if tag(formal) == "target_slot" {
            need(
                tag(actual) == "target_identity",
                actual,
                "TARGET_BINDING",
                "a target formal requires an explicit targets.name identity",
            )?;
            let target = targets.get(text(actual, "name")).ok_or_else(|| {
                error(
                    actual,
                    "TARGET_BINDING",
                    "target does not belong to the selected study",
                )
            })?;
            let formal_type = target_type(child(formal, "type"), builder, scope)?;
            need(
                formal_type == target.ty,
                formal,
                "TARGET_CARRIER",
                "formal and actual target carriers must agree exactly",
            )?;
            target_formals.insert(name.clone(), target.clone());
            continue;
        }
        let (value, origin, grant) = if tag(actual) == "field"
            && tag(child(actual, "object")) == "name"
        {
            let space = text(child(actual, "object"), "name");
            let actual_name = text(actual, "name");
            match space {
                "context" => {
                    need(
                        public.contains(actual_name),
                        actual,
                        "PRIVATE_CONTEXT",
                        "a method context actual requires an explicit public(...) projection",
                    )?;
                    need(
                        !truth_sources.contains(actual_name),
                        actual,
                        "TRUTH_ACCESS",
                        "public(...) does not authorize method access to a truth-bearing design factor",
                    )?;
                    let value = values
                        .get(actual_name)
                        .ok_or_else(|| error(actual, "SOURCE_BINDING", "unknown design factor"))?
                        .clone();
                    (
                        value,
                        Json::object(vec![
                            ("form", Json::string("context")),
                            ("name", Json::string(actual_name)),
                        ]),
                        "public",
                    )
                }
                "observed" => {
                    let value = observed
                        .get(actual_name)
                        .ok_or_else(|| {
                            error(
                                actual,
                                "UNOBSERVED_SOURCE",
                                "observed actual must name an explicit observe(...) projection",
                            )
                        })?
                        .clone();
                    (
                        value,
                        Json::object(vec![
                            ("form", Json::string("observed")),
                            ("name", Json::string(actual_name)),
                        ]),
                        "observed",
                    )
                }
                _ if space == shared.name => {
                    let value = shared
                        .ports
                        .get(actual_name)
                        .ok_or_else(|| {
                            error(
                                actual,
                                "SHARED_OPERATION_PORT",
                                "no such port on the declared shared operation",
                            )
                        })?
                        .clone();
                    (
                        value,
                        Json::object(vec![
                            ("form", Json::string("shared")),
                            ("operation", Json::string(space)),
                            ("name", Json::string(actual_name)),
                        ]),
                        "internal",
                    )
                }
                _ => {
                    return Err(error(
                        actual,
                        "SOURCE_PROFILE",
                        "method actuals require explicit context, observed or registered shared projections",
                    ));
                }
            }
        } else {
            need(
                tag(actual) != "target_identity",
                actual,
                "TARGET_VALUE",
                "a target identity cannot satisfy an ordinary input",
            )?;
            let value = literal(actual)?;
            (
                value,
                Json::object(vec![
                    ("form", Json::string("literal")),
                    ("value", payload(actual)),
                ]),
                "internal",
            )
        };
        if value.ty.shape.is_empty() {
            dimensions.insert(name.clone(), value.clone());
        }
        actuals.insert(name.clone(), value);
        origins.insert(name.clone(), (origin, grant));
    }
    let mut env = BTreeMap::new();
    let mut input_descriptors = Vec::new();
    for name in &ordered_slots {
        let formal = slots[name];
        if tag(formal) == "target_slot" {
            continue;
        }
        let actual = &actuals[name];
        let expected = parse_type(child(formal, "type"), &dimensions, builder, scope)?;
        match_type(actual, &expected, formal)?;
        let (origin, grant) = &origins[name];
        let actual_port = if actual.dependencies.is_empty() {
            builder.node(
                &key("literal", &[scope, name]),
                "exact_literal",
                "value",
                actual.ty.graph("ordinary", None),
                vec![],
            )?
        } else {
            need(
                actual.dependencies.len() == 1,
                formal,
                "SOURCE_BINDING",
                "one exact source projection must supply each formal input",
            )?;
            actual.dependencies.values().next().unwrap().clone()
        };
        let source_identity = Json::object(vec![
            ("producer", Json::string(&actual_port.producer)),
            ("port", Json::string(&actual_port.name)),
        ]);
        let port = builder.node(
            &key("input", &[scope, name]),
            "bind_input",
            "value",
            expected.graph("ordinary", None),
            vec![(name.clone(), actual_port, grant)],
        )?;
        let mut bound = actual.clone();
        bound.ty = expected.clone();
        env.insert(name.clone(), bound.with_port(name, port));
        input_descriptors.push(Json::object(vec![
            ("name", Json::string(name)),
            ("expected", expected.json()),
            ("actual_type", actual.ty.json()),
            ("actual_value", actual.value_json()),
            ("source", origin.clone()),
            ("source_identity", source_identity),
            ("status", Json::string("satisfied")),
            ("access", Json::string("authorized_static_projection")),
            ("realized_observation", Json::Bool(false)),
        ]));
    }
    if target_formals
        .values()
        .any(|target| !target.ty.scalar_numeric())
    {
        let (x, y, family, _) = row_scope.expect("structured targets require checked row law");
        let permitted = |projection, name| {
            origins
                .values()
                .filter(|(origin, _)| {
                    text(origin, "form") == projection && text(origin, "name") == name
                })
                .count()
                == 1
        };
        need(
            permitted("observed", x) && permitted("observed", y) && permitted("context", family),
            invocation,
            "TARGET_MODEL_BINDING",
            "registered method requires the exact observed design and response and public model projection",
        )?;
    }
    let target_descriptors = Json::Array(
        target_formals
            .iter()
            .map(|(formal, target)| {
                Json::object(vec![
                    ("formal", Json::string(formal)),
                    ("name", Json::string(&target.name)),
                    ("identity", Json::string(&target.identity)),
                    ("carrier", target.ty.json()),
                    ("use", Json::string("descriptive_only")),
                ])
            })
            .collect(),
    );
    let target_names: BTreeSet<_> = target_formals.keys().cloned().collect();
    if targets_only {
        for (formal, target) in &target_formals {
            builder.node(
                &key("target_formal", &[scope, formal]),
                "bind_target_identity",
                "identity",
                target.ty.graph("target", Some(&target.identity)),
                vec![(formal.clone(), target.port.clone(), "reference")],
            )?;
        }
        let mut output_roles = Vec::new();
        let mut output_names = BTreeSet::new();
        for entry in array(definition, "body") {
            reject_target_values(child(entry, "expression"), &target_names)?;
            if tag(entry) != "output" {
                continue;
            }
            let role = ungroup(child(entry, "type"));
            let role_name = text(child(role, "callee"), "name");
            let reference = ungroup(arguments(role, &["target"])?[0]);
            let target = target_formals
                .get(text(reference, "name"))
                .filter(|_| tag(reference) == "name")
                .ok_or_else(|| {
                    error(
                        role,
                        "OUTPUT_TARGET",
                        "an output role must name an exact formal target",
                    )
                })?;
            let supported_role = match role_name {
                "Estimate" | "StandardError" => target.ty.numeric(),
                "ConfidenceSet" => target.ty.scalar_numeric(),
                "PValue" | "TestDecision" => target.ty.domain == "Hypothesis",
                _ => false,
            };
            need(
                supported_role,
                role,
                "OUTPUT_TARGET_ROLE",
                "declared role is incompatible with its target carrier",
            )?;
            let name = text(entry, "name");
            need(
                output_names.insert(name),
                entry,
                "DUPLICATE_OUTPUT",
                "scientific output ports must have unique names",
            )?;
            output_roles.push(Json::object(vec![
                ("port", Json::string(name)),
                ("role", Json::string(role_name)),
                ("target", Json::string(&target.identity)),
                ("expression_checked", Json::Bool(false)),
            ]));
        }
        return Ok(MethodResult {
            descriptor: Json::object(vec![
                ("name", Json::string(text(invocation, "name"))),
                ("owner", Json::string(scope)),
                ("definition", Json::string(text(definition, "name"))),
                ("inputs", Json::Array(input_descriptors)),
                ("targets", target_descriptors),
                ("output_roles", Json::Array(output_roles)),
                ("outputs_checked", Json::Bool(false)),
            ]),
            ports: BTreeMap::new(),
        });
    }
    let mut local_names: BTreeSet<_> = slots.keys().cloned().collect();
    let mut locals = Vec::new();
    let mut port_descriptors = Vec::new();
    let mut ports: BTreeMap<String, (Port, String, String)> = BTreeMap::new();
    let mut fit_calls = BTreeMap::new();
    let mut local_definitions = BTreeMap::new();
    let mut likelihoods = BTreeMap::new();
    let mut probability_sources = BTreeMap::new();
    let mut local_fit_projections = BTreeMap::new();
    let mut family_locals: BTreeMap<String, FamilyGuard<'_>> = BTreeMap::new();
    let mut estimate_fit_projections = BTreeMap::new();
    let mut fit_dependent = BTreeSet::new();
    let mut fit_models = BTreeMap::new();
    let mut estimate_ports: BTreeMap<String, Vec<String>> = BTreeMap::new();
    let mut estimate_totals: BTreeMap<String, usize> = BTreeMap::new();
    for entry in array(definition, "body") {
        let ty = ungroup(child(entry, "type"));
        if tag(entry) == "output"
            && tag(ty) == "call"
            && text(child(ty, "callee"), "name") == "Estimate"
            && let Ok(args) = arguments(ty, &["target"])
            && tag(ungroup(args[0])) == "name"
        {
            *estimate_totals
                .entry(text(ungroup(args[0]), "name").to_owned())
                .or_default() += 1;
        }
    }
    for entry in array(definition, "body") {
        if matches!(tag(entry), "input_slot" | "target_slot") {
            continue;
        }
        need(
            matches!(tag(entry), "binding" | "output"),
            entry,
            "METHOD_BODY_PROFILE",
            "method bodies support immutable scalar locals and explicitly targeted scientific outputs",
        )?;
        let name = text(entry, "name");
        if tag(entry) == "binding" {
            need(
                local_names.insert(name.to_owned()),
                entry,
                "DUPLICATE_BINDING",
                "method formal and local names are immutable and distinct",
            )?;
        } else {
            need(
                !ports.contains_key(name),
                entry,
                "DUPLICATE_OUTPUT",
                "scientific output ports must have unique names",
            )?;
        }
        let source_expression = child(entry, "expression");
        reject_target_values(source_expression, &target_names)?;
        let (guard, expression) = family_case(
            source_expression,
            &env,
            &origins,
            row_scope.map(|(_, _, model, _)| model),
        )?;
        // An identity projection may carry a declared nonapplicability.
        // An arithmetic or fitting expression cannot consume it as a value.
        let guard = guard.or_else(|| {
            let name = ungroup(expression);
            (tag(name) == "name")
                .then(|| family_locals.get(text(name, "name")).copied())
                .flatten()
        });
        let inactive = guard.is_some_and(|case| !case.selected);
        let is_fit = registered_fit::is_fit(expression);
        let mut checked_expression = payload(expression);
        let mut checked_test = None;
        let value = if is_fit {
            need(
                tag(entry) == "binding",
                entry,
                "FIT_MODEL_PROFILE",
                "a native fit must be a committed local producer",
            )?;
            let scoped = row_scope.map(|(x, y, family, _)| (x, y, family));
            let result = bind_fit(expression, &input_descriptors, &env, scoped)?;
            let fit = FitCall::parse(expression).expect("validated fit");
            if let Some(case) = guard {
                need(
                    case.required == 2
                        && fit.model == Model::InterceptOnly
                        && case.selector == fit.family_formal,
                    expression,
                    "CONDITIONAL_FIT_FAMILY",
                    "conditional fitting is scoped to the registered restricted Poisson fit",
                )?;
            }
            let family = env[fit.family_formal]
                .exact
                .as_ref()
                .and_then(Exact::to_u64)
                .and_then(registered_fit::family)
                .ok_or_else(|| {
                    error(
                        expression,
                        "FIT_MODEL_PROFILE",
                        "exact registered model at the fit boundary required",
                    )
                })?;
            fit_models.insert(name.to_owned(), (fit.model, family));
            fit_calls.insert(name.to_owned(), fit);
            result
        } else if let Some((pair, value, lowered)) =
            inference::likelihood(expression, &env, &fit_calls, guard)?
        {
            likelihoods.insert(name.to_owned(), pair);
            checked_expression = lowered;
            value
        } else if let Some((test, value, lowered)) = inference::probability(
            expression,
            &env,
            &local_definitions,
            &fit_calls,
            &local_fit_projections,
            &likelihoods,
            guard,
        )? {
            checked_test = Some(test);
            checked_expression = lowered;
            value
        } else if tag(entry) == "output"
            && let Some((test, value, lowered)) =
                inference::decision(expression, &env, &probability_sources, guard)?
        {
            checked_test = Some(test);
            checked_expression = lowered;
            value
        } else {
            if tag(ungroup(expression)) == "name" {
                checked_test = probability_sources
                    .get(text(ungroup(expression), "name"))
                    .copied();
            }
            if let Some(case) = guard
                && named_call(expression, "quantile")
            {
                let args = arguments(ungroup(expression), &["D", "p"])?;
                if named_call(args[0], "StudentT") {
                    let df = arguments(ungroup(args[0]), &["df"])?[0];
                    need(
                        case.required == 1
                            && fit_projection(df, &local_fit_projections).is_some_and(
                                |projection| {
                                    projection.kind == Projection::ResidualDf
                                        && fit_models
                                            .get(projection.fit)
                                            .is_some_and(|(model, _)| *model == Model::Full)
                                },
                            ),
                        expression,
                        "CONDITIONAL_STUDENT_FAMILY",
                        "conditional Student quantile requires a Gaussian guard and full-fit residual rank",
                    )?;
                }
            }
            let inferred = infer(expression, &env, builder, scope)?;
            if row_scope.is_some()
                && guard.is_none()
                && let Some(lowered) = inference::wald_critical(expression, &env, builder, scope)?
            {
                checked_expression = lowered;
            }
            inferred
        };
        need(
            inactive
                || value
                    .dependencies
                    .keys()
                    .all(|name| family_locals.get(name).is_none_or(|case| case.selected)),
            expression,
            "CONDITIONAL_DEPENDENCY",
            "an active expression cannot use a nonapplicable local as a numerical operand",
        )?;
        let depends_on_fit = is_fit
            || value
                .dependencies
                .keys()
                .any(|name| fit_dependent.contains(name));
        let projection = fit_projection(expression, &local_fit_projections);

        if tag(entry) == "binding" {
            need(
                value.ty.scalar_numeric()
                    || value.ty.domain == "Boolean"
                    || is_fit
                    || crate::probability::Family::named(&value.ty.domain).is_some(),
                entry,
                "LOCAL_PROFILE",
                "the checked method profile permits ordinary scalar locals and registered scalar law descriptors",
            )?;
            if !matches!(child(entry, "type"), Json::Null) {
                let annotation = parse_type(child(entry, "type"), &dimensions, builder, scope)?;
                need(
                    annotation == value.ty,
                    entry,
                    "LOCAL_ANNOTATION",
                    "an explicit local annotation must equal the inferred type",
                )?;
            }
            if depends_on_fit {
                fit_dependent.insert(name.to_owned());
            }
            if let Some(projection) = projection {
                local_fit_projections.insert(name.to_owned(), projection);
            }
            let mut inputs = if inactive {
                vec![]
            } else {
                dependencies(&value, "internal")
            };
            local_definitions.insert(name.to_owned(), expression);
            if let Some(test) = checked_test {
                probability_sources.insert(name.to_owned(), test);
            }
            let mut executable = checked_expression;
            if let Some(case) = guard {
                if !inputs.iter().any(|(name, _, _)| name == case.selector) {
                    inputs.extend(dependencies(&env[case.selector], "internal"));
                }
                executable = case.expression(source_expression, executable);
                family_locals.insert(name.to_owned(), case);
            }
            let port = builder.node(
                &key("local", &[scope, name]),
                if inactive {
                    "conditional.not_applicable"
                } else if is_fit {
                    "stats.regression"
                } else {
                    "typed_expression"
                },
                "value",
                value.ty.graph("ordinary", None),
                inputs,
            )?;
            locals.push(Json::object(vec![
                ("name", Json::string(name)),
                ("type", value.ty.json()),
                ("expression", executable),
                ("value", Json::Null),
            ]));
            env.insert(name.to_owned(), value.with_port(name, port));
            continue;
        }
        let role = ungroup(child(entry, "type"));
        need(
            tag(role) == "call" && tag(child(role, "callee")) == "name",
            role,
            "OUTPUT_ROLE",
            "scientific outputs require an explicit role bound to a formal target",
        )?;
        let role_name = text(child(role, "callee"), "name");
        need(
            matches!(
                role_name,
                "Estimate" | "StandardError" | "ConfidenceSet" | "PValue" | "TestDecision"
            ),
            role,
            "OUTPUT_ROLE_PROFILE",
            "the output role is outside the registered native scientific scope",
        )?;
        let role_args = arguments(role, &["target"])?;
        need(
            array(role, "arguments")
                .iter()
                .all(|arg| matches!(child(arg, "name"), Json::Null)),
            role,
            "OUTPUT_ROLE",
            "role target arguments must be positional",
        )?;
        let target_name = text(ungroup(role_args[0]), "name");
        need(
            tag(ungroup(role_args[0])) == "name",
            role_args[0],
            "OUTPUT_TARGET",
            "a scientific output role must reference a declared formal target name, not a projection or target actual",
        )?;
        let target = target_formals.get(target_name).ok_or_else(|| {
            error(
                role,
                "OUTPUT_TARGET",
                "scientific output must bind an exact declared formal target",
            )
        })?;
        let mut lowered_expression = checked_expression;
        let mut interval_fit = None;
        let mut inference_contract = None;
        let mut level = Json::Null;
        let mut association = Json::Null;
        let mut associated_estimate = None;
        let kind = match role_name {
            "Estimate" => {
                need(
                    (value.ty.scalar_numeric() && target.ty.scalar_numeric())
                        || (value.ty == target.ty
                            && target.ty.shape == [2]
                            && target.ty.domain == "Real"
                            && projection.is_some_and(|p| p.kind == Projection::Coefficients)),
                    entry,
                    "ESTIMATE_CARRIER",
                    "estimate must match its scalar or ordered registered coefficient target",
                )?;
                if depends_on_fit {
                    let projection = projection.filter(|p| matches!(p.kind, Projection::Estimate | Projection::Coefficients))
                        .ok_or_else(|| error(entry, "FIT_ESTIMATE_ASSOCIATION",
                            "registered fitted estimate requires an exact fit coordinate projection"))?;
                    estimate_fit_projections.insert(name.to_owned(), projection);
                }
                estimate_ports
                    .entry(target_name.to_owned())
                    .or_default()
                    .push(name.to_owned());
                "estimate"
            }
            "StandardError" => {
                need(
                    (target.ty.scalar_numeric()
                        && value.ty.scalar_numeric()
                        && domain_implies(&value.ty.domain, "NonnegativeReal"))
                        || (target.ty.domain == "Real"
                            && target.ty.shape == [2]
                            && value.ty.domain == registered_fit::STANDARD_ERRORS_DOMAIN
                            && value.ty.shape == target.ty.shape),
                    entry,
                    "SE_CARRIER",
                    "a standard-error expression must have a statically nonnegative scalar carrier",
                )?;
                let prior = estimate_ports.get(target_name);
                need(
                    prior.is_some_and(|v| v.len() == 1)
                        && estimate_totals.get(target_name) == Some(&1),
                    entry,
                    "SE_ASSOCIATION",
                    "a standard error requires one unique preceding estimate for the same formal target",
                )?;
                let estimated = &prior.unwrap()[0];
                let estimate_fit = estimate_fit_projections.get(estimated);
                if depends_on_fit || estimate_fit.is_some() {
                    need(
                        projection.zip(estimate_fit).is_some_and(|(se, point)| {
                            se.fit == point.fit
                                && match (se.kind, point.kind) {
                                    (Projection::StandardError, Projection::Estimate) => {
                                        se.coordinate == point.coordinate
                                    }
                                    (Projection::ModelStandardErrors, Projection::Coefficients) => {
                                        true
                                    }
                                    _ => false,
                                }
                        }),
                        entry,
                        "FIT_SE_ASSOCIATION",
                        "statistical SE requires the same registered fit and coefficient coordinate as its associated estimate",
                    )?;
                }
                let estimated_port = &ports[estimated].0;
                association = Json::object(vec![
                    ("producer", Json::string(&estimated_port.producer)),
                    ("port", Json::string(&estimated_port.name)),
                ]);
                associated_estimate = Some(estimated_port.clone());
                "standard_error"
            }
            "PValue" | "TestDecision" => {
                let test = checked_test.ok_or_else(|| error(entry, "FIT_INFERENCE_PROFILE",
                    "nominal inference requires a source-authorized same-fit probability or decision"))?;
                need(
                    row_scope.is_some()
                        && target.ty == Type::scalar("Hypothesis")
                        && test.family() == guard.map(|case| case.required)
                        && ((role_name == "PValue"
                            && value.ty == Type::scalar("Probability")
                            && tag(ungroup(expression)) == "name")
                            || (role_name == "TestDecision"
                                && value.ty == Type::scalar("Boolean"))),
                    entry,
                    "OUTPUT_TARGET_ROLE",
                    "registered inference must bind the zero-slope hypothesis and its original applicable procedure",
                )?;
                let (full, restricted) = match test {
                    inference::TestSource::Wald(fit) | inference::TestSource::Student(fit) => {
                        (fit, Json::Null)
                    }
                    inference::TestSource::Likelihood(pair) => {
                        (pair.full, Json::string(pair.restricted))
                    }
                };
                inference_contract = Some(Json::object(vec![
                    ("procedure", Json::string(test.name())),
                    ("reference_distribution", Json::string(test.distribution())),
                    ("coordinate", Json::string("slope")),
                    ("null_value", Json::string("0/1")),
                    ("alpha", Json::string("1/20")),
                    ("family_applicable", Json::Bool(!inactive)),
                    ("full_fit", Json::string(full)),
                    ("restricted_fit", restricted),
                ]));
                if role_name == "PValue" {
                    "p_value"
                } else {
                    "test_decision"
                }
            }
            "ConfidenceSet" => {
                need(
                    target.ty.scalar_numeric(),
                    entry,
                    "CONFIDENCE_TARGET_CARRIER",
                    "the registered interval requires a scalar numeric parameter target",
                )?;
                need(
                    value.ty.domain == "Interval"
                        && target.ty.domain == "Real"
                        && tag(ungroup(expression)) == "call"
                        && text(child(ungroup(expression), "callee"), "name") == "interval",
                    entry,
                    "CONFIDENCE_CARRIER",
                    "a scalar Real target and direct closed interval constructor are required",
                )?;
                if depends_on_fit {
                    let (.., slope) = row_scope.ok_or_else(|| {
                        error(
                            entry,
                            "FIT_INFERENCE_PROFILE",
                            "fitted slope confidence requires the registered row source",
                        )
                    })?;
                    need(
                        target.definition_name.as_deref() == Some(slope),
                        entry,
                        "FIT_INFERENCE_PROFILE",
                        "confidence must target the exact declared slope",
                    )?;
                    let bounds = arguments(ungroup(expression), &["a", "b"])?;
                    let low = fitted_bound(
                        bounds[0],
                        "-",
                        &env,
                        &local_fit_projections,
                        &local_definitions,
                        builder,
                        scope,
                    )?;
                    let high = fitted_bound(
                        bounds[1],
                        "+",
                        &env,
                        &local_fit_projections,
                        &local_definitions,
                        builder,
                        scope,
                    )?;
                    need(
                        low == high
                            && fit_models.get(low.0).is_some_and(|&(model, family)| {
                                model == Model::Full
                                    && (low.1 == "wald"
                                        || family == Family::GaussianIdentity
                                        || guard.is_some_and(|case| case.required == 1 && inactive))
                            }),
                        entry,
                        "FIT_INFERENCE_PROFILE",
                        "both bounds require the same registered full fit and applicable reference family",
                    )?;
                    // The execution IR invokes the qualified combined numerical procedure
                    // from the exact admitted fit, with the original expression retained.
                    lowered_expression = Json::object(vec![
                        ("tag", Json::string("registered_fit_interval")),
                        ("fit", Json::string(low.0)),
                        ("procedure", Json::string(low.1)),
                        ("source_expression", payload(expression)),
                    ]);
                    level = Json::string("19/20");
                    interval_fit = Some(low.0);
                    if guard.is_some()
                        || target_formals
                            .values()
                            .any(|target| target.ty.domain == "Hypothesis")
                    {
                        inference_contract = Some(Json::object(vec![
                            ("procedure", Json::string(low.1)),
                            (
                                "reference_distribution",
                                Json::string(if low.1 == "student" {
                                    "same_fit_student"
                                } else {
                                    "standard_normal"
                                }),
                            ),
                            ("coordinate", Json::string("slope")),
                            ("level", Json::string("19/20")),
                            ("family_applicable", Json::Bool(!inactive)),
                            ("full_fit", Json::string(low.0)),
                        ]));
                    }
                }
                builder.obligation(
                    scope,
                    "CONFIDENCE_PROCEDURE_AND_NOMINAL_LEVEL",
                    "pending_qualification",
                    entry,
                )?;
                "confidence_set"
            }
            _ => unreachable!(),
        };
        let mut inputs = if inactive {
            vec![]
        } else {
            dependencies(&value, "internal")
        };
        if let Some(case) = guard {
            if !inputs.iter().any(|(name, _, _)| name == case.selector) {
                inputs.extend(dependencies(&env[case.selector], "internal"));
            }
            lowered_expression = case.expression(source_expression, lowered_expression);
        }
        if !inactive
            && let Some(fit) = interval_fit
            && !value.dependencies.contains_key(fit)
        {
            inputs.extend(dependencies(&env[fit], "internal"));
        }
        if !inactive && let Some(estimate) = associated_estimate {
            inputs.push(("@estimated_output".to_owned(), estimate, "internal"));
        }
        inputs.push((
            "@target_identity".to_owned(),
            target.port.clone(),
            "reference",
        ));
        let operation = if inactive {
            "conditional.not_applicable".to_owned()
        } else {
            format!("role.{role_name}")
        };
        let port = builder.node(
            &key("output", &[scope, name]),
            &operation,
            name,
            value.ty.graph(kind, Some(&target.identity)),
            inputs,
        )?;
        ports.insert(
            name.to_owned(),
            (port, role_name.to_owned(), target.identity.clone()),
        );
        let mut port_descriptor = vec![
            ("name", Json::string(name)),
            ("role", Json::string(role_name)),
            ("type", value.ty.json()),
            ("target", Json::string(&target.identity)),
            ("target_name", Json::string(&target.name)),
            ("formal_target", Json::string(target_name)),
            ("expression", lowered_expression),
            ("standard_error_for", association),
            ("nominal_level", level),
            (
                "qualification",
                Json::string("pending_scientific_role_qualification"),
            ),
            ("admitted", Json::Bool(false)),
            ("value", Json::Null),
        ];
        if let Some(contract) = inference_contract {
            port_descriptor.push(("inference_contract", contract));
        }
        port_descriptors.push(Json::object(port_descriptor));
    }
    need(
        !ports.is_empty(),
        definition,
        "METHOD_OUTPUT",
        "a checked scientific method requires at least one supported output",
    )?;
    Ok(MethodResult {
        descriptor: Json::object(vec![
            ("name", Json::string(text(invocation, "name"))),
            ("owner", Json::string(scope)),
            ("definition", Json::string(text(definition, "name"))),
            ("inputs", Json::Array(input_descriptors)),
            ("targets", target_descriptors),
            ("locals", Json::Array(locals)),
            ("ports", Json::Array(port_descriptors)),
            (
                "effect",
                Json::string("pure_expression_over_explicit_public_and_observed_inputs"),
            ),
            ("scientific_admission", Json::Bool(false)),
            ("dispatch_authorized", Json::Bool(false)),
        ]),
        ports,
    })
}

// A method shell accepts exactly the same identifier grammar without requiring
// the six study responsibility sections. The pinned lexer performs NFC.
fn normalized_selector(selector: &str) -> Result<String> {
    let source = format!("method {selector} {{}}\n");
    let inspection = crate::frontend::inspect(source.as_bytes()).map_err(|_| {
        error(
            &Json::Null,
            "STUDY_SELECTION",
            "--study must contain one SimLang identifier",
        )
    })?;
    let token = inspection.tokens.get(1).ok_or_else(|| {
        error(
            &Json::Null,
            "STUDY_SELECTION",
            "--study must contain one SimLang identifier",
        )
    })?;
    need(
        token.kind == "NAME"
            && token.span.byte_start == 7
            && token.span.byte_end == 7 + selector.len(),
        &Json::Null,
        "STUDY_SELECTION",
        "--study must contain one contiguous SimLang identifier",
    )?;
    Ok(token.value.clone())
}

/// Check one selected study and bind only source-authored requests for that
/// study. This result is a construction input to the independent plan verifier.
pub(crate) fn bind(
    ast: &Json,
    namespace: &str,
    revision: &str,
    selected: Option<&str>,
    targets_only: bool,
    source_digest: &str,
) -> Result<BindingResult> {
    let root = child(ast, "tree");
    need(
        tag(root) == "module",
        root,
        "SOURCE_MODULE",
        "one parsed source module is required",
    )?;
    let declarations = array(root, "declarations");
    let mut methods = BTreeMap::new();
    let mut studies = BTreeMap::new();
    for declaration in declarations {
        let name = text(declaration, "name");
        match tag(declaration) {
            "method_declaration" => need(
                methods.insert(name.to_owned(), declaration).is_none(),
                declaration,
                "DUPLICATE_METHOD",
                "module method definitions must have unique names",
            )?,
            "study_declaration" => need(
                studies.insert(name.to_owned(), declaration).is_none(),
                declaration,
                "DUPLICATE_STUDY",
                "module studies must have unique names",
            )?,
            "execute_declaration" | "report_declaration" => {}
            _ => {
                return Err(error(
                    declaration,
                    "SOURCE_PROFILE",
                    "this increment checks a single module containing method, study, execute and report declarations; imported modules and reusable generator declarations are deferred",
                ));
            }
        }
    }
    let selector = selected.map(normalized_selector).transpose()?;
    let study = if let Some(name) = selector.as_deref() {
        studies.get(name).copied().ok_or_else(|| {
            error(
                root,
                "STUDY_SELECTION",
                "the requested study is absent from this source module",
            )
        })?
    } else {
        need(
            studies.len() == 1,
            root,
            "STUDY_SELECTION",
            "exactly one study or an explicit --study selection is required",
        )?;
        *studies.values().next().unwrap()
    };
    let study_name = text(study, "name");
    let study_id = key("study", &[namespace, revision, study_name]);
    let mut sections = BTreeMap::new();
    let mut invocations = Vec::new();
    let mut shared_declaration = None;
    let mut invocation_names = BTreeSet::new();
    for entry in array(study, "body") {
        match tag(entry) {
            "aims" | "design" | "generate" | "targets" | "evaluate" | "replication" => {
                need(
                    sections.insert(tag(entry), entry).is_none(),
                    entry,
                    "DUPLICATE_RESPONSIBILITY",
                    "the selected study requires one block per supported scientific responsibility",
                )?;
            }
            "operation" => {
                let name = text(entry, "name");
                need(
                    shared_declaration.replace(entry).is_none()
                        && !matches!(name, "observed" | "context" | "targets")
                        && invocation_names.insert(name.to_owned()),
                    entry,
                    "SHARED_OPERATION_PROFILE",
                    "one shared operation with a distinct nonreserved name is supported",
                )?;
            }
            "method_reference" => {
                need(
                    invocation_names.insert(text(entry, "name").to_owned()),
                    entry,
                    "DUPLICATE_INVOCATION",
                    "method invocation names must be unique within the selected study",
                )?;
                invocations.push(entry);
            }
            _ => {
                return Err(error(
                    entry,
                    "STUDY_PROFILE",
                    "unsupported scientific responsibility in the selected study; no source section is silently ignored",
                ));
            }
        }
    }
    need(
        sections.len() == 6
            && [
                "aims",
                "design",
                "generate",
                "targets",
                "evaluate",
                "replication",
            ]
            .iter()
            .all(|name| sections.contains_key(name)),
        study,
        "STUDY_RESPONSIBILITIES",
        "a checked study requires A, D, G, T, M, E and R responsibilities",
    )?;
    need(
        !invocations.is_empty() && invocations.len() <= MAX_METHODS,
        study,
        "METHOD_LIMIT",
        "one through sixteen method invocations are supported",
    )?;
    let aims = sections["aims"];
    need(
        !array(aims, "body").is_empty() && array(aims, "body").iter().all(|x| tag(x) == "aim"),
        aims,
        "AIMS_PROFILE",
        "at least one explicit scientific aim is required",
    )?;
    let mut builder = Builder::default();
    builder.reserve(json_size_bound(root).saturating_mul(2))?;
    let factors = design(sections["design"], &mut builder)?;
    let rows = design_rows(&factors);
    let (_, replicates, replication_descriptor) = replication(sections["replication"])?;

    let generator = sections["generate"];
    let mut draws = Vec::new();
    let mut bindings = Vec::new();
    let mut observations = BTreeSet::new();
    for entry in array(generator, "body") {
        match tag(entry) {
            "draw" => draws.push(entry),
            "binding" if draws.is_empty() && observations.is_empty() => bindings.push(entry),
            "observe" => {
                for name in array(entry, "names") {
                    need(
                        observations.insert(name.as_str().unwrap_or("").to_owned()),
                        entry,
                        "DUPLICATE_OBSERVATION",
                        "observed projection names must be unique",
                    )?;
                }
            }
            _ => {
                return Err(error(
                    entry,
                    "GENERATOR_PROFILE",
                    "the checked generator profile supports one declared draw and explicit observe projections",
                ));
            }
        }
    }
    need(
        draws.len() == 1,
        generator,
        "GENERATOR_PROFILE",
        "one declared draw is required by this bounded planning profile",
    )?;
    let draw = draws[0];
    let draw_name = text(draw, "name");
    need(
        matches!(child(draw, "parents"), Json::Null),
        draw,
        "GENERATOR_PROFILE",
        "explicit dependent draw parents are outside the shared Normal profile",
    )?;
    let law = ungroup(child(draw, "law"));
    let law_name = text(child(law, "callee"), "name");
    need(
        tag(law) == "call" && tag(child(law, "callee")) == "name",
        law,
        "SAMPLER_PROFILE",
        "a direct registered generator law is required",
    )?;
    let scalar_family = crate::probability::Family::named(law_name);
    let (law_args, row_source) = if law_name == ordered_rows::LAW {
        (
            vec![],
            Some(balanced_row_source(
                law,
                draw,
                &bindings,
                &observations,
                &factors,
            )?),
        )
    } else {
        need(
            bindings.is_empty(),
            generator,
            "GENERATOR_PROFILE",
            "generator bindings are restricted to the ordered row profile",
        )?;
        need(
            observations.iter().all(|name| name == draw_name),
            generator,
            "OBSERVATION_SOURCE",
            "observe(...) must name the declared draw",
        )?;
        need(
            law_name == "Normal" || scalar_family.is_some(),
            law,
            "SAMPLER_PROFILE",
            "only registered scalar or ordered regression laws are planned",
        )?;
        need(
            !factors.iter().any(|factor| factor.name == law_name),
            law,
            "SHADOWED_OPERATION",
            "a design factor shadows the registered law constructor",
        )?;
        let formals = scalar_family.map_or(
            &["mean", "variance"][..],
            crate::probability::Family::parameters,
        );
        (arguments(law, formals)?, None)
    };

    let target_block = sections["targets"];
    let mut target_names = BTreeSet::new();
    need(
        !array(target_block, "body").is_empty(),
        target_block,
        "TARGET_PROFILE",
        "at least one explicit target is required",
    )?;
    for target in array(target_block, "body") {
        need(
            tag(target) == "target",
            target,
            "TARGET_PROFILE",
            "only explicit target declarations are supported",
        )?;
        need(
            target_names.insert(text(target, "name").to_owned()),
            target,
            "DUPLICATE_TARGET",
            "target names must be unique",
        )?;
    }
    let truth_sources = target_truth_sources(target_block);
    let evaluation_block = sections["evaluate"];
    let mut evaluation_names = BTreeSet::new();
    need(
        !array(evaluation_block, "body").is_empty(),
        evaluation_block,
        "EVALUATION_PROFILE",
        "at least one explicit evaluation is required",
    )?;
    for evaluation in array(evaluation_block, "body") {
        need(
            tag(evaluation) == "evaluation",
            evaluation,
            "EVALUATION_PROFILE",
            "only explicit scoped metric evaluations are supported",
        )?;
        need(
            evaluation_names.insert(text(evaluation, "name").to_owned()),
            evaluation,
            "DUPLICATE_EVALUATION",
            "evaluation names must be unique",
        )?;
    }

    let mut used_definitions = BTreeSet::new();
    let mut definitions = Vec::new();
    for invocation in &invocations {
        let call = ungroup(child(invocation, "expression"));
        let callee = if tag(call) == "name" {
            call
        } else {
            ungroup(child(call, "callee"))
        };
        need(
            (tag(call) == "call" || tag(call) == "name") && tag(callee) == "name",
            invocation,
            "METHOD_REFERENCE",
            "a direct source-authored method definition is required",
        )?;
        let name = text(callee, "name");
        let definition = methods.get(name).ok_or_else(|| {
            error(
                invocation,
                "METHOD_REFERENCE",
                format!("unknown source-declared method {name}"),
            )
        })?;
        if used_definitions.insert(name.to_owned()) {
            definitions.push(Json::object(vec![
                ("name", Json::string(name)),
                (
                    "identity",
                    Json::string(key("method_definition", &[namespace, revision, name])),
                ),
                (
                    "body",
                    Json::Array(array(definition, "body").iter().map(payload).collect()),
                ),
            ]));
        }
    }
    // Reserve source-derived descriptor copies before expansion. The graph and
    // obligation builders charge their additional payload independently.
    let mut scenario_descriptor_bytes = json_size_bound(study).saturating_mul(2);
    for invocation in &invocations {
        let call = ungroup(child(invocation, "expression"));
        let callee = if tag(call) == "name" {
            call
        } else {
            ungroup(child(call, "callee"))
        };
        scenario_descriptor_bytes = scenario_descriptor_bytes
            .saturating_add(json_size_bound(methods[text(callee, "name")]).saturating_mul(3));
    }
    let mut scenarios = Vec::new();
    let mut words_per_scenario = Vec::new();
    for (scenario_index, mut row) in rows.into_iter().enumerate() {
        builder.reserve(scenario_descriptor_bytes)?;
        let scenario_label = format!("scenario-{:06}", scenario_index + 1);
        let scenario_id = key("scenario", &[&study_id, &scenario_label]);
        let mut factor_descriptors = Vec::new();
        for factor in &factors {
            let value = row.get(&factor.name).unwrap().clone();
            let port = builder.node(
                &key("factor", &[&scenario_id, &factor.name]),
                "design_literal",
                "value",
                factor.ty.graph("ordinary", None),
                vec![],
            )?;
            factor_descriptors.push(Json::object(vec![
                ("name", Json::string(&factor.name)),
                ("type", factor.ty.json()),
                ("value", value.value_json()),
                ("public", Json::Bool(factor.public)),
                (
                    "truth_bearing",
                    Json::Bool(truth_sources.contains(&factor.name)),
                ),
            ]));
            row.insert(factor.name.clone(), value.with_port(&factor.name, port));
        }
        let BoundGenerator {
            descriptor: generator_descriptor,
            observed,
            observations: observed_descriptors,
            words,
        } = if let Some(row_source) = &row_source {
            bind_ordered_rows(row_source, draw, &row, &mut builder, &scenario_id)?
        } else {
            let (
                operation,
                domain,
                words_per_observation,
                mut generator_inputs,
                parameters,
                obligation,
            ) = if let Some(family) = scalar_family {
                let (values, dependencies) =
                    scalar_law_parameters(&law_args, &row, &mut builder, &scenario_id)?;
                let mut parameters = family
                    .parameters()
                    .iter()
                    .zip(&values)
                    .map(|(name, value)| (*name, Json::string(value.canonical())))
                    .collect::<Vec<_>>();
                let admitted =
                    crate::probability::ScalarLaw::new(family, values).map_err(|code| {
                        error(
                            law,
                            code,
                            "parameter lies outside the registered exact or represented law domain",
                        )
                    })?;
                parameters.extend([
                    ("represented_parameter", admitted.represented_json()),
                    ("sampler_profile", Json::string(admitted.contract())),
                ]);
                (
                    family.operation(),
                    family.result_domain(),
                    admitted.words_per_observation(),
                    dependencies,
                    parameters,
                    "REGISTERED_SCALAR_SAMPLER",
                )
            } else {
                let mean = infer(law_args[0], &row, &mut builder, &scenario_id)?;
                let variance = infer(law_args[1], &row, &mut builder, &scenario_id)?;
                requirement(
                    &mut builder,
                    &scenario_id,
                    "NORMAL_MEAN",
                    "Real",
                    &mean,
                    law,
                )?;
                requirement(
                    &mut builder,
                    &scenario_id,
                    "NORMAL_VARIANCE",
                    "PositiveReal",
                    &variance,
                    law,
                )?;
                need(
                    mean.exact.is_some() && variance.exact.is_some(),
                    law,
                    "GENERATOR_PREMISE",
                    "Normal parameters require resolved exact deterministic design premises",
                )?;
                (
                    "Normal.sample",
                    "Real",
                    2,
                    combine(&mean, &variance),
                    vec![
                        ("mean", mean.value_json()),
                        ("variance", variance.value_json()),
                    ],
                    "NORMAL_NUMERICAL_SAMPLER",
                )
            };
            let explicit_count = !matches!(child(draw, "count"), Json::Null);
            let count = if explicit_count {
                let value = infer(child(draw, "count"), &row, &mut builder, &scenario_id)?;
                let count = value
                    .exact
                    .as_ref()
                    .and_then(Exact::to_u64)
                    .ok_or_else(|| {
                        error(
                            child(draw, "count"),
                            "DRAW_COUNT",
                            "draw count must be a resolved exact nonnegative integer",
                        )
                    })?;
                generator_inputs.extend(value.dependencies);
                count
            } else {
                1
            };
            need(
                count <= MAX_DRAW_COUNT,
                draw,
                "DRAW_COUNT_LIMIT",
                "Normal draw count exceeds 4096",
            )?;
            if scalar_family.is_some() {
                need(
                    explicit_count && count > 0,
                    draw,
                    "LAW_RESULT_SHAPE",
                    "this registered scalar-law generator requires an explicit positive sample extent",
                )?;
            }
            let draw_type = Type {
                domain: domain.to_owned(),
                shape: if explicit_count {
                    vec![count as usize]
                } else {
                    vec![]
                },
            };
            let draw_id = key("draw", &[&scenario_id, draw_name]);
            let raw_port = builder.node(
                &draw_id,
                operation,
                draw_name,
                draw_type.graph("ordinary", None),
                generator_inputs
                    .iter()
                    .map(|(name, port)| (name.clone(), port.clone(), "internal"))
                    .collect(),
            )?;
            builder.obligation(
                &scenario_id,
                obligation,
                "pending_native_realization_qualification",
                law,
            )?;
            let mut observed = BTreeMap::new();
            let mut observed_descriptors = Vec::new();
            if observations.contains(draw_name) {
                let projection = builder.node(
                    &key("observed", &[&scenario_id, draw_name]),
                    "observe_projection",
                    draw_name,
                    draw_type.graph("ordinary", None),
                    vec![("draw".to_owned(), raw_port.clone(), "internal")],
                )?;
                observed_descriptors.push(Json::object(vec![
                    ("name", Json::string(draw_name)),
                    ("type", draw_type.json()),
                    ("producer", Json::string(&raw_port.producer)),
                    ("projection", Json::string(&projection.producer)),
                    ("raw_parameter_access", Json::Bool(false)),
                    ("realized", Json::Bool(false)),
                ]));
                observed.insert(
                    draw_name.to_owned(),
                    Value::typed(draw_type.clone()).with_port(draw_name, projection),
                );
            }
            let words = count
                .checked_mul(words_per_observation as u64)
                .ok_or_else(|| error(draw, "RNG_BUDGET", "primitive-word obligation overflow"))?;
            let mut fields = vec![
                ("name", Json::string(draw_name)),
                ("producer", Json::string(draw_id)),
                ("law", Json::string(law_name)),
                ("law_revision", Json::string("r1")),
            ];
            fields.extend(parameters);
            fields.extend([
                ("count", Json::number(count as usize)),
                ("type", draw_type.json()),
                ("words_per_unit", Json::string(words.to_string())),
                ("words_consumed", Json::number(0)),
                ("realization", Json::string("pending")),
            ]);
            let descriptor = Json::object(fields);
            BoundGenerator {
                descriptor,
                observed,
                observations: observed_descriptors,
                words,
            }
        };
        let mut targets = BTreeMap::new();
        let mut target_descriptors = Vec::new();
        for declaration in array(target_block, "body") {
            let name = text(declaration, "name");
            let ty = target_type(child(declaration, "type"), &mut builder, &scenario_id)?;
            let expression = child(declaration, "expression");
            let identity = if ty.scalar_numeric() {
                key(
                    "target",
                    &[namespace, revision, study_name, name, &scenario_id],
                )
            } else {
                key(
                    "target",
                    &[
                        namespace,
                        revision,
                        study_name,
                        name,
                        &scenario_id,
                        source_digest,
                    ],
                )
            };
            let (definition_value, inputs, contract) = if ty.scalar_numeric() {
                let value = infer(expression, &row, &mut builder, &scenario_id)?;
                need(
                    value.exact.is_some(),
                    declaration,
                    "TARGET_VALUE_PROFILE",
                    "target definition requires a resolved exact deterministic scalar premise",
                )?;
                match_type(&value, &ty, declaration)?;
                (value.value_json(), value.dependencies, None)
            } else {
                let source = row_source.as_ref().ok_or_else(|| error(
                    declaration, "TARGET_PROFILE",
                    "structured statistical targets require the registered regression generator",
                ))?;
                let model_name = text(source.model, "name");
                let intercept = text(source.intercept, "name");
                let slope = text(source.slope, "name");
                let mut inputs = row[model_name].dependencies.clone();
                let model = row[model_name].exact.as_ref().and_then(Exact::to_u64);
                let (family, link) = match model {
                    Some(1) => ("Gaussian", "identity"),
                    Some(2) => ("Poisson", "log"),
                    _ => {
                        return Err(error(
                            declaration,
                            "TARGET_MODEL_BINDING",
                            "unregistered regression model",
                        ));
                    }
                };
                let mut contract = vec![
                    ("family", Json::string(family)),
                    ("link", Json::string(link)),
                    ("model_factor", Json::string(model_name)),
                    (
                        "generator",
                        child(&generator_descriptor, "producer").clone(),
                    ),
                ];
                let expression = ungroup(expression);
                let value = if ty.domain == "Real" && ty.shape == [2] {
                    let call = ungroup(child(expression, "callee"));
                    need(
                        tag(expression) == "call"
                            && tag(call) == "name"
                            && text(call, "name") == "vector"
                            && !row.contains_key("vector"),
                        expression,
                        "TARGET_COORDINATES",
                        "registered coefficient target requires the vector constructor",
                    )?;
                    let argument = ungroup(arguments(expression, &["values"])?[0]);
                    let items = array(argument, "items");
                    need(
                        tag(argument) == "sequence"
                            && items.len() == 2
                            && [intercept, slope].iter().zip(items).all(|(name, item)| {
                                let item = ungroup(item);
                                tag(item) == "name" && text(item, "name") == *name
                            }),
                        expression,
                        "TARGET_COORDINATES",
                        "registered coefficient coordinates must be the generating intercept and slope in order",
                    )?;
                    inputs.extend(row[intercept].dependencies.clone());
                    inputs.extend(row[slope].dependencies.clone());
                    contract.push(("role", Json::string("regression_coefficients")));
                    contract.push((
                        "coordinates",
                        Json::Array(
                            [("intercept", intercept), ("slope", slope)]
                                .iter()
                                .map(|(coordinate, factor)| {
                                    Json::object(vec![
                                        ("coordinate", Json::string(*coordinate)),
                                        ("factor", Json::string(*factor)),
                                    ])
                                })
                                .collect(),
                        ),
                    ));
                    Json::Array([row[intercept].value_json(), row[slope].value_json()].into())
                } else if ty.domain == "Hypothesis" {
                    let left = ungroup(child(expression, "left"));
                    let right = ungroup(child(expression, "right"));
                    need(
                        tag(expression) == "binary"
                            && text(expression, "operator") == "=="
                            && tag(left) == "name"
                            && text(left, "name") == slope
                            && tag(right) == "number"
                            && literal(right)?
                                .exact
                                .is_some_and(|number| number.numerator() == 0),
                        expression,
                        "HYPOTHESIS_PROFILE",
                        "registered hypothesis must be exact equality of the generating slope to zero",
                    )?;
                    let linked: Vec<_> = targets
                        .values()
                        .filter(|target: &&Target| {
                            target.ty == Type::scalar("Real")
                                && target.definition_name.as_deref() == Some(slope)
                        })
                        .collect();
                    need(
                        linked.len() == 1,
                        declaration,
                        "HYPOTHESIS_TARGET",
                        "registered null hypothesis requires a unique preceding scalar slope target",
                    )?;
                    inputs.extend(row[slope].dependencies.clone());
                    contract.extend([
                        ("role", Json::string("regression_slope_null")),
                        ("coordinate", Json::string("slope")),
                        ("parameter_target", Json::string(&linked[0].identity)),
                        ("null_value", Json::string("0/1")),
                    ]);
                    Json::Bool(
                        row[slope]
                            .exact
                            .as_ref()
                            .is_some_and(|value| value.numerator() == 0),
                    )
                } else {
                    return Err(error(
                        declaration,
                        "TARGET_PROFILE",
                        "registered structured targets are Real(2) coefficients and the slope null hypothesis",
                    ));
                };
                (value, inputs, Some(Json::object(contract)))
            };
            let port = builder.node(
                &key("target", &[&scenario_id, name]),
                "target_definition",
                "identity",
                ty.graph("target", Some(&identity)),
                inputs
                    .iter()
                    .map(|(name, port)| (name.clone(), port.clone(), "reference"))
                    .collect(),
            )?;
            let hypothesis = match &definition_value {
                Json::Bool(truth) if ty.domain == "Hypothesis" => Some(*truth),
                _ => None,
            };
            let mut descriptor = vec![
                ("name", Json::string(name)),
                ("identity", Json::string(&identity)),
                ("type", ty.json()),
                ("definition", payload(expression)),
                ("definition_value", definition_value),
                (
                    "context",
                    Json::Array(inputs.keys().map(Json::string).collect()),
                ),
                ("truth_realized", Json::Bool(false)),
            ];
            if let Some(contract) = contract {
                descriptor.push(("statistical_contract", contract));
            }
            target_descriptors.push(Json::object(descriptor));
            targets.insert(
                name.to_owned(),
                Target {
                    name: name.to_owned(),
                    identity,
                    ty,
                    port,
                    hypothesis,
                    definition_name: {
                        let expression = ungroup(child(declaration, "expression"));
                        (tag(expression) == "name").then(|| text(expression, "name").to_owned())
                    },
                },
            );
        }
        let shared =
            bind_shared_operation(shared_declaration, &observed, &scenario_id, &mut builder)?;
        let mut method_results = BTreeMap::new();
        let mut method_descriptors = Vec::new();
        for invocation in &invocations {
            let call = ungroup(child(invocation, "expression"));
            let callee = if tag(call) == "name" {
                call
            } else {
                ungroup(child(call, "callee"))
            };
            let definition = methods[text(callee, "name")];
            let invocation_name = text(invocation, "name");
            let method_scope = key("method", &[&scenario_id, invocation_name]);
            let result = method(
                definition,
                invocation,
                &method_scope,
                &factors,
                &row,
                &observed,
                &shared,
                &targets,
                &truth_sources,
                row_source.as_ref().map(|source| {
                    (
                        source.predictors,
                        draw_name,
                        text(source.model, "name"),
                        text(source.slope, "name"),
                    )
                }),
                targets_only,
                &mut builder,
            )?;
            method_descriptors.push(result.descriptor.clone());
            method_results.insert(invocation_name.to_owned(), result);
        }
        let coefficient_profile = !targets_only
            && array(evaluation_block, "body").iter().any(|declaration| {
                array(ungroup(child(declaration, "expression")), "arguments")
                    .first()
                    .is_some_and(|arg| {
                        ordered_coefficient_operand(child(arg, "expression"), &method_results)
                    })
            });
        let declarations = array(evaluation_block, "body");
        let inference_profile = !targets_only
            && !coefficient_profile
            && inference_reports::detects(declarations, &method_results);
        let (evaluations, coefficient_reports, inference_reports) = if inference_profile {
            let source = row_source.as_ref().ok_or_else(|| {
                error(
                    evaluation_block,
                    "EVALUATION_INFERENCE",
                    "checked ordered regression generating profile required",
                )
            })?;
            let gaussian = row[text(source.model, "name")]
                .exact
                .as_ref()
                .and_then(Exact::to_u64)
                == Some(1);
            let (evaluations, reports) = inference_reports::bind(
                declarations,
                &method_results,
                &targets,
                &scenario_id,
                gaussian,
                &mut builder,
            )?;
            (evaluations, Vec::new(), reports)
        } else if coefficient_profile {
            let (evaluations, reports) = coefficient_evaluations(
                declarations,
                &method_results,
                &targets,
                &scenario_id,
                &mut builder,
            )?;
            (evaluations, reports, Vec::new())
        } else {
            let mut evaluations = Vec::new();
            for declaration in array(evaluation_block, "body")
                .iter()
                .filter(|_| !targets_only)
            {
                let name = text(declaration, "name");
                let call = ungroup(child(declaration, "expression"));
                need(
                    tag(call) == "call" && tag(child(call, "callee")) == "name",
                    call,
                    "EVALUATION_PROFILE",
                    "an explicit scoped metric call is required",
                )?;
                let operation = text(child(call, "callee"), "name");
                need(
                    matches!(operation, "bias" | "rmse" | "coverage"),
                    call,
                    "EVALUATION_PROFILE",
                    "this increment checks bias, rmse and coverage metric requests",
                )?;
                let args = array(call, "arguments");
                need(
                    args.len() == 2
                        && matches!(child(&args[0], "name"), Json::Null)
                        && text(&args[1], "name") == "uncertainty",
                    call,
                    "EVALUATION_ARGUMENT",
                    "a metric requires one explicit port and uncertainty = none",
                )?;
                let uncertainty = ungroup(child(&args[1], "expression"));
                need(
                    tag(uncertainty) == "name" && text(uncertainty, "name") == "none",
                    uncertainty,
                    "UNCERTAINTY_PROFILE",
                    "Monte Carlo uncertainty is outside this checked metric profile",
                )?;
                let field = ungroup(child(&args[0], "expression"));
                need(
                    tag(field) == "field" && tag(child(field, "object")) == "name",
                    field,
                    "EVALUATION_PORT",
                    "a metric operand must name an exact method invocation and output",
                )?;
                let producer_name = text(child(field, "object"), "name");
                let output_name = text(field, "name");
                let result = method_results.get(producer_name).ok_or_else(|| {
                    error(
                        field,
                        "EVALUATION_PORT",
                        "unknown method invocation in evaluation",
                    )
                })?;
                let (port, role, target_id) = result.ports.get(output_name).ok_or_else(|| {
                    error(
                        field,
                        "EVALUATION_PORT",
                        "unknown method output in evaluation",
                    )
                })?;
                need(
                    if operation == "coverage" {
                        role == "ConfidenceSet"
                    } else {
                        role == "Estimate"
                    },
                    field,
                    "EVALUATION_ROLE",
                    "the metric operand has the wrong scientific role",
                )?;
                let target = targets.values().find(|t| &t.identity == target_id).unwrap();
                let domain = match operation {
                    "rmse" => "NonnegativeReal",
                    "coverage" => "Probability",
                    _ => "Real",
                };
                let _ = builder.node(
                    &key("evaluation", &[&scenario_id, name]),
                    &format!("metric.{operation}"),
                    name,
                    Type::scalar(domain).graph("metric", Some(target_id)),
                    vec![
                        ("operand".to_owned(), port.clone(), "internal"),
                        ("reference".to_owned(), target.port.clone(), "reference"),
                    ],
                )?;
                builder.obligation(
                    &scenario_id,
                    "METRIC_ADMITTED_COMPLETE_COHORT",
                    "pending_realization_and_admission",
                    call,
                )?;
                evaluations.push(Json::object(vec![
                    ("name", Json::string(name)),
                    ("operation", Json::string(operation)),
                    ("producer", Json::string(producer_name)),
                    ("output", Json::string(output_name)),
                    ("producer_identity", Json::string(&port.producer)),
                    ("target", Json::string(target_id)),
                    ("target_name", Json::string(&target.name)),
                    ("uncertainty", Json::string("none")),
                    ("population", Json::string("eligible")),
                    (
                        "denominator_policy",
                        Json::string("complete_declared_eligible_cohort"),
                    ),
                    ("missing_operands", Json::string("withhold_point_estimate")),
                    ("value", Json::Null),
                    ("scientific_admission", Json::Bool(false)),
                ]));
            }
            (evaluations, Vec::new(), Vec::new())
        };
        words_per_scenario.push(words);
        let mut scenario = vec![
            ("name", Json::string(scenario_label)),
            ("identity", Json::string(scenario_id)),
            ("factors", Json::Array(factor_descriptors)),
            ("generator", generator_descriptor),
            ("observed", Json::Array(observed_descriptors)),
            ("targets", Json::Array(target_descriptors)),
            ("methods", Json::Array(method_descriptors)),
            ("evaluations", Json::Array(evaluations)),
        ];
        if !shared.declarations.is_empty() {
            scenario.push(("shared_operations", Json::Array(shared.declarations)));
        }
        if !coefficient_reports.is_empty() {
            scenario.push(("coefficient_reports", Json::Array(coefficient_reports)));
        }
        if !inference_reports.is_empty() {
            scenario.push(("inference_reports", Json::Array(inference_reports)));
        }
        scenarios.push(Json::object(scenario));
    }
    let study_names = studies.keys().cloned().collect();
    let (execution, reporting) =
        requests(declarations, &study_names, study_name, &evaluation_names)?;
    let scenario_count = scenarios.len();
    let roles = Json::object(vec![
        (
            "A",
            Json::Array(array(aims, "body").iter().map(payload).collect()),
        ),
        ("D", Json::Array(vec![payload(sections["design"])])),
        ("G", Json::Array(vec![payload(generator)])),
        (
            "T",
            Json::Array(array(target_block, "body").iter().map(payload).collect()),
        ),
        (
            "M",
            Json::Array(
                array(study, "body")
                    .iter()
                    .filter(|entry| matches!(tag(entry), "method_reference" | "operation"))
                    .map(payload)
                    .collect(),
            ),
        ),
        (
            "E",
            Json::Array(
                array(evaluation_block, "body")
                    .iter()
                    .map(payload)
                    .collect(),
            ),
        ),
        ("R", Json::Array(vec![replication_descriptor.clone()])),
    ]);
    Ok(BindingResult {
        scientific: Json::object(vec![
            ("schema", Json::string("SimLang-Native-CheckedStudy-v0.1")),
            (
                "profile",
                Json::string(if row_source.is_some() {
                    "M1-balanced-ordered-regression-prospective-v1"
                } else if scalar_family.is_some() {
                    "M1-registered-scalar-probability-prospective-v1"
                } else {
                    "M1-scalar-shared-Normal-prospective-v1"
                }),
            ),
            ("namespace", Json::string(namespace)),
            ("revision", Json::string(revision)),
            ("study", Json::string(study_name)),
            ("study_identity", Json::string(study_id)),
            ("roles", roles),
            ("definitions", Json::Array(definitions)),
            ("replication", replication_descriptor),
            ("scenarios", Json::Array(scenarios)),
            (
                "graph",
                Json::object(vec![
                    ("scope", Json::string("per_scenario_task_templates")),
                    ("replicate_index_first", Json::string("1")),
                    ("replicate_index_last", Json::string(replicates.to_string())),
                    (
                        "task_identity_components",
                        Json::Array(
                            [
                                "scientific_plan_id",
                                "scenario",
                                "replicate",
                                "logical_node",
                            ]
                            .iter()
                            .map(Json::string)
                            .collect(),
                        ),
                    ),
                    ("runtime_tasks_instantiated", Json::Bool(false)),
                    ("nodes", Json::Array(builder.nodes)),
                    ("grants", Json::Array(builder.grants)),
                ]),
            ),
            ("obligations", Json::Array(builder.obligations)),
            (
                "type_scope",
                Json::string("selected_source_study_and_its_referenced_definitions"),
            ),
            (
                "scientific_role_status",
                Json::string("typed_candidates_pending_qualification_and_admission"),
            ),
            ("scientific_admission", Json::Bool(false)),
            ("runtime_ready", Json::Bool(false)),
            ("dispatch_authorized", Json::Bool(false)),
            ("values_realized", Json::Bool(false)),
        ]),
        execution,
        reporting,
        selected_study: study_name.to_owned(),
        scenario_count,
        replicates,
        words_per_scenario,
        method_count: invocations.len(),
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    const SAMPLE: &str = include_str!("../../../examples/SampleMeanDemo.sl");
    const NORMAL: &str =
        include_str!("../../../../SimLang/inst/examples/m1/NormalLocationAndVariance.siml");

    fn checked(source: &str) -> Result<BindingResult> {
        let inspection = crate::frontend::inspect(source.as_bytes())?;
        bind(
            inspection.ast(),
            "qualification",
            "r1",
            None,
            false,
            &crate::identity::sha256_hex(source.as_bytes()),
        )
    }

    fn refuses(source: String, code: &str) {
        let diagnostic = checked(&source).expect_err("mutated scientific source must be refused");
        assert_eq!(diagnostic.code, code, "{diagnostic}");
    }

    #[test]
    fn source_authored_sample_plan_preserves_typed_bindings_without_values() {
        let document = checked(SAMPLE).unwrap();
        assert_eq!(document.scenario_count, 1);
        assert_eq!(document.method_count, 1);
        assert_eq!(document.replicates, 4);
        assert_eq!(document.words_per_scenario, vec![8]);
        let scenario = &array(&document.scientific, "scenarios")[0];
        let method = &array(scenario, "methods")[0];
        assert_eq!(text(method, "definition"), "SampleMean");
        let x = array(method, "inputs")
            .iter()
            .find(|x| text(x, "name") == "X")
            .unwrap();
        assert_eq!(text(child(x, "source"), "form"), "observed");
        assert_eq!(array(child(x, "expected"), "shape"), &[Json::number(4)]);
        let output = &array(method, "ports")[0];
        assert_eq!(text(output, "role"), "Estimate");
        assert_eq!(child(output, "admitted"), &Json::Bool(false));
        assert_eq!(child(output, "value"), &Json::Null);
        assert_eq!(
            child(&document.scientific, "dispatch_authorized"),
            &Json::Bool(false)
        );
        assert_eq!(
            child(&document.execution, "store_opened"),
            &Json::Bool(false)
        );
    }

    #[test]
    fn frozen_normal_fixture_checks_shared_producer_and_pending_procedure() {
        let document = checked(NORMAL).unwrap();
        assert_eq!((document.scenario_count, document.method_count), (2, 2));
        assert_eq!(document.words_per_scenario, vec![8, 16]);
        let graph = child(&document.scientific, "graph");
        assert_eq!(text(graph, "scope"), "per_scenario_task_templates");
        assert_eq!(text(graph, "replicate_index_last"), "4");
        assert_eq!(
            child(graph, "runtime_tasks_instantiated"),
            &Json::Bool(false)
        );
        for scenario in array(&document.scientific, "scenarios") {
            let methods = array(scenario, "methods");
            let sources: Vec<_> = methods
                .iter()
                .map(|method| {
                    let x = array(method, "inputs")
                        .iter()
                        .find(|x| text(x, "name") == "X")
                        .unwrap();
                    child(x, "source_identity")
                })
                .collect();
            assert_eq!(
                sources[0], sources[1],
                "both methods must retain the one authorized observed producer"
            );
            let interval = array(&methods[0], "ports")
                .iter()
                .find(|x| text(x, "role") == "ConfidenceSet")
                .unwrap();
            assert_eq!(child(interval, "nominal_level"), &Json::Null);
            assert_eq!(child(interval, "admitted"), &Json::Bool(false));
            for method in methods {
                for port in array(method, "ports")
                    .iter()
                    .filter(|p| text(p, "role") == "StandardError")
                {
                    let association = child(port, "standard_error_for");
                    let producer = array(graph, "nodes")
                        .iter()
                        .find(|node| text(node, "id") == text(association, "producer"))
                        .unwrap();
                    assert_eq!(text(producer, "operation"), "role.Estimate");
                    assert!(
                        array(producer, "outputs")
                            .iter()
                            .any(|output| text(output, "name") == text(association, "port"))
                    );
                    let se_id = key("output", &[text(method, "owner"), text(port, "name")]);
                    let se = array(graph, "nodes")
                        .iter()
                        .find(|node| text(node, "id") == se_id)
                        .unwrap();
                    assert!(array(se, "inputs").iter().any(|input| text(input, "name")
                        == "@estimated_output"
                        && text(input, "producer") == text(association, "producer")
                        && text(input, "port") == text(association, "port")
                        && text(input, "required_grant") == "internal"));
                }
            }
        }
        assert!(
            array(&document.scientific, "obligations")
                .iter()
                .any(
                    |x| text(x, "code") == "CONFIDENCE_PROCEDURE_AND_NOMINAL_LEVEL"
                        && text(x, "status") == "pending_qualification"
                )
        );
    }

    #[test]
    fn generic_definition_formal_local_port_and_target_names_are_checked() {
        let renamed = SAMPLE
            .replace("SampleMean", "IndependentAverage")
            .replace("input n :", "input count :")
            .replace("ℝ(n)", "ℝ(count)")
            .replace("n = context.n", "count = context.n")
            .replace("m = mean(X)", "centre_value = mean(X)")
            .replace("= m\n", "= centre_value\n")
            .replace("estimate", "centre")
            .replace("location", "position")
            .replace("target T :", "target Parameter :")
            .replace("Estimate(T)", "Estimate(Parameter)")
            .replace("T = targets", "Parameter = targets");
        let document = checked(&renamed).unwrap();
        assert_eq!(document.selected_study, "IndependentAverageDemo");
        let method = &array(&array(&document.scientific, "scenarios")[0], "methods")[0];
        assert_eq!(text(method, "definition"), "IndependentAverage");
        assert_eq!(text(&array(method, "ports")[0], "name"), "centre");
        checked(
            &SAMPLE
                .replace("output estimate :", "output m :")
                .replace("Average.estimate", "Average.m"),
        )
        .unwrap();
    }

    #[test]
    fn context_and_observed_information_boundaries_are_enforced() {
        refuses(SAMPLE.replace("public(n)", ""), "PRIVATE_CONTEXT");
        refuses(
            SAMPLE.replace("observed.X", "observed.Unknown"),
            "UNOBSERVED_SOURCE",
        );
        refuses(SAMPLE.replace("observe(X)", ""), "UNOBSERVED_SOURCE");
        refuses(
            SAMPLE
                .replace("public(n)", "public(n, mu)")
                .replace("X = observed.X", "X = context.mu"),
            "TRUTH_ACCESS",
        );
        refuses(
            SAMPLE.replace("mean(X)", "mean(observed.X)"),
            "AMBIENT_SOURCE",
        );
    }

    #[test]
    fn dependent_shapes_and_nominal_targets_are_checked() {
        refuses(SAMPLE.replace("ℝ(n)", "ℝ(n + 1)"), "INPUT_SHAPE");
        refuses(SAMPLE.replace("ℝ(n)", "ℝ(ambient)"), "UNBOUND_NAME");
        refuses(SAMPLE.replace("mean(X)", "mean(X) + T"), "TARGET_VALUE");
        refuses(
            SAMPLE.replace("targets.location", "targets.missing"),
            "TARGET_BINDING",
        );
        refuses(
            SAMPLE.replace("X = observed.X", "X = targets.location"),
            "TARGET_VALUE",
        );
        for invalid in ["unknown.T", "targets.T"] {
            refuses(
                SAMPLE.replace("Estimate(T)", &format!("Estimate({invalid})")),
                "OUTPUT_TARGET",
            );
            refuses(
                NORMAL.replace("StandardError(T)", &format!("StandardError({invalid})")),
                "OUTPUT_TARGET",
            );
            refuses(
                NORMAL.replace("ConfidenceSet(T)", &format!("ConfidenceSet({invalid})")),
                "OUTPUT_TARGET",
            );
        }
        checked(&SAMPLE.replace("Estimate(T)", "Estimate((T))")).unwrap();
    }

    #[test]
    fn equal_target_values_do_not_merge_target_identities() {
        let source = SAMPLE.replace("location : ℝ = mu", "location : ℝ = mu\n        elsewhere : ℝ = mu")
            .replace("    evaluate {", "    method Second = SampleMean(n = context.n, X = observed.X, T = targets.elsewhere)\n\n    evaluate {");
        let document = checked(&source).unwrap();
        let methods = array(&array(&document.scientific, "scenarios")[0], "methods");
        let first = text(&array(&methods[0], "ports")[0], "target");
        let second = text(&array(&methods[1], "ports")[0], "target");
        assert_ne!(first, second);
        let sources: Vec<_> = methods
            .iter()
            .map(|method| {
                child(
                    array(method, "inputs")
                        .iter()
                        .find(|x| text(x, "name") == "X")
                        .unwrap(),
                    "source_identity",
                )
            })
            .collect();
        assert_eq!(sources[0], sources[1]);
    }

    #[test]
    fn scientific_role_and_operation_refusals_are_explicit() {
        refuses(
            SAMPLE.replace("bias(Average.estimate", "coverage(Average.estimate"),
            "EVALUATION_ROLE",
        );
        refuses(SAMPLE.replace("mean(X)", "median(X)"), "OPERATION_PROFILE");
        refuses(
            SAMPLE.replace("Normal(mu, v)", "Uniform(mu, v)"),
            "SAMPLER_PROFILE",
        );
        refuses(
            SAMPLE.replace("uncertainty = none", "uncertainty = normal"),
            "UNCERTAINTY_PROFILE",
        );
        refuses(SAMPLE.replace("v : ℝ₊ = 1", "v : ℝ₊ = 0"), "INPUT_DOMAIN");
        refuses(SAMPLE.replace("n : ℕ₊ = 4", "n : ℕ₊ = 0"), "INPUT_DOMAIN");
    }

    #[test]
    fn scoped_values_shadow_registered_calls_without_reserving_their_names() {
        refuses(
            SAMPLE.replace("m = mean(X)", "mean = 3\n    m = mean(X)"),
            "SHADOWED_OPERATION",
        );
        let formal = SAMPLE
            .replace("target T : ℝ", "input mean : ℝ\n    target T : ℝ")
            .replace(
                "T = targets.location",
                "mean = 3,\n        T = targets.location",
            );
        refuses(formal.clone(), "SHADOWED_OPERATION");
        refuses(
            SAMPLE.replace("public(n)", "Normal : ℝ = 3\n        public(n)"),
            "SHADOWED_OPERATION",
        );
        checked(&SAMPLE.replace("m = mean(X)", "mean = 3\n    m = mean + 1")).unwrap();
        checked(&formal.replace("m = mean(X)", "m = mean + 1")).unwrap();
        // A design name is not a method-local mathematical binding unless the
        // invocation explicitly supplies it through an ordinary formal slot.
        checked(&SAMPLE.replace("public(n)", "mean : ℝ = 3\n        public(n)")).unwrap();
    }

    #[test]
    fn source_authored_standard_error_association_is_unique() {
        refuses(NORMAL.replace("output estimate : Estimate(T) = m\n    output standard_error : StandardError(T) = se", "output standard_error : StandardError(T) = se\n    output estimate : Estimate(T) = m"), "SE_ASSOCIATION");
        refuses(
            NORMAL.replace(
                "output standard_error : StandardError(T) = se",
                "output standard_error : StandardError(T) = -1",
            ),
            "SE_CARRIER",
        );
    }

    #[test]
    fn exact_large_integer_premises_never_round_through_binary64() {
        let document = checked(&SAMPLE.replace("mu : ℝ = 0", "mu : ℝ = 9007199254740993")).unwrap();
        let scenario = &array(&document.scientific, "scenarios")[0];
        assert_eq!(
            text(child(scenario, "generator"), "mean"),
            "9007199254740993/1"
        );
        assert_eq!(
            text(&array(scenario, "targets")[0], "definition_value"),
            "9007199254740993/1"
        );
    }

    #[test]
    fn adopted_seed_profile_is_checked_without_randomization() {
        for seed in ["0", "2147483647"] {
            let document =
                checked(&SAMPLE.replace("seed = 2026", &format!("seed = {seed}"))).unwrap();
            assert_eq!(
                text(child(&document.scientific, "replication"), "seed"),
                format!("{seed}/1")
            );
            assert!(
                array(&document.scientific, "scenarios")
                    .iter()
                    .all(
                        |scenario| child(child(scenario, "generator"), "words_consumed")
                            == &Json::number(0)
                    )
            );
        }
        for seed in ["2147483648", "1.5", "-1"] {
            let error =
                checked(&SAMPLE.replace("seed = 2026", &format!("seed = {seed}"))).unwrap_err();
            assert_eq!((error.stage, error.code), ("capability", "SEED_PROFILE"));
        }
    }

    #[test]
    fn signed_literal_actual_retains_frozen_unary_carrier_and_exact_value() {
        let source = SAMPLE
            .replace("target T : ℝ", "input offset : ℝ\n    target T : ℝ")
            .replace("m = mean(X)", "m = mean(X) + offset")
            .replace(
                "T = targets.location",
                "offset = -2,\n        T = targets.location",
            );
        let document = checked(&source).unwrap();
        let method = &array(&array(&document.scientific, "scenarios")[0], "methods")[0];
        let offset = array(method, "inputs")
            .iter()
            .find(|x| text(x, "name") == "offset")
            .unwrap();
        assert_eq!(text(child(offset, "actual_type"), "domain"), "Real");
        assert_eq!(text(offset, "actual_value"), "-2/1");
    }

    #[test]
    fn explicit_study_and_request_binding_do_not_guess() {
        let source = format!(
            "{SAMPLE}\n{}",
            SAMPLE
                .replace("SampleMeanDemo", "SecondStudy")
                .replace("method SampleMean {", "method OtherDefinition {")
        );
        let inspection = crate::frontend::inspect(source.as_bytes()).unwrap();
        assert_eq!(
            bind(inspection.ast(), "qualification", "r1", None, false, "test")
                .unwrap_err()
                .code,
            "STUDY_SELECTION"
        );
        let selected = bind(
            inspection.ast(),
            "qualification",
            "r1",
            Some("SecondStudy"),
            false,
            "test",
        )
        .unwrap();
        assert_eq!(text(&selected.execution, "study"), "SecondStudy");
        assert_eq!(text(&selected.reporting, "study"), "SecondStudy");
        refuses(
            SAMPLE.replace("report SampleMeanDemo", "report MissingStudy"),
            "REQUEST_STUDY",
        );
        refuses(
            SAMPLE.replacen(
                "store = \"results/sample-mean-demo\"",
                "store = \"results/different\"",
                1,
            ),
            "REQUEST_STORE_MISMATCH",
        );
        refuses(
            SAMPLE.replace("backend = serial", "backend = parallel"),
            "BACKEND_PROFILE",
        );
    }

    #[test]
    fn study_selector_uses_the_pinned_frontend_normalization() {
        let source = SAMPLE.replace("SampleMeanDemo", "Café");
        let inspection = crate::frontend::inspect(source.as_bytes()).unwrap();
        let result = bind(
            inspection.ast(),
            "qualification",
            "r1",
            Some("Cafe\u{0301}"),
            false,
            "test",
        )
        .unwrap();
        assert_eq!(result.selected_study, "Café");
        assert_eq!(
            bind(
                inspection.ast(),
                "qualification",
                "r1",
                Some("Café {} study Injected"),
                false,
                "test",
            )
            .unwrap_err()
            .code,
            "STUDY_SELECTION"
        );
        assert_eq!(
            bind(
                inspection.ast(),
                "qualification",
                "r1",
                Some(" Café"),
                false,
                "test"
            )
            .unwrap_err()
            .code,
            "STUDY_SELECTION"
        );
    }

    #[test]
    fn graph_and_descriptor_limits_stop_construction_before_growth() {
        let mut nodes = Builder {
            nodes: vec![Json::Null; MAX_NODES],
            ..Builder::default()
        };
        let error = nodes
            .node(
                "extra",
                "pure",
                "out",
                Type::scalar("Real").graph("ordinary", None),
                vec![],
            )
            .unwrap_err();
        assert_eq!((error.stage, error.code), ("capability", "PLAN_NODE_LIMIT"));
        assert_eq!(nodes.nodes.len(), MAX_NODES);

        let mut edges = Builder {
            grants: vec![Json::Null; MAX_EDGES],
            ..Builder::default()
        };
        let producer = Port {
            producer: "producer".into(),
            name: "out".into(),
            ty: Type::scalar("Real").graph("ordinary", None),
        };
        let error = edges
            .node(
                "consumer",
                "pure",
                "out",
                producer.ty.clone(),
                vec![("in".into(), producer, "internal")],
            )
            .unwrap_err();
        assert_eq!((error.stage, error.code), ("capability", "PLAN_EDGE_LIMIT"));
        assert!(edges.nodes.is_empty());
        assert_eq!(edges.grants.len(), MAX_EDGES);

        let mut bytes = Builder {
            construction_bytes: MAX_DESCRIPTOR_BYTES - 1,
            ..Builder::default()
        };
        let error = bytes
            .node(
                "node",
                "pure",
                "out",
                Type::scalar("Real").graph("ordinary", None),
                vec![],
            )
            .unwrap_err();
        assert_eq!(
            (error.stage, error.code),
            ("capability", "DESCRIPTOR_LIMIT")
        );
        assert!(bytes.nodes.is_empty() && bytes.grants.is_empty());
    }

    #[test]
    fn unsupported_scope_is_distinct_from_invalid_scientific_binding() {
        let unsupported = checked(&SAMPLE.replace("Normal(mu, v)", "Uniform(mu, v)")).unwrap_err();
        assert_eq!(
            (unsupported.stage, unsupported.code),
            ("capability", "SAMPLER_PROFILE")
        );
        let invalid = checked(&SAMPLE.replace("public(n)", "")).unwrap_err();
        assert_eq!(
            (invalid.stage, invalid.code),
            ("scientific_check", "PRIVATE_CONTEXT")
        );
    }
}
