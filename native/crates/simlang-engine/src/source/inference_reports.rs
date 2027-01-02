//! Original ordered slope-inference report requests. Physical contributions
//! are shared by all reductions that name the same authenticated output port.

use super::*;

#[derive(Clone)]
struct Cohort<'a> {
    target: &'a str,
    operation: &'a str,
    producers: Vec<&'a str>,
    materializations: Vec<&'a str>,
    eligible: bool,
    family_applicable: bool,
    hypothesis: Json,
}

pub(super) fn detects(declarations: &[Json], methods: &BTreeMap<String, MethodResult>) -> bool {
    declarations.iter().any(|entry| {
        let expr = ungroup(child(entry, "expression"));
        array(expr, "arguments")
            .iter()
            .all(|arg| child(arg, "name") == &Json::Null)
            && array(expr, "arguments").first().is_some_and(|arg| {
                let field = ungroup(child(arg, "expression"));
                let owner = ungroup(child(field, "object"));
                methods.get(text(owner, "name")).is_some_and(|method| {
                    array(&method.descriptor, "ports").iter().any(|port| {
                        text(port, "name") == text(field, "name")
                            && port.get("inference_contract").is_some()
                    })
                })
            })
    })
}

fn exact_declared_null(expression: &Json, target: &Target) -> Result<bool> {
    target.hypothesis.ok_or_else(|| {
        error(
            expression,
            "EVALUATION_HYPOTHESIS",
            "the exact declared zero-slope hypothesis is required for size or power",
        )
    })
}

pub(super) fn bind(
    declarations: &[Json],
    methods: &BTreeMap<String, MethodResult>,
    targets: &BTreeMap<String, Target>,
    scenario: &str,
    gaussian: bool,
    builder: &mut Builder,
) -> Result<(Vec<Json>, Vec<Json>)> {
    let mut physical = Vec::new();
    let mut requested = Vec::new();
    let mut by_port = BTreeMap::new();
    let mut by_request: BTreeMap<&str, Cohort<'_>> = BTreeMap::new();
    for declaration in declarations {
        let name = text(declaration, "name");
        let call = ungroup(child(declaration, "expression"));
        let callee = ungroup(child(call, "callee"));
        let operation = text(callee, "name");
        let args = array(call, "arguments");
        need(
            tag(call) == "call"
                && tag(callee) == "name"
                && args.len()
                    == if operation == "paired_difference" {
                        2
                    } else {
                        1
                    }
                && args.iter().all(|arg| child(arg, "name") == &Json::Null),
            call,
            "EVALUATION_ARGUMENT",
            "registered inferential metrics require positional operands",
        )?;
        let operand = ungroup(child(&args[0], "expression"));
        let dependency = |expr| {
            by_request
                .get(text(expr, "name"))
                .filter(|_| tag(expr) == "name")
                .ok_or_else(|| {
                    error(
                        expr,
                        "EVALUATION_DEPENDENCY",
                        "earlier inferential reduction required",
                    )
                })
        };
        let cohort = match operation {
            "coverage"
            | "mean_interval_length"
            | "rejection_rate"
            | "size"
            | "power"
            | "failure_rate" => {
                let owner = ungroup(child(operand, "object"));
                need(
                    tag(operand) == "field" && tag(owner) == "name",
                    operand,
                    "EVALUATION_PORT",
                    "exact source invocation and output required",
                )?;
                let owner_name = text(owner, "name");
                let output = text(operand, "name");
                let method = methods
                    .get(owner_name)
                    .ok_or_else(|| error(operand, "EVALUATION_PORT", "source method absent"))?;
                let (port, role, target_id) = method
                    .ports
                    .get(output)
                    .ok_or_else(|| error(operand, "EVALUATION_PORT", "source port absent"))?;
                need(
                    match operation {
                        "coverage" | "mean_interval_length" => role == "ConfidenceSet",
                        "failure_rate" => matches!(role.as_str(), "ConfidenceSet" | "TestDecision"),
                        _ => role == "TestDecision",
                    },
                    operand,
                    "EVALUATION_ROLE",
                    "wrong scientific role for this inferential metric",
                )?;
                let descriptor = array(&method.descriptor, "ports")
                    .iter()
                    .find(|spec| text(spec, "name") == output)
                    .expect("checked output descriptor");
                let contract = descriptor.get("inference_contract").ok_or_else(|| {
                    error(
                        operand,
                        "EVALUATION_INFERENCE",
                        "source-authorized fit inference is required",
                    )
                })?;
                let target = targets
                    .values()
                    .find(|t| &t.identity == target_id)
                    .expect("checked target");
                let active = child(contract, "family_applicable") == &Json::Bool(true);
                let hypothesis = if active && matches!(operation, "size" | "power") {
                    Some(exact_declared_null(call, target)?)
                } else {
                    None
                };
                let eligible =
                    active && hypothesis.is_none_or(|truth| truth == (operation == "size"));
                // Preserve active evidence even for size/power strata that are ineligible.
                let selection = if !active {
                    None
                } else if let Some(selected) = by_port.get(&port.producer) {
                    Some(*selected)
                } else {
                    let physical_op = if role == "ConfidenceSet" {
                        "inference_interval"
                    } else {
                        "inference_decision"
                    };
                    builder.node(
                        &key("evaluation", &[scenario, name]),
                        &format!("metric.{physical_op}"),
                        name,
                        Type {
                            domain: "Real".to_owned(),
                            shape: if role == "ConfidenceSet" {
                                vec![2]
                            } else {
                                vec![]
                            },
                        }
                        .graph("metric", Some(target_id)),
                        vec![
                            ("operand".to_owned(), port.clone(), "internal"),
                            ("reference".to_owned(), target.port.clone(), "reference"),
                        ],
                    )?;
                    physical.push(Json::object(vec![
                        ("name", Json::string(name)),
                        ("operation", Json::string(physical_op)),
                        ("producer", Json::string(owner_name)),
                        ("output", Json::string(output)),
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
                    Some(name)
                };
                Cohort {
                    target: target_id,
                    operation,
                    producers: vec![&port.producer],
                    materializations: selection.into_iter().collect(),
                    eligible,
                    family_applicable: active,
                    hypothesis: hypothesis.map_or(Json::Null, Json::Bool),
                }
            }
            "paired_difference" => {
                let left = dependency(operand)?;
                let right = dependency(ungroup(child(&args[1], "expression")))?;
                need(
                    left.target == right.target
                        && left.operation == right.operation
                        && matches!(
                            left.operation,
                            "coverage" | "mean_interval_length" | "rejection_rate"
                        )
                        && left.producers != right.producers,
                    call,
                    "EVALUATION_PAIRED_COHORT",
                    "paired inference requires distinct compatible procedures and the same nominal target",
                )?;
                Cohort {
                    target: left.target,
                    operation: left.operation,
                    producers: left
                        .producers
                        .iter()
                        .chain(&right.producers)
                        .copied()
                        .collect(),
                    materializations: left
                        .materializations
                        .iter()
                        .chain(&right.materializations)
                        .copied()
                        .collect(),
                    eligible: left.eligible && right.eligible,
                    family_applicable: left.family_applicable && right.family_applicable,
                    hypothesis: Json::Null,
                }
            }
            "mcse" => dependency(operand)?.clone(),
            _ => {
                return Err(error(
                    call,
                    "EVALUATION_PROFILE",
                    "unregistered inferential reduction",
                ));
            }
        };
        let is_paired = cohort.producers.len() == 2;
        requested.push(Json::object(vec![
            ("name", Json::string(name)),
            ("operation", Json::string(operation)),
            ("base_operation", Json::string(cohort.operation)),
            (
                "point_request",
                Json::string(if operation == "mcse" {
                    text(operand, "name")
                } else {
                    name
                }),
            ),
            ("target", Json::string(cohort.target)),
            ("eligible", Json::Bool(cohort.eligible)),
            ("family_applicable", Json::Bool(cohort.family_applicable)),
            ("gaussian", Json::Bool(gaussian)),
            ("paired", Json::Bool(is_paired)),
            ("hypothesis_truth", cohort.hypothesis.clone()),
            (
                "producers",
                Json::Array(cohort.producers.iter().map(Json::string).collect()),
            ),
            (
                "materializations",
                Json::Array(cohort.materializations.iter().map(Json::string).collect()),
            ),
            ("source_expression", payload(call)),
        ]));
        if operation != "mcse" {
            by_request.insert(name, cohort);
        }
    }
    Ok((physical, requested))
}
