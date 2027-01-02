//! Fixed-i.i.d. reductions over the same admitted output commitments used by
//! the serial evaluator. Family and hypothesis eligibility come from checking.

use super::*;

pub(super) const MAX_CELLS: usize = 8 * 44;

fn scalar_contribution(base: &str, result: &Numeric) -> Result<Option<f64>> {
    let value = match result {
        Ok(_) if base == "failure_rate" => return Ok(Some(0.0)),
        Err(("FIT_NO_FINITE_POISSON_MLE", _)) if base == "failure_rate" => return Ok(Some(1.0)),
        Ok(value) => value,
        Err(_) => return Ok(None),
    };
    let observed = match (base, value) {
        ("coverage", Value::Vector(row)) if row.len() == 2 => row[0],
        ("mean_interval_length", Value::Vector(row)) if row.len() == 2 => row[1],
        ("rejection_rate" | "size" | "power", Value::Rounded(value))
            if *value == 0.0 || *value == 1.0 =>
        {
            *value
        }
        _ => {
            return Err(EvaluationError::new(
                "EVALUATION_INFERENCE_CARRIER",
                "admitted inference contribution has the wrong represented carrier",
            ));
        }
    };
    Ok(Some(observed))
}

pub(super) fn contribution(operation: &str, value: &Value, truth: &Value) -> Numeric {
    match (operation, value, truth) {
        ("inference_interval", Value::Interval(lo, hi), Value::Exact(_)) => {
            let slope = as_scalar(truth);
            let member = u8::from(*lo <= slope && slope <= *hi) as f64;
            let length = as_scalar(&scalar(hi - lo)?);
            Ok(Value::Vector(vec![member, length]))
        }
        ("inference_decision", Value::Boolean(reject), Value::Boolean(_)) => {
            scalar(u8::from(*reject) as f64)
        }
        _ => Err((
            "EVALUATION_INFERENCE_CARRIER",
            "authenticated inference output and target required".to_owned(),
        )),
    }
}

fn truth_flag(definition: &Json, field_name: &str) -> Result<bool> {
    match field(definition, field_name)? {
        Json::Bool(value) => Ok(*value),
        _ => Err(EvaluationError::new(
            "EVALUATION_INFERENCE_ELIGIBILITY",
            "checked eligibility flag required",
        )),
    }
}

pub(super) fn cells(study: &EvaluationStudy) -> Result<Vec<Json>> {
    let mut cohorts: BTreeMap<(&str, &str), Vec<usize>> = BTreeMap::new();
    let mut scenario_counts: BTreeMap<&str, BTreeSet<usize>> = BTreeMap::new();
    for (index, task) in study.plan.tasks.iter().enumerate() {
        cohorts
            .entry((&task.scenario, task.name()))
            .or_default()
            .push(index);
        scenario_counts
            .entry(&task.scenario)
            .or_default()
            .insert(task.unit);
    }
    study
        .plan
        .inference_requests
        .iter()
        .map(|request| {
            cell(
                study,
                request,
                &cohorts,
                scenario_counts[request.scenario.as_str()].len(),
            )
        })
        .collect()
}

fn cell(
    study: &EvaluationStudy,
    request: &ReductionRequest,
    cohorts: &BTreeMap<(&str, &str), Vec<usize>>,
    declared: usize,
) -> Result<Json> {
    let definition = &request.definition;
    let operation = text(definition, "operation")?;
    let base = text(definition, "base_operation")?;
    let target = text(definition, "target")?;
    let eligible = truth_flag(definition, "eligible")?;
    let family_applicable = truth_flag(definition, "family_applicable")?;
    let gaussian = truth_flag(definition, "gaussian")?;
    let paired = truth_flag(definition, "paired")?;
    let mcse = operation == "mcse";
    let selections = list(definition, "materializations")?
        .iter()
        .map(|name| {
            name.as_str()
                .and_then(|n| cohorts.get(&(request.scenario.as_str(), n)))
                .ok_or_else(|| {
                    EvaluationError::new(
                        "EVALUATION_DEPENDENCY",
                        "original inference contribution roster absent",
                    )
                })
        })
        .collect::<Result<Vec<_>>>()?;
    if eligible {
        require(
            declared > 0 && selections.len() == if paired { 2 } else { 1 },
            "EVALUATION_PAIRED_COHORT",
            "registered cohort does not match the original eligible roster",
        )?;
        let first = selections[0].iter();
        for selection in &selections {
            require(
                selection.len() == declared
                    && first.clone().zip(selection.iter()).all(|(&a, &b)| {
                        let (a, b) = (&study.plan.tasks[a], &study.plan.tasks[b]);
                        a.unit == b.unit
                            && a.replicate == b.replicate
                            && b.target.get("identity").and_then(Json::as_str) == Some(target)
                    }),
                "EVALUATION_PAIRED_COHORT",
                "matched unit, replication and target require exact identity",
            )?;
        }
    }
    let mut records = 0;
    let mut values = Vec::new();
    let mut links = Vec::new();
    for selected in &selections {
        links.push(Json::Array(
            selected
                .iter()
                .map(|&index| {
                    let task = &study.plan.tasks[index];
                    Json::object(vec![
                        ("unit_index", Json::number(task.unit)),
                        ("task_identity", Json::string(task.id())),
                        (
                            "commit_identity",
                            study
                                .accepted
                                .get(index)
                                .map_or(Json::Null, |accepted| Json::string(id(&accepted.commit))),
                        ),
                    ])
                })
                .collect(),
        ));
    }
    if eligible {
        for index in 0..declared {
            let operands = selections
                .iter()
                .map(|group| study.accepted.get(group[index]))
                .collect::<Option<Vec<_>>>();
            if let Some(operands) = operands {
                records += 1;
                let entries = operands
                    .iter()
                    .map(|accepted| scalar_contribution(base, &accepted.contribution))
                    .collect::<Result<Vec<_>>>()?;
                if let Some(left) = entries[0] {
                    if let [_, right] = entries.as_slice() {
                        if let Some(right) = right {
                            values.push(left - right);
                        }
                    } else {
                        values.push(left);
                    }
                }
            }
        }
    }
    let available = values.len();
    let point_available = eligible && available == declared;
    let reductions = if study.validating_history {
        &study.verified_snapshot_reductions
    } else {
        &study.snapshot_aggregate_reductions
    };
    let point = if point_available {
        reductions.set(reductions.get() + 1);
        reduce("bias", &values).ok()
    } else {
        None
    };
    let non_total = !gaussian && matches!(base, "size" | "power");
    let mean = point.as_ref().map_or(Json::Null, Value::json);
    let mut reason = if !eligible {
        "no_eligible_units"
    } else if records < declared {
        if base == "failure_rate" {
            "incomplete_declared_roster"
        } else {
            "incomplete_declared_cohort"
        }
    } else if point.is_none() {
        if paired {
            "incomplete_paired_inference_cohort"
        } else if base == "failure_rate" {
            "unresolved_method_outcomes"
        } else {
            "incomplete_admitted_operands"
        }
    } else if non_total {
        "unconditional_inference_not_total"
    } else {
        ""
    };
    let mut value = if reason.is_empty() {
        mean.clone()
    } else {
        Json::Null
    };
    let mut uncertainty = Json::string("NotRequested");
    let mut status = if !eligible {
        "EmptyEligibleCohort"
    } else if reason.is_empty() {
        "Available"
    } else {
        "Withheld"
    };
    if mcse {
        let draw = if status != "Available" {
            reason = "point_unavailable";
            None
        } else if !gaussian || values.len() < 2 {
            reason = "inferential_replication_or_population_unestablished";
            None
        } else {
            let numeric_mean = as_scalar(point.as_ref().expect("available point"));
            let squared_deviations = values
                .iter()
                .map(|v| (v - numeric_mean).powi(2))
                .collect::<Vec<_>>();
            reductions.set(reductions.get() + 1);
            let estimate = reduce("bias", &squared_deviations)
                .and_then(|variance| {
                    scalar((as_scalar(&variance) / (values.len() - 1) as f64).sqrt())
                })
                .ok();
            if estimate.is_none() {
                reason = "inferential_uncertainty_numerically_unresolved";
            }
            estimate
        };
        status = if draw.is_some() {
            "ModelBasedMCSEAvailable"
        } else {
            "Withheld"
        };
        value = draw.as_ref().map_or(Json::Null, Value::json);
        uncertainty = Json::object(vec![
            ("status", Json::string(status)),
            (
                "source_point_request",
                field(definition, "point_request")?.clone(),
            ),
            (
                "variance_convention",
                Json::string("sample_variance_over_replication_count"),
            ),
            (
                "model",
                if draw.is_some() {
                    Json::object(vec![
                        (
                            "profile",
                            Json::string("registered_fixed_iid_gaussian_regression"),
                        ),
                        (
                            "cohort_rule",
                            Json::string("complete_declared_eligible_cohort"),
                        ),
                        ("target", Json::string(target)),
                    ])
                } else {
                    Json::Null
                },
            ),
            ("population_zero_variance_established", Json::Bool(false)),
            (
                "observed_zero_variation",
                if draw.is_some() {
                    Json::Bool(values.iter().all(|x| *x == values[0]))
                } else {
                    Json::Null
                },
            ),
            ("paired_same_logical_unit", Json::Bool(paired)),
        ]);
    }
    let present = !matches!(&value, Json::Null);
    let revision = identity::identify(
        "simlang/evaluation/inference-reduction/v1",
        &canonical(&Json::object(vec![
            ("scenario", Json::string(&request.scenario)),
            ("source", study.plan.report.clone()),
            ("definition", definition.clone()),
        ])),
    )
    .map_err(|failure| EvaluationError::new(failure.code, failure.message))?;
    Ok(Json::object(vec![
        ("scenario", Json::string(&request.scenario)),
        ("evaluation_name", Json::string(request.name())),
        ("evaluation_revision", Json::string(revision.sha256)),
        ("operation", Json::string(operation)),
        ("population", Json::string("eligible")),
        (
            "population_status",
            Json::string(if !gaussian && base != "failure_rate" {
                "unconditional_inference_not_total"
            } else {
                "scoped"
            }),
        ),
        (
            "inference_eligibility",
            Json::string(if eligible {
                "Eligible"
            } else if family_applicable {
                "HypothesisStratumExcluded"
            } else {
                "NotApplicableFamily"
            }),
        ),
        (
            "denominator_policy",
            Json::string("complete_declared_eligible_cohort"),
        ),
        ("missing_operands", Json::string("withhold_point_estimate")),
        ("declared_units", Json::number(declared)),
        (
            "known_eligible",
            Json::number(if eligible { declared } else { 0 }),
        ),
        (
            "known_ineligible",
            Json::number(if eligible { 0 } else { declared }),
        ),
        ("unknown_eligibility", Json::number(0)),
        ("available_operands", Json::number(available)),
        (
            "available_references",
            Json::number(if eligible { declared } else { 0 }),
        ),
        ("committed_evaluations", Json::number(records)),
        ("available_contributions", Json::number(available)),
        (
            "pending_evaluations",
            Json::number(if eligible { declared - records } else { 0 }),
        ),
        (
            "unavailable_contributions",
            Json::number(records - available),
        ),
        (
            "missing_mandatory_contributions",
            Json::number(if eligible { declared - available } else { 0 }),
        ),
        ("status", Json::string(status)),
        (
            "reason",
            if reason.is_empty() {
                Json::Null
            } else {
                Json::string(reason)
            },
        ),
        (
            "denominator",
            if present {
                Json::number(declared)
            } else {
                Json::Null
            },
        ),
        ("value", value.clone()),
        ("uncertainty", uncertainty),
        ("mcse", if mcse { value } else { Json::Null }),
        ("nominal_calibration_qualified", Json::Bool(false)),
        ("target", Json::string(target)),
        ("method_producers", field(definition, "producers")?.clone()),
        ("contribution_commits", Json::Array(links)),
        (
            "hypothesis_truth",
            field(definition, "hypothesis_truth")?.clone(),
        ),
        (
            "descriptive_complete_cohort_rate",
            if non_total && !mcse && point.is_some() {
                mean
            } else {
                Json::Null
            },
        ),
        (
            "descriptive_denominator",
            if non_total && !mcse && point.is_some() {
                Json::number(declared)
            } else {
                Json::Null
            },
        ),
    ]))
}

/// Reserve the actual bounded public projection. The aggregate cells contain
/// hashes and short represented values. Source expressions and complete
/// producer witnesses are retained in the plan and original event records.
pub(super) fn reserve_cell(plan: &Plan, request: &ReductionRequest) -> Result<Json> {
    let definition = &request.definition;
    let operation = text(definition, "operation")?;
    let mcse = operation == "mcse";
    let mut groups = Vec::new();
    for name in list(definition, "materializations")? {
        let links = plan
            .tasks
            .iter()
            .filter(|task| task.scenario == request.scenario && Some(task.name()) == name.as_str())
            .map(|task| {
                Json::object(vec![
                    ("unit_index", Json::number(task.unit)),
                    ("task_identity", Json::string(task.id())),
                    ("commit_identity", Json::string("0".repeat(64))),
                ])
            })
            .collect::<Vec<_>>();
        require(
            !links.is_empty(),
            "EVALUATION_DEPENDENCY",
            "source report contribution roster absent",
        )?;
        groups.push(Json::Array(links));
    }
    require(
        !groups.is_empty() || !truth_flag(definition, "eligible")?,
        "EVALUATION_DEPENDENCY",
        "eligible source report has no original contributions",
    )?;
    // The longest signed finite binary64 decimal display is bounded by
    // one sign, up to 324 fractional digits and the decimal separator/zero.
    let scalar = Json::object(vec![
        ("kind", Json::string("scalar")),
        ("bits", Json::string("0".repeat(16))),
        ("display", Json::string("x".repeat(328))),
        ("exact", Json::Null),
    ]);
    let target = field(definition, "target")?;
    let uncertainty = if mcse {
        Json::object(vec![
            ("status", Json::string("ModelBasedMCSEAvailable")),
            (
                "source_point_request",
                field(definition, "point_request")?.clone(),
            ),
            (
                "variance_convention",
                Json::string("sample_variance_over_replication_count"),
            ),
            (
                "model",
                Json::object(vec![
                    (
                        "profile",
                        Json::string("registered_fixed_iid_gaussian_regression"),
                    ),
                    (
                        "cohort_rule",
                        Json::string("complete_declared_eligible_cohort"),
                    ),
                    ("target", target.clone()),
                ]),
            ),
            ("population_zero_variance_established", Json::Bool(false)),
            ("observed_zero_variation", Json::Bool(false)),
            ("paired_same_logical_unit", Json::Bool(false)),
        ])
    } else {
        Json::string("NotRequested")
    };
    let descriptive = !mcse
        && matches!(text(definition, "base_operation")?, "size" | "power")
        && !truth_flag(definition, "gaussian")?;
    let count = Json::number(serial::REGRESSION_UNITS);
    Ok(Json::object(vec![
        ("scenario", Json::string(&request.scenario)),
        ("evaluation_name", Json::string(request.name())),
        ("evaluation_revision", Json::string("0".repeat(64))),
        ("operation", Json::string(operation)),
        ("population", Json::string("eligible")),
        (
            "population_status",
            Json::string("unconditional_inference_not_total"),
        ),
        (
            "inference_eligibility",
            Json::string("HypothesisStratumExcluded"),
        ),
        (
            "denominator_policy",
            Json::string("complete_declared_eligible_cohort"),
        ),
        ("missing_operands", Json::string("withhold_point_estimate")),
        ("declared_units", count.clone()),
        ("known_eligible", count.clone()),
        ("known_ineligible", count.clone()),
        ("unknown_eligibility", count.clone()),
        ("available_operands", count.clone()),
        ("available_references", count.clone()),
        ("committed_evaluations", count.clone()),
        ("available_contributions", count.clone()),
        ("pending_evaluations", count.clone()),
        ("unavailable_contributions", count.clone()),
        ("missing_mandatory_contributions", count),
        ("status", Json::string("ModelBasedMCSEAvailable")),
        (
            "reason",
            Json::string("inferential_replication_or_population_unestablished"),
        ),
        ("denominator", Json::Null),
        (
            "value",
            if descriptive {
                Json::Null
            } else {
                scalar.clone()
            },
        ),
        ("uncertainty", uncertainty),
        ("mcse", if mcse { scalar.clone() } else { Json::Null }),
        ("nominal_calibration_qualified", Json::Bool(false)),
        ("target", target.clone()),
        ("method_producers", field(definition, "producers")?.clone()),
        ("contribution_commits", Json::Array(groups)),
        ("hypothesis_truth", Json::Bool(false)),
        (
            "descriptive_complete_cohort_rate",
            if descriptive { scalar } else { Json::Null },
        ),
        ("descriptive_denominator", Json::Null),
    ]))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn terminal_failure_and_unresolved_order_have_distinct_contributions() {
        let absent_mle = Err((
            "FIT_NO_FINITE_POISSON_MLE",
            "positive groups required".to_owned(),
        ));
        let unresolved = Err((
            "FIT_LIKELIHOOD_ORDER_UNRESOLVED",
            "certification unavailable".to_owned(),
        ));
        assert_eq!(
            scalar_contribution("failure_rate", &absent_mle).unwrap(),
            Some(1.0)
        );
        assert_eq!(
            scalar_contribution("rejection_rate", &absent_mle).unwrap(),
            None
        );
        assert_eq!(
            scalar_contribution("failure_rate", &unresolved).unwrap(),
            None
        );
        assert_eq!(
            scalar_contribution("rejection_rate", &unresolved).unwrap(),
            None
        );
    }

    #[test]
    fn frozen_a4_plan_retains_every_requested_inference_cell() {
        let source = include_str!("../../../../../qualification/a4/A4_StatisticalInference.siml");
        let document =
            crate::source::check_and_plan(source.as_bytes(), "A4_StatisticalInference.siml", None)
                .unwrap();
        let scientific = field(document.scientific_descriptor(), "descriptor").unwrap();
        let scenarios = list(scientific, "scenarios").unwrap();
        assert_eq!(document.plan().unit_count(), 32);
        assert_eq!(scenarios.len(), 8);
        assert_eq!(
            scenarios
                .iter()
                .map(|scenario| list(scenario, "inference_reports").unwrap().len())
                .sum::<usize>(),
            352
        );
        crate::realization::preflight_candidate_profile(&document).unwrap();
    }

    #[test]
    fn closed_interval_uses_same_result_for_membership_and_length() {
        let exact = Value::Exact(Exact::parse("1/2").unwrap());
        let selected = contribution("inference_interval", &Value::Interval(0.5, 2.0), &exact);
        assert_eq!(
            scalar_contribution("coverage", &selected).unwrap(),
            Some(1.0)
        );
        assert_eq!(
            scalar_contribution("mean_interval_length", &selected).unwrap(),
            Some(1.5)
        );
        let absent = contribution("inference_interval", &Value::Interval(0.51, 2.0), &exact);
        assert_eq!(scalar_contribution("coverage", &absent).unwrap(), Some(0.0));
    }
}
