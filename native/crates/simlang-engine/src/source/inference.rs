//! Syntax witnesses for the retained zero-slope procedures. These classify
//! exact producer references in the checked method, without reading the truth.

use super::*;

#[derive(Clone, Copy)]
pub(super) struct FitPair<'a> {
    pub full: &'a str,
    pub restricted: &'a str,
    pub rows: FitCall<'a>,
}

#[derive(Clone, Copy)]
pub(super) enum TestSource<'a> {
    Wald(&'a str),
    Student(&'a str),
    Likelihood(FitPair<'a>),
}

impl TestSource<'_> {
    pub fn name(self) -> &'static str {
        match self {
            Self::Wald(_) => "wald",
            Self::Student(_) => "student",
            Self::Likelihood(_) => "poisson_likelihood_ratio",
        }
    }

    pub fn family(self) -> Option<u64> {
        match self {
            Self::Wald(_) => None,
            Self::Student(_) => Some(1),
            Self::Likelihood(_) => Some(2),
        }
    }

    pub fn distribution(self) -> &'static str {
        match self {
            Self::Wald(_) => "standard_normal_two_sided",
            Self::Student(_) => "same_fit_student_two_sided",
            Self::Likelihood(_) => "asymptotic_chi_square_one",
        }
    }
}

fn unshadowed(node: &Json, env: &BTreeMap<String, Value>, names: &[&str]) -> Result<()> {
    need(
        names.iter().all(|name| !env.contains_key(*name)),
        node,
        "SHADOWED_OPERATION",
        "registered inference procedure cannot use a shadowed operation",
    )
}

fn name(node: &Json) -> Option<&str> {
    let node = ungroup(node);
    (tag(node) == "name").then(|| text(node, "name"))
}

fn operator(node: &Json, kind: &str, spelling: &str) -> bool {
    let node = ungroup(node);
    tag(node) == kind && text(node, "operator") == spelling
}

fn constant(node: &Json, value: &str, env: &BTreeMap<String, Value>) -> bool {
    let node = ungroup(node);
    let wanted = Exact::parse(value).ok();
    let represented = if tag(node) == "number" {
        Exact::parse(text(node, "value")).ok()
    } else {
        name(node).and_then(|n| env.get(n)?.exact.clone())
    };
    represented.is_some() && represented == wanted
}

fn scope_error(node: &Json) -> Diagnostic {
    error(
        node,
        "FIT_INFERENCE_PROFILE",
        "expected the registered zero-slope test and matching fitted operands",
    )
}

fn checked_value(
    domain: &str,
    env: &BTreeMap<String, Value>,
    bindings: &[&str],
    node: &Json,
) -> Result<Value> {
    let mut dependencies = BTreeMap::new();
    for binding in bindings {
        let value = env.get(*binding).ok_or_else(|| scope_error(node))?;
        dependencies.extend(value.dependencies.clone());
    }
    Ok(Value {
        ty: Type::scalar(domain),
        exact: None,
        boolean: None,
        dependencies,
    })
}

pub(super) fn likelihood<'a>(
    node: &'a Json,
    env: &BTreeMap<String, Value>,
    fits: &BTreeMap<String, FitCall<'a>>,
    guard: Option<FamilyGuard<'_>>,
) -> Result<Option<(FitPair<'a>, Value, Json)>> {
    if !named_call(node, "likelihood_ratio_statistic") {
        return Ok(None);
    }
    unshadowed(node, env, &["likelihood_ratio_statistic"])?;
    let args = arguments(ungroup(node), &["full", "restricted"])?;
    let full = name(args[0]).ok_or_else(|| scope_error(node))?;
    let restricted = name(args[1]).ok_or_else(|| scope_error(node))?;
    let rows = *fits.get(full).ok_or_else(|| scope_error(node))?;
    let other = fits.get(restricted).ok_or_else(|| scope_error(node))?;
    need(
        rows.model == Model::Full
            && other.model == Model::InterceptOnly
            && rows.family_formal == other.family_formal
            && rows.predictor_formal == other.predictor_formal
            && rows.response_formal == other.response_formal
            && guard.is_some_and(|g| g.required == 2 && g.selector == rows.family_formal),
        node,
        "FIT_LIKELIHOOD_ASSOCIATION",
        "Poisson likelihood ratio requires distinct registered full and restricted fits on the same committed rows",
    )?;
    let pair = FitPair {
        full,
        restricted,
        rows,
    };
    let value = checked_value(
        "NonnegativeReal",
        env,
        &[full, restricted, rows.response_formal],
        node,
    )?;
    let lowered = Json::object(vec![
        ("tag", Json::string("registered_likelihood_ratio")),
        ("full", Json::string(full)),
        ("restricted", Json::string(restricted)),
        ("response", Json::string(rows.response_formal)),
        ("source_expression", payload(node)),
    ]);
    Ok(Some((pair, value, lowered)))
}

#[allow(clippy::too_many_arguments)]
pub(super) fn probability<'a>(
    node: &'a Json,
    env: &BTreeMap<String, Value>,
    definitions: &BTreeMap<String, &'a Json>,
    fits: &BTreeMap<String, FitCall<'a>>,
    projections: &BTreeMap<String, FitProjection<'a>>,
    likelihoods: &BTreeMap<String, FitPair<'a>>,
    guard: Option<FamilyGuard<'_>>,
) -> Result<Option<(TestSource<'a>, Value, Json)>> {
    let node = ungroup(node);
    let cdf = ungroup(child(node, "right"));
    if !operator(node, "binary", "*") || !named_call(cdf, "cdf") {
        return Ok(None);
    }
    unshadowed(node, env, &["cdf", "Normal", "StudentT", "abs", "sqrt"])?;
    let refuse = || scope_error(node);
    need(
        constant(child(node, "left"), "2", env),
        node,
        "FIT_INFERENCE_PROFILE",
        "registered test is two-sided",
    )?;
    let args = arguments(cdf, &["D", "x"])?;
    let law = ungroup(args[0]);
    let argument = ungroup(args[1]);
    need(
        operator(argument, "unary", "-"),
        argument,
        "FIT_INFERENCE_PROFILE",
        "expected the negative absolute statistic",
    )?;
    let magnitude = ungroup(child(argument, "operand"));
    let standard_normal = if named_call(law, "Normal") {
        let a = arguments(law, &["mean", "variance"])?;
        constant(a[0], "0", env) && constant(a[1], "1", env)
    } else {
        false
    };
    let statistic;
    let test = if named_call(magnitude, "sqrt") && standard_normal {
        statistic = name(arguments(magnitude, &["x"])?[0]).ok_or_else(refuse)?;
        let pair = *likelihoods.get(statistic).ok_or_else(refuse)?;
        need(
            guard.is_some_and(|g| g.required == 2 && g.selector == pair.rows.family_formal),
            node,
            "FIT_INFERENCE_PROFILE",
            "likelihood probability requires the registered Poisson guard",
        )?;
        TestSource::Likelihood(pair)
    } else {
        need(
            named_call(magnitude, "abs"),
            magnitude,
            "FIT_INFERENCE_PROFILE",
            "expected the absolute standardized slope",
        )?;
        statistic = name(arguments(magnitude, &["x"])?[0]).ok_or_else(refuse)?;
        let ratio = definitions.get(statistic).ok_or_else(refuse)?;
        need(
            operator(ratio, "binary", "/"),
            ratio,
            "FIT_INFERENCE_PROFILE",
            "expected slope divided by its same-fit SE",
        )?;
        let point =
            fit_projection(child(ungroup(ratio), "left"), projections).ok_or_else(refuse)?;
        let se = fit_projection(child(ungroup(ratio), "right"), projections).ok_or_else(refuse)?;
        let registered = fits.get(point.fit).ok_or_else(refuse)?;
        need(
            point.kind == Projection::Estimate
                && se.kind == Projection::StandardError
                && point.fit == se.fit
                && point.coordinate == 1
                && se.coordinate == 1
                && registered.model == Model::Full,
            node,
            "FIT_INFERENCE_PROFILE",
            "slope, SE and full-fit identities must agree",
        )?;
        if standard_normal {
            need(
                guard.is_none(),
                node,
                "FIT_INFERENCE_PROFILE",
                "Wald is registered for both families",
            )?;
            TestSource::Wald(point.fit)
        } else if named_call(law, "StudentT") {
            let df = fit_projection(arguments(law, &["df"])?[0], projections).ok_or_else(refuse)?;
            need(
                df.kind == Projection::ResidualDf
                    && df.fit == point.fit
                    && guard
                        .is_some_and(|g| g.required == 1 && g.selector == registered.family_formal),
                node,
                "FIT_INFERENCE_PROFILE",
                "Student requires Gaussian eligibility and the same full-fit residual rank",
            )?;
            TestSource::Student(point.fit)
        } else {
            return Err(refuse());
        }
    };
    let fit = match test {
        TestSource::Wald(fit) | TestSource::Student(fit) => fit,
        TestSource::Likelihood(pair) => pair.full,
    };
    let typed = checked_value("Probability", env, &[statistic, fit], node)?;
    let lowered = Json::object(vec![
        ("tag", Json::string("registered_slope_probability")),
        ("procedure", Json::string(test.name())),
        ("fit", Json::string(fit)),
        ("statistic", Json::string(statistic)),
        ("source_expression", payload(node)),
    ]);
    Ok(Some((test, typed, lowered)))
}

pub(super) fn decision<'a>(
    node: &'a Json,
    env: &BTreeMap<String, Value>,
    tests: &BTreeMap<String, TestSource<'a>>,
    guard: Option<FamilyGuard<'_>>,
) -> Result<Option<(TestSource<'a>, Value, Json)>> {
    if !operator(node, "binary", "<") {
        return Ok(None);
    }
    let node = ungroup(node);
    let refuse = || scope_error(node);
    let probability = name(child(node, "left")).ok_or_else(refuse)?;
    let test = *tests.get(probability).ok_or_else(refuse)?;
    need(
        constant(child(node, "right"), "1/20", env) && test.family() == guard.map(|g| g.required),
        node,
        "FIT_INFERENCE_PROFILE",
        "decision requires its own represented probability, exact alpha and registered family",
    )?;
    let mut bindings = vec![probability];
    let mut fields = vec![
        ("tag", Json::string("registered_slope_decision")),
        ("procedure", Json::string(test.name())),
        ("probability", Json::string(probability)),
        ("alpha", Json::string("1/20")),
        ("source_expression", payload(node)),
    ];
    if let TestSource::Likelihood(pair) = test {
        bindings.extend([pair.full, pair.restricted, pair.rows.response_formal]);
        fields.extend([
            ("full", Json::string(pair.full)),
            ("restricted", Json::string(pair.restricted)),
            ("response", Json::string(pair.rows.response_formal)),
        ]);
    }
    let value = checked_value("Boolean", env, &bindings, node)?;
    Ok(Some((test, value, Json::object(fields))))
}

pub(super) fn wald_critical(
    expression: &Json,
    env: &BTreeMap<String, Value>,
    builder: &mut Builder,
    scope: &str,
) -> Result<Option<Json>> {
    if !named_call(expression, "quantile") {
        return Ok(None);
    }
    let arguments = arguments(ungroup(expression), &["D", "p"])?;
    let law = ungroup(arguments[0]);
    if !named_call(law, "Normal") {
        return Ok(None);
    }
    let args = super::arguments(law, &["mean", "variance"])?;
    let probability = infer(arguments[1], env, builder, scope)?;
    need(
        constant(args[0], "0", env)
            && constant(args[1], "1", env)
            && probability.exact == Some(exact(expression, "39/40")?),
        expression,
        "FIT_INFERENCE_PROFILE",
        "the registered Wald critical value requires standard Normal and exact 0.975",
    )?;
    Ok(Some(Json::object(vec![
        ("tag", Json::string("registered_wald_critical")),
        ("probability", Json::string("39/40")),
        ("source_expression", payload(expression)),
    ])))
}
