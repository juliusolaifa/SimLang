use simlang_engine::regression::{
    Coefficient, Family, FitDisposition, FitRefusal, InferenceRefusal, IntervalProcedure, Model,
    PoissonLikelihoodRatio, SuppliedRows, poisson_likelihood_ratio,
};

const ARCHIVED_TOLERANCE: f64 = 2e-8;
const ANALYTIC_TOLERANCE: f64 = 3e-12;

fn close(actual: f64, expected: f64, tolerance: f64) {
    assert!(
        actual.is_finite() && (actual - expected).abs() <= tolerance * expected.abs().max(1.0),
        "actual {actual:.17e}, expected {expected:.17e}, tolerance {tolerance:.17e}"
    );
}

fn estimated(coefficient: Coefficient) -> (f64, Option<f64>) {
    let Coefficient::Estimated {
        value,
        standard_error,
    } = coefficient
    else {
        panic!("the expected coordinate must be estimated");
    };
    (value, standard_error)
}

fn predictor(n: usize) -> Vec<f64> {
    [-1.0, 1.0]
        .into_iter()
        .flat_map(|x| std::iter::repeat_n(x, n / 2))
        .collect()
}

#[test]
fn retained_a3_observations_match_all_eight_frozen_fit_references() {
    const DATA: [(&str, &str); 4] = [
        (
            include_str!("../../../../qualification/p6-m1-supplied-fitting/a3/observed-00.tsv"),
            include_str!("../../../../qualification/p6-m1-supplied-fitting/a3/reference-00.tsv"),
        ),
        (
            include_str!("../../../../qualification/p6-m1-supplied-fitting/a3/observed-04.tsv"),
            include_str!("../../../../qualification/p6-m1-supplied-fitting/a3/reference-04.tsv"),
        ),
        (
            include_str!("../../../../qualification/p6-m1-supplied-fitting/a3/observed-08.tsv"),
            include_str!("../../../../qualification/p6-m1-supplied-fitting/a3/reference-08.tsv"),
        ),
        (
            include_str!("../../../../qualification/p6-m1-supplied-fitting/a3/observed-12.tsv"),
            include_str!("../../../../qualification/p6-m1-supplied-fitting/a3/reference-12.tsv"),
        ),
    ];
    let mut fits = 0;
    for (data, reference) in DATA {
        let (x, y): (Vec<f64>, Vec<f64>) = data
            .lines()
            .skip(1)
            .map(|line| {
                let (x, y) = line.split_once('\t').unwrap();
                (x.parse::<f64>().unwrap(), y.parse::<f64>().unwrap())
            })
            .unzip();
        let operands = SuppliedRows::new(&x, &y);
        for record in reference.lines().skip(1) {
            let row: Vec<_> = record.split('\t').collect();
            assert_eq!(row[2].parse::<usize>().unwrap(), y.len());
            assert_eq!(row[4], "TRUE");
            let family = match row[1] {
                "Normal" => Family::GaussianIdentity,
                "Poisson" => Family::PoissonLog,
                family => panic!("unexpected historic family {family}"),
            };
            let model = match row[3] {
                "Full" => Model::Full,
                "Restricted" => Model::InterceptOnly,
                model => panic!("unexpected historic model role {model}"),
            };
            let fit = operands.fit(family, model).unwrap();
            let [intercept, slope] = fit.coefficients();
            let (value, se) = estimated(*intercept);
            close(value, row[5].parse().unwrap(), ARCHIVED_TOLERANCE);
            close(se.unwrap(), row[7].parse().unwrap(), ARCHIVED_TOLERANCE);
            if model == Model::Full {
                assert_eq!(fit.residual_df(), y.len() - 2);
                let (value, se) = estimated(*slope);
                close(value, row[6].parse().unwrap(), ARCHIVED_TOLERANCE);
                close(se.unwrap(), row[8].parse().unwrap(), ARCHIVED_TOLERANCE);
                assert_eq!(row[9], "FALSE");
            } else {
                assert_eq!(fit.residual_df(), y.len() - 1);
                assert_eq!(*slope, Coefficient::StructurallyFixedZero);
                assert_eq!((row[6], row[8], row[9]), ("0", "", "TRUE"));
            }
            assert_eq!(row[10].len(), 64);
            assert_eq!(row[11].len(), 64);
            fits += 1;
        }
    }
    assert_eq!(fits, 8);
    println!("Verified 8 native supplied fits against 4 archived A3 datasets; new RNG draws 0");
}

#[test]
fn gaussian_coefficients_residual_scale_and_intervals_match_dyadic_oracles() {
    for (n, critical_student) in [(20, 2.100_922_040_241_04), (40, 2.024_394_163_911_972)] {
        let x = predictor(n);
        let y = x
            .iter()
            .enumerate()
            .map(|(i, x)| 0.75 + 0.25 * x + if i % 2 == 0 { 0.5 } else { -0.5 })
            .collect::<Vec<_>>();
        let rows = SuppliedRows::new(&x, &y);
        let full = rows.fit(Family::GaussianIdentity, Model::Full).unwrap();
        let restricted = rows
            .fit(Family::GaussianIdentity, Model::InterceptOnly)
            .unwrap();
        let full_se = 0.5 / ((n - 2) as f64).sqrt();
        let restricted_se = (0.3125 / ((n - 1) as f64)).sqrt();
        let [intercept, slope] = full.coefficients();
        assert_eq!((estimated(*intercept).0, estimated(*slope).0), (0.75, 0.25));
        close(
            estimated(*intercept).1.unwrap(),
            full_se,
            ANALYTIC_TOLERANCE,
        );
        close(estimated(*slope).1.unwrap(), full_se, ANALYTIC_TOLERANCE);
        let [intercept, slope] = restricted.coefficients();
        assert_eq!(estimated(*intercept).0, 0.75);
        close(
            estimated(*intercept).1.unwrap(),
            restricted_se,
            ANALYTIC_TOLERANCE,
        );
        assert_eq!(*slope, Coefficient::StructurallyFixedZero);
        for (procedure, critical) in [
            (IntervalProcedure::Student95, critical_student),
            (IntervalProcedure::Wald95, 1.959_963_984_540_054),
        ] {
            let [low, high] = full.slope_interval(procedure).unwrap();
            close(low, 0.25 - critical * full_se, ANALYTIC_TOLERANCE);
            close(high, 0.25 + critical * full_se, ANALYTIC_TOLERANCE);
        }
        assert_eq!(
            restricted.slope_interval(IntervalProcedure::Student95),
            Err(InferenceRefusal::InapplicableModel)
        );
    }
}

#[test]
fn poisson_estimates_associated_information_and_lr_match_exact_group_totals() {
    let x = predictor(20);
    let y = [2.0; 10].into_iter().chain([4.0; 10]).collect::<Vec<_>>();
    let rows = SuppliedRows::new(&x, &y);
    let full = rows.fit(Family::PoissonLog, Model::Full).unwrap();
    let restricted = rows.fit(Family::PoissonLog, Model::InterceptOnly).unwrap();
    let [intercept, slope] = full.coefficients();
    let (intercept, intercept_se) = estimated(*intercept);
    let (slope, slope_se) = estimated(*slope);
    close(intercept, 0.5 * 8.0_f64.ln(), ANALYTIC_TOLERANCE);
    close(slope, 0.5 * 2.0_f64.ln(), ANALYTIC_TOLERANCE);
    close(
        intercept_se.unwrap(),
        (3.0_f64 / 160.0).sqrt(),
        ANALYTIC_TOLERANCE,
    );
    close(
        slope_se.unwrap(),
        (3.0_f64 / 160.0).sqrt(),
        ANALYTIC_TOLERANCE,
    );
    let [intercept, fixed] = restricted.coefficients();
    close(estimated(*intercept).0, 3.0_f64.ln(), ANALYTIC_TOLERANCE);
    close(
        estimated(*intercept).1.unwrap(),
        1.0 / 60.0_f64.sqrt(),
        ANALYTIC_TOLERANCE,
    );
    assert_eq!(*fixed, Coefficient::StructurallyFixedZero);
    let [low, high] = full.slope_interval(IntervalProcedure::Wald95).unwrap();
    let expected_half = 1.959_963_984_540_054 * (3.0_f64 / 160.0).sqrt();
    close(low, 0.5 * 2.0_f64.ln() - expected_half, ANALYTIC_TOLERANCE);
    close(high, 0.5 * 2.0_f64.ln() + expected_half, ANALYTIC_TOLERANCE);
    assert_eq!(
        full.slope_interval(IntervalProcedure::Student95),
        Err(InferenceRefusal::InapplicableModel)
    );
    let PoissonLikelihoodRatio::Positive(lr) =
        poisson_likelihood_ratio(&full, &restricted).unwrap()
    else {
        panic!("distinct exact group totals require a positive statistic");
    };
    close(lr, 6.795_961_471_815_899, ANALYTIC_TOLERANCE);
    let equal_bytes_distinct_operand = SuppliedRows::new(&x, &y);
    let foreign = equal_bytes_distinct_operand
        .fit(Family::PoissonLog, Model::InterceptOnly)
        .unwrap();
    assert_eq!(
        poisson_likelihood_ratio(&full, &foreign),
        Err(InferenceRefusal::MismatchedObservedOperands)
    );
    assert_eq!(
        poisson_likelihood_ratio(&restricted, &full),
        Err(InferenceRefusal::InapplicableModel)
    );
}

#[test]
fn exact_structural_zero_and_nearly_equal_likelihoods_remain_distinct() {
    let x = predictor(40);
    let mut y = vec![4096.0; 40];
    {
        let rows = SuppliedRows::new(&x, &y);
        let full = rows.fit(Family::PoissonLog, Model::Full).unwrap();
        let restricted = rows.fit(Family::PoissonLog, Model::InterceptOnly).unwrap();
        assert_eq!(
            poisson_likelihood_ratio(&full, &restricted),
            Ok(PoissonLikelihoodRatio::StructuralZero)
        );
    }
    y[0] -= 1.0;
    let rows = SuppliedRows::new(&x, &y);
    let full = rows.fit(Family::PoissonLog, Model::Full).unwrap();
    let restricted = rows.fit(Family::PoissonLog, Model::InterceptOnly).unwrap();
    let PoissonLikelihoodRatio::Positive(value) =
        poisson_likelihood_ratio(&full, &restricted).unwrap()
    else {
        panic!("a difference of one between group totals is strictly positive");
    };
    let expected = 0.000_006_103_552_878_168_256;
    assert!((value - expected).abs() <= 2e-12 * expected);
}

#[test]
fn scientific_invalidity_nonexistence_and_unavailable_se_are_distinct() {
    let x = predictor(20);
    let mut y = vec![1.0; 20];
    let exact_fit = SuppliedRows::new(&x, &y);
    let full = exact_fit
        .fit(Family::GaussianIdentity, Model::Full)
        .unwrap();
    assert_eq!(estimated(full.coefficients()[0]), (1.0, None));
    assert_eq!(estimated(full.coefficients()[1]), (0.0, None));
    assert_eq!(
        full.slope_interval(IntervalProcedure::Student95),
        Err(InferenceRefusal::UnavailableStandardError)
    );

    for (response, expected) in [
        (-1.0, FitRefusal::InvalidPoissonResponse),
        (0.5, FitRefusal::InvalidPoissonResponse),
        (4097.0, FitRefusal::PoissonCountOutsideNumericalDomain),
        (f64::INFINITY, FitRefusal::InvalidObservedCarrier),
    ] {
        y[0] = response;
        assert_eq!(
            SuppliedRows::new(&x, &y)
                .fit(Family::PoissonLog, Model::Full)
                .unwrap_err(),
            expected
        );
    }
    assert_eq!(
        FitRefusal::InvalidPoissonResponse.disposition(),
        FitDisposition::Invalid
    );
    assert_eq!(
        FitRefusal::PoissonCountOutsideNumericalDomain.disposition(),
        FitDisposition::Unresolved
    );
    assert_eq!(
        FitRefusal::RankDeficientDesign.disposition(),
        FitDisposition::TerminalScientificFailure
    );
    let constant = [1.0; 20];
    y.fill(1.0);
    assert_eq!(
        SuppliedRows::new(&constant, &y)
            .fit(Family::GaussianIdentity, Model::Full)
            .unwrap_err(),
        FitRefusal::RankDeficientDesign
    );
    let mut reordered = x.clone();
    reordered.reverse();
    assert_eq!(
        SuppliedRows::new(&reordered, &y)
            .fit(Family::GaussianIdentity, Model::Full)
            .unwrap_err(),
        FitRefusal::UnsupportedBalancedProfile
    );

    for group in 0..2 {
        y.fill(1.0);
        y[group * 10..(group + 1) * 10].fill(0.0);
        let rows = SuppliedRows::new(&x, &y);
        assert_eq!(
            rows.fit(Family::PoissonLog, Model::Full).unwrap_err(),
            FitRefusal::NonexistentFinitePoissonMle
        );
        assert_eq!(
            rows.fit(Family::PoissonLog, Model::InterceptOnly)
                .unwrap()
                .coefficients()[1],
            Coefficient::StructurallyFixedZero
        );
    }
    y.fill(0.0);
    assert_eq!(
        SuppliedRows::new(&x, &y)
            .fit(Family::PoissonLog, Model::InterceptOnly)
            .unwrap_err(),
        FitRefusal::NonexistentFinitePoissonMle
    );
}

#[test]
fn supplied_a4_slope_probabilities_use_the_associated_fit_and_residual_rank() {
    const REFERENCE: &str =
        include_str!("../../../../qualification/p6-m1-supplied-fitting/a4/slope-reference.tsv");
    for line in REFERENCE.lines().skip(1) {
        let fields: Vec<_> = line.split('\t').collect();
        let n: usize = fields[1].parse().unwrap();
        let x = predictor(n);
        let (family, y) = if fields[0] == "1" {
            let y = x
                .iter()
                .enumerate()
                .map(|(i, x)| 0.75 + 0.25 * x + if i % 2 == 0 { 0.5 } else { -0.5 })
                .collect::<Vec<_>>();
            (Family::GaussianIdentity, y)
        } else {
            (
                Family::PoissonLog,
                [2.0; 10].into_iter().chain([4.0; 10]).collect(),
            )
        };
        let rows = SuppliedRows::new(&x, &y);
        let fit = rows.fit(family, Model::Full).unwrap();
        let statistic: f64 = fields[2].parse().unwrap();
        let wald: f64 = fields[3].parse().unwrap();
        let result = fit.slope_test(IntervalProcedure::Wald95).unwrap();
        close(result.statistic(), statistic, ANALYTIC_TOLERANCE);
        close(result.probability() / wald, 1.0, ANALYTIC_TOLERANCE);
        assert_eq!(result.reject(), wald < 0.05);
        if family == Family::GaussianIdentity {
            let student: f64 = fields[4].parse().unwrap();
            let result = fit.slope_test(IntervalProcedure::Student95).unwrap();
            close(result.statistic(), statistic, ANALYTIC_TOLERANCE);
            close(result.probability() / student, 1.0, ANALYTIC_TOLERANCE);
            assert_eq!(result.reject(), student < 0.05);
        } else {
            assert_eq!(
                fit.slope_test(IntervalProcedure::Student95),
                Err(InferenceRefusal::InapplicableModel)
            );
        }
    }
}

#[test]
fn supplied_poisson_likelihood_tail_and_certified_decision_match_reference() {
    const REFERENCE: &str =
        include_str!("../../../../qualification/p6-m1-supplied-fitting/a4/chisq-reference.tsv");
    let moderate = [2.0; 10].into_iter().chain([4.0; 10]).collect::<Vec<_>>();
    let mut near = vec![4096.0; 40];
    near[0] -= 1.0;
    let equal = vec![4096.0; 40];
    for (line, y) in REFERENCE.lines().skip(1).zip([equal, near, moderate]) {
        let (statistic, probability) = line.split_once('\t').unwrap();
        let statistic: f64 = statistic.parse().unwrap();
        let probability: f64 = probability.parse().unwrap();
        let x = predictor(y.len());
        let rows = SuppliedRows::new(&x, &y);
        let full = rows.fit(Family::PoissonLog, Model::Full).unwrap();
        let restricted = rows.fit(Family::PoissonLog, Model::InterceptOnly).unwrap();
        let result =
            simlang_engine::regression::poisson_likelihood_ratio_test(&full, &restricted).unwrap();
        if statistic == 0.0 {
            assert_eq!(result.statistic, PoissonLikelihoodRatio::StructuralZero);
            assert_eq!(result.probability, 1.0);
            assert_eq!(result.reject, Some(false));
        } else {
            let PoissonLikelihoodRatio::Positive(positive) = result.statistic else {
                panic!("nonzero group difference requires a positive statistic");
            };
            close(positive / statistic, 1.0, ANALYTIC_TOLERANCE);
            close(result.probability / probability, 1.0, ANALYTIC_TOLERANCE);
            assert_eq!(result.reject, Some(probability < 0.05));
        }
    }
}

#[test]
fn matched_poisson_decisions_include_certified_near_threshold_ordering_and_safe_underflow() {
    use simlang_engine::regression::{
        poisson_likelihood_decision_evidence, poisson_likelihood_ratio_test,
    };
    let x = predictor(40);
    let group =
        |total: usize| (0..20).map(move |i| (total / 20 + usize::from(i < total % 20)) as f64);
    for (left, right, reference, reject) in [
        (40393, 40952, 3.841_458_718_732_040_4, false),
        (31645, 32140, 3.841_458_955_517_641_7, true),
    ] {
        let y = group(left).chain(group(right)).collect::<Vec<_>>();
        let rows = SuppliedRows::new(&x, &y);
        let full = rows.fit(Family::PoissonLog, Model::Full).unwrap();
        let restricted = rows.fit(Family::PoissonLog, Model::InterceptOnly).unwrap();
        let bounds = poisson_likelihood_decision_evidence(&full, &restricted).unwrap();
        let [lower, upper] = bounds.endpoints();
        assert!(lower <= reference && reference <= upper);
        assert_eq!(bounds.decision(), Some(reject));
        assert_eq!(
            poisson_likelihood_ratio_test(&full, &restricted)
                .unwrap()
                .reject,
            Some(reject)
        );
        let foreign = SuppliedRows::new(&x, &y);
        let other_fit = foreign
            .fit(Family::PoissonLog, Model::InterceptOnly)
            .unwrap();
        assert_eq!(
            poisson_likelihood_decision_evidence(&full, &other_fit),
            Err(InferenceRefusal::MismatchedObservedOperands)
        );
    }
    let y = group(1).chain(group(81920)).collect::<Vec<_>>();
    let rows = SuppliedRows::new(&x, &y);
    let full = rows.fit(Family::PoissonLog, Model::Full).unwrap();
    let restricted = rows.fit(Family::PoissonLog, Model::InterceptOnly).unwrap();
    assert_eq!(
        poisson_likelihood_decision_evidence(&full, &restricted)
            .unwrap()
            .decision(),
        Some(true)
    );
    assert_eq!(
        poisson_likelihood_ratio_test(&full, &restricted),
        Err(InferenceRefusal::UnresolvedNumerics)
    );
}
