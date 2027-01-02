//! Ordered regression-response effects for the adopted balanced A3/A4 profile.
//! The cutoff tables invert the frozen scalar Poisson CDF on the primitive grid.

use crate::{exact::Exact, frontend::Json, numerics, rng};

pub(crate) const LAW: &str = "IndependentRows";
pub(crate) const OPERATION: &str = "IndependentRows.sample";
pub(crate) const EFFECT: &str = "ordered-regression-responses-primitive-v1";
pub(crate) const PROFILE: &str = "balanced-regression-row-generation-v1";

const POISSON_CUTOFFS: [&[u32]; 3] = [
    &[
        1580030092, 3160060184, 3950075230, 4213413579, 4279248166, 4292415083, 4294609570,
        4294923068, 4294962255, 4294966609, 4294967044, 4294967084, 4294967087,
    ],
    &[
        825903468, 2187588085, 3310107280, 3927014372, 4181291333, 4265137700, 4288177581,
        4293604202, 4294722575, 4294927451, 4294961229, 4294966292, 4294966988, 4294967076,
        4294967086, 4294967087,
    ],
    &[
        283416442, 1053822206, 2100912201, 3049674104, 3694424663, 4044947409, 4203750678,
        4265418112, 4286371795, 4292700464, 4294420774, 4294845891, 4294942190, 4294962326,
        4294966236, 4294966944, 4294967065, 4294967084, 4294967087,
    ],
];

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct RowLaw {
    gaussian: bool,
    eta_codes: [usize; 2],
}

impl RowLaw {
    pub(crate) fn new(n: usize, model: &Exact, intercept: &Exact, slope: &Exact) -> Option<Self> {
        if !matches!(n, 20 | 40) || intercept != &Exact::new(1, 2).ok()? {
            return None;
        }
        let gaussian = match model.to_u64()? {
            1 => true,
            2 => false,
            _ => return None,
        };
        let eta_codes = match (slope.numerator(), slope.denominator()) {
            (0, 1) => [1, 1],
            (1, 2) => [0, 2],
            _ => return None,
        };
        Some(Self {
            gaussian,
            eta_codes,
        })
    }

    pub(crate) fn decode(generator: &Json) -> Option<Self> {
        if generator.get("law")?.as_str()? != LAW {
            return None;
        }
        let exact = |name| Exact::parse(generator.get(name)?.as_str()?).ok();
        Self::new(
            generator.get("count")?.as_number()?,
            &exact("row_model")?,
            &exact("row_intercept")?,
            &exact("row_slope")?,
        )
    }

    pub(crate) fn words_per_row(self) -> usize {
        if self.gaussian { 2 } else { 1 }
    }

    pub(crate) fn sample(
        self,
        n: usize,
        row: usize,
        uniforms: &[f64],
        numerators: &[u32],
    ) -> std::result::Result<f64, &'static str> {
        let eta = self.eta_codes[usize::from(row >= n / 2)];
        if self.gaussian {
            numerics::normal(eta as f64 / 2.0, 1.0, uniforms[0], uniforms[1])
                .map_err(|error| error.code)
        } else {
            let word = numerators[0];
            if !(1..=rng::MODULI[0]).contains(&word) {
                return Err("ROW_POISSON_PRIMITIVE");
            }
            Ok(POISSON_CUTOFFS[eta].partition_point(|&cutoff| cutoff < word) as f64)
        }
    }
}

/// The complete registered balanced roster, including each length, model and
/// slope combination exactly once with four replicates.
pub(crate) fn complete_roster(document: &crate::checked::VerifiedDocument) -> bool {
    const REPLICATIONS: u64 = 4;
    if document.plan().unit_count() != 8 * REPLICATIONS {
        return false;
    }
    let Some(study) = document.scientific_descriptor().get("descriptor") else {
        return false;
    };
    let replication = study.get("replication");
    if replication
        .and_then(|r| r.get("replicates"))
        .and_then(Json::as_str)
        != Some("4/1")
    {
        return false;
    }
    let Some(scenarios) = study.get("scenarios").and_then(Json::as_array) else {
        return false;
    };
    let expected = [
        (20, "1/1", "0/1"),
        (40, "1/1", "0/1"),
        (20, "2/1", "0/1"),
        (40, "2/1", "0/1"),
        (20, "1/1", "1/2"),
        (40, "1/1", "1/2"),
        (20, "2/1", "1/2"),
        (40, "2/1", "1/2"),
    ];
    scenarios.len() == expected.len()
        && scenarios
            .iter()
            .zip(expected)
            .all(|(scenario, (n, model, slope))| {
                scenario.get("generator").is_some_and(|generator| {
                    RowLaw::decode(generator).is_some()
                        && generator.get("count").and_then(Json::as_number) == Some(n)
                        && generator.get("row_model").and_then(Json::as_str) == Some(model)
                        && generator.get("row_slope").and_then(Json::as_str) == Some(slope)
                })
            })
}

/// Compact custody for a bounded subset of the same registered inference
/// roster. This changes only the registration representation. It does not
/// grant the expanded serial resource profile or add a scientific case.
pub(crate) fn compact_inference_roster(document: &crate::checked::VerifiedDocument) -> bool {
    let Some(study) = document.scientific_descriptor().get("descriptor") else {
        return false;
    };
    let replicates = study
        .get("replication")
        .and_then(|r| r.get("replicates"))
        .and_then(Json::as_str)
        .and_then(|n| Exact::parse(n).ok())
        .and_then(|n| n.to_u64());
    let Some(replicates @ 1..=4) = replicates else {
        return false;
    };
    let Some(scenarios) = study.get("scenarios").and_then(Json::as_array) else {
        return false;
    };
    if !(1..=8).contains(&scenarios.len())
        || document.plan().unit_count() != scenarios.len() as u64 * replicates
    {
        return false;
    }
    let mut seen = std::collections::BTreeSet::new();
    scenarios.iter().all(|scenario| {
        let Some(generator) = scenario.get("generator") else {
            return false;
        };
        let case = || {
            Some((
                generator.get("count")?.as_number()?,
                generator.get("row_model")?.as_str()?,
                generator.get("row_slope")?.as_str()?,
            ))
        };
        RowLaw::decode(generator).is_some()
            && case().is_some_and(|case| seen.insert(case))
            && scenario
                .get("methods")
                .and_then(Json::as_array)
                .is_some_and(|methods| {
                    methods.iter().any(|method| {
                        method
                            .get("ports")
                            .and_then(Json::as_array)
                            .is_some_and(|ports| {
                                ports.iter().any(|port| {
                                    port.get("role").and_then(Json::as_str) == Some("TestDecision")
                                        && port.get("inference_contract").is_some()
                                })
                            })
                    })
                })
    })
}

pub(crate) fn predictor(n: usize) -> Vec<f64> {
    (0..n)
        .map(|row| if row < n / 2 { -1.0 } else { 1.0 })
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    fn exact(text: &str) -> Exact {
        Exact::parse(text).unwrap()
    }

    #[test]
    fn native_row_effect_admits_only_the_frozen_configurations() {
        let fixture =
            include_bytes!("../../../../qualification/p6-m1-s3a/OrderedRegressionResponses.sl");
        for half_slope in [true, false] {
            let source = std::str::from_utf8(fixture).unwrap();
            let source = if half_slope {
                source.to_owned()
            } else {
                source.replace("beta1 : ℝ = 0.5", "beta1 : ℝ = 0")
            };
            let doc =
                crate::source::check_and_plan(source.as_bytes(), "/ordered-rows.sl", None).unwrap();
            let result = crate::occurrence::prepare_occurrence(
                &doc,
                crate::occurrence::OccurrenceOptions::new("rows"),
            );
            if cfg!(all(target_os = "linux", target_arch = "x86_64")) {
                assert_eq!(
                    result
                        .unwrap()
                        .tasks()
                        .iter()
                        .filter(|task| task.operation() == OPERATION)
                        .count(),
                    4
                );
            } else {
                assert_eq!(result.unwrap_err().code, "OCCURRENCE_PLATFORM");
            }
        }
    }

    #[test]
    fn archived_a4_primitives_match_retained_native_row_outputs() {
        let witness = include_str!("../../../../qualification/p6-m1-s3a/a4-ordered-witness.tsv");
        let mut count = 0;
        for line in witness.lines().skip(1) {
            let fields: Vec<_> = line.split('\t').collect();
            let row = fields[1].parse::<usize>().unwrap() - 1;
            let n = fields[2].parse().unwrap();
            let law =
                RowLaw::new(n, &exact(fields[3]), &exact(fields[4]), &exact(fields[5])).unwrap();
            assert_eq!(predictor(n)[row], fields[6].parse::<f64>().unwrap());
            let words = [
                fields[7].parse::<u32>().unwrap(),
                fields[8].parse::<u32>().unwrap(),
            ];
            let uniform =
                words.map(|w| f64::from(w) * f64::from_bits(rng::UNIFORM_MULTIPLIER_BITS));
            let actual = law.sample(n, row, &uniform, &words).unwrap();
            let reference = f64::from_bits(u64::from_str_radix(fields[9], 16).unwrap());
            if law.gaussian {
                assert!(
                    (actual - reference).abs() <= 3e-14 * reference.abs().max(1.0),
                    "archived Normal row {row}: {actual} vs {reference}"
                );
            } else {
                assert_eq!(actual, reference);
            }
            assert_eq!(fields[10].len(), 64);
            count += 1;
        }
        assert_eq!(count, 240);
        println!(
            "Compared 240 archived A4 responses from eight original packets, with zero scientific draws"
        );
    }

    #[test]
    fn every_poisson_transition_agrees_with_the_frozen_reference_rule() {
        let witness =
            include_str!("../../../../qualification/p6-m1-s3a/poisson-grid-reference.tsv");
        let mut count = 0;
        for line in witness.lines().skip(1) {
            let fields: Vec<_> = line.split('\t').collect();
            let eta = fields[0].parse::<usize>().unwrap();
            let word = fields[1].parse::<u32>().unwrap();
            let law = RowLaw {
                gaussian: false,
                eta_codes: [eta, eta],
            };
            assert_eq!(
                law.sample(20, 0, &[], &[word]).unwrap(),
                fields[2].parse::<f64>().unwrap()
            );
            count += 1;
        }
        assert_eq!(count, 93);
        assert!(
            RowLaw {
                gaussian: false,
                eta_codes: [1, 1]
            }
            .sample(20, 0, &[], &[0])
            .is_err()
        );
        println!("Verified 93 exact inverse Poisson cutoff controls against R qpois");
    }
}
