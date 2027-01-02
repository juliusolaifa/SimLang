//! R2A: pure classification of original native scientific event frontiers.
//!
//! This is a *non-authorizing* policy kernel, not a recovery constructor.
//! Calling it with fabricated counters or a read-only JSON inspection result
//! never creates an owner, verifies custody, consumes RNG or dispatches work.
//! A future native constructor must first independently recheck the exact
//! original records and hold the original exclusive store locks.

pub const PROFILE: &str = "m1-original-frontier-conservative-recovery-policy-v1";

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct UnitCut {
    pub planned_consumers: usize,
    pub generator_committed: bool,
    pub consumers_committed: usize,
    pub producer_reconciled: bool,
    pub planned_evaluations: usize,
    pub evaluations_committed: usize,
    pub evaluation_closed: bool,
}

impl UnitCut {
    fn producer_complete(self) -> bool {
        self.generator_committed
            && self.consumers_committed == self.planned_consumers
            && self.producer_reconciled
    }

    fn producer_started(self) -> bool {
        self.generator_committed || self.consumers_committed > 0 || self.producer_reconciled
    }

    fn evaluation_started(self) -> bool {
        self.evaluations_committed > 0 || self.evaluation_closed
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct OriginalFrontier {
    pub units: Vec<UnitCut>,
    pub uncommitted_original_begin: bool,
    pub uncommitted_original_candidate: bool,
    pub verified_snapshots: usize,
    pub verified_reports: usize,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum NextUnstarted {
    Generator { unit: usize },
    Consumer { unit: usize, ordinal: usize },
    ProducerReconciliation { unit: usize },
    Evaluation { unit: usize, ordinal: usize },
    EvaluationClosure { unit: usize },
    SealOrReport,
    CompleteNoWork,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct NonAuthorizingAssessment {
    pub next_unstarted: NextUnstarted,
    pub dispatch_authorized: bool,
    pub recovery_writer_authorized: bool,
    pub new_rng_words: usize,
    pub new_scientific_invocations: usize,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct RecoveryRefusal {
    pub code: &'static str,
}

fn refuse(code: &'static str) -> Result<NonAuthorizingAssessment, RecoveryRefusal> {
    Err(RecoveryRefusal { code })
}

fn assessment(next_unstarted: NextUnstarted) -> NonAuthorizingAssessment {
    NonAuthorizingAssessment {
        next_unstarted,
        dispatch_authorized: false,
        recovery_writer_authorized: false,
        new_rng_words: 0,
        new_scientific_invocations: 0,
    }
}

/// An advisory policy only, never a custody proof or a live owner token.
///
/// `frontier` is descriptive data. The original verified record and path
/// identities, a simultaneously held exclusive owner, and a validated native
/// reconstitution constructor are still mandatory before *any* future writes.
/// An original BEGIN lacking a durable COMMIT fails closed, even when an
/// apparently valid staged candidate exists. No accepted work is replayed.
pub fn assess(frontier: &OriginalFrontier) -> Result<NonAuthorizingAssessment, RecoveryRefusal> {
    if frontier.units.is_empty() || frontier.units.len() > crate::serial::MAX_UNITS {
        return refuse("R2_UNIT_ROSTER");
    }
    let mut producer_tasks = 0usize;
    let mut evaluation_tasks = 0usize;
    for unit in &frontier.units {
        producer_tasks = producer_tasks.saturating_add(unit.planned_consumers.saturating_add(1));
        evaluation_tasks = evaluation_tasks.saturating_add(unit.planned_evaluations);
        if unit.consumers_committed > unit.planned_consumers
            || unit.evaluations_committed > unit.planned_evaluations
            || (!unit.generator_committed && unit.consumers_committed > 0)
            || (unit.producer_reconciled
                && (!unit.generator_committed
                    || unit.consumers_committed != unit.planned_consumers))
            || (unit.evaluation_closed && unit.evaluations_committed != unit.planned_evaluations)
        {
            return refuse("R2_IMPOSSIBLE_COMMIT_FRONTIER");
        }
    }
    if producer_tasks > crate::serial::MAX_EXECUTABLE_TASKS
        || evaluation_tasks > crate::evaluation::MAX_EVALUATION_TASKS
    {
        return refuse("R2_RESOURCE_ROSTER");
    }
    if frontier.verified_reports > frontier.verified_snapshots
        || frontier.verified_snapshots > crate::evaluation::MAX_SNAPSHOTS
        || frontier.verified_reports > crate::evaluation::MAX_REPORTS
    {
        return refuse("R2_SNAPSHOT_REPORT_ORDER");
    }

    // The original attempt is never implicitly cancelled or replayed.
    if frontier.uncommitted_original_begin || frontier.uncommitted_original_candidate {
        return refuse("R2_ORIGINAL_ATTEMPT_UNRESOLVED");
    }

    let mut next_producer = None;
    for (index, unit) in frontier.units.iter().copied().enumerate() {
        if next_producer.is_some() {
            if unit.producer_started() {
                return refuse("R2_PRODUCER_PREFIX_GAP");
            }
        } else if !unit.producer_complete() {
            let next = if !unit.generator_committed {
                NextUnstarted::Generator { unit: index + 1 }
            } else if unit.consumers_committed < unit.planned_consumers {
                NextUnstarted::Consumer {
                    unit: index + 1,
                    ordinal: unit.consumers_committed + 1,
                }
            } else {
                NextUnstarted::ProducerReconciliation { unit: index + 1 }
            };
            next_producer = Some(next);
        }
    }
    if let Some(next) = next_producer {
        if frontier.units.iter().any(|unit| unit.evaluation_started())
            || frontier.verified_snapshots != 0
            || frontier.verified_reports != 0
        {
            return refuse("R2_EVALUATION_BEFORE_PRODUCER_COMPLETION");
        }
        return Ok(assessment(next));
    }

    let mut next_evaluation = None;
    for (index, unit) in frontier.units.iter().copied().enumerate() {
        if next_evaluation.is_some() {
            if unit.evaluation_started() {
                return refuse("R2_EVALUATION_PREFIX_GAP");
            }
        } else if !unit.evaluation_closed {
            let next = if unit.evaluations_committed < unit.planned_evaluations {
                NextUnstarted::Evaluation {
                    unit: index + 1,
                    ordinal: unit.evaluations_committed + 1,
                }
            } else {
                NextUnstarted::EvaluationClosure { unit: index + 1 }
            };
            next_evaluation = Some(next);
        }
    }

    Ok(assessment(match next_evaluation {
        Some(next) => next,
        None if frontier.verified_reports > 0 => NextUnstarted::CompleteNoWork,
        None => NextUnstarted::SealOrReport,
    }))
}

pub(crate) fn decode_binary64(value: &crate::frontend::Json) -> Option<f64> {
    let hex = value.as_str()?;
    (hex.len() == 16).then_some(())?;
    let number = f64::from_bits(u64::from_str_radix(hex, 16).ok()?);
    (number.is_finite() && number.to_bits() != (-0.0_f64).to_bits()).then_some(number)
}

/// Decode only the value forms written by the native evidence renderer.
/// Callers check role-specific file bounds before reading and independently
/// compare the decoded record with its source-derived expected envelope.
pub(crate) fn decode_record(text: &str) -> Option<crate::frontend::Json> {
    let mut reader = RecordReader { rest: text };
    let value = reader.value(0)?;
    (reader.rest.is_empty() && value.render() == text).then_some(value)
}

struct RecordReader<'a> {
    rest: &'a str,
}

impl RecordReader<'_> {
    fn take(&mut self, prefix: &str) -> bool {
        if let Some(rest) = self.rest.strip_prefix(prefix) {
            self.rest = rest;
            true
        } else {
            false
        }
    }

    fn character(&mut self) -> Option<char> {
        let character = self.rest.chars().next()?;
        self.rest = &self.rest[character.len_utf8()..];
        Some(character)
    }

    fn string(&mut self) -> Option<String> {
        self.take("\"").then_some(())?;
        let mut value = String::new();
        loop {
            match self.character()? {
                '"' => return Some(value),
                '\\' => value.push(match self.character()? {
                    '"' => '"',
                    '\\' => '\\',
                    'n' => '\n',
                    'r' => '\r',
                    't' => '\t',
                    'b' => '\u{08}',
                    'f' => '\u{0c}',
                    'u' => {
                        let digits = self.rest.get(..4)?;
                        let code = u32::from_str_radix(digits, 16).ok()?;
                        self.rest = &self.rest[4..];
                        char::from_u32(code)?
                    }
                    _ => return None,
                }),
                character if character >= '\u{20}' => value.push(character),
                _ => return None,
            }
        }
    }

    fn value(&mut self, depth: usize) -> Option<crate::frontend::Json> {
        use crate::frontend::Json;
        (depth <= crate::identity::MAX_CANONICAL_DEPTH).then_some(())?;
        match self.rest.as_bytes().first()? {
            b'{' => {
                self.take("{");
                let mut fields = Vec::new();
                let mut names = std::collections::BTreeSet::new();
                if !self.take("}") {
                    loop {
                        let name = self.string()?;
                        (self.take(":") && names.insert(name.clone())).then_some(())?;
                        fields.push((name, self.value(depth + 1)?));
                        if self.take("}") {
                            break;
                        }
                        self.take(",").then_some(())?;
                    }
                }
                Some(Json::Object(fields))
            }
            b'[' => {
                self.take("[");
                let mut items = Vec::new();
                if !self.take("]") {
                    loop {
                        items.push(self.value(depth + 1)?);
                        if self.take("]") {
                            break;
                        }
                        self.take(",").then_some(())?;
                    }
                }
                Some(Json::Array(items))
            }
            b'"' => self.string().map(Json::String),
            b'n' => self.take("null").then_some(Json::Null),
            b't' => self.take("true").then_some(Json::Bool(true)),
            b'f' => self.take("false").then_some(Json::Bool(false)),
            b'0'..=b'9' => {
                let length = self.rest.bytes().take_while(u8::is_ascii_digit).count();
                let number = self.rest[..length].parse().ok()?;
                self.rest = &self.rest[length..];
                Some(Json::Number(number))
            }
            _ => None,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn original_record_decoder_refuses_duplicate_and_noncanonical_bytes() {
        let valid = "{\"a\":[0,true,false,null,{\"unicode\":\"λ\",\"line\":\"x\\ny\"}]}";
        assert_eq!(decode_record(valid).unwrap().render(), valid);
        for bad in [
            "{\"a\":0,\"a\":1}",
            "{\"a\":00}",
            "{\"a\":1.0}",
            "{\"a\":0,}",
            "{\"a\":0} ",
            "{\"a\":\"\\u0061\"}",
            "{\"a\":\"\\ud800\"}",
        ] {
            assert!(decode_record(bad).is_none(), "{bad}");
        }
        let too_deep = "[".repeat(crate::identity::MAX_CANONICAL_DEPTH + 1)
            + "0"
            + &"]".repeat(crate::identity::MAX_CANONICAL_DEPTH + 1);
        assert!(decode_record(&too_deep).is_none());
    }

    fn unit() -> UnitCut {
        UnitCut {
            planned_consumers: 2,
            generator_committed: true,
            consumers_committed: 2,
            producer_reconciled: true,
            planned_evaluations: 2,
            evaluations_committed: 2,
            evaluation_closed: true,
        }
    }

    fn original() -> OriginalFrontier {
        OriginalFrontier {
            units: vec![unit(), unit()],
            uncommitted_original_begin: false,
            uncommitted_original_candidate: false,
            verified_snapshots: 1,
            verified_reports: 1,
        }
    }

    #[test]
    fn complete_original_never_dispatches_or_rewrites() {
        let result = assess(&original()).unwrap();
        assert_eq!(result.next_unstarted, NextUnstarted::CompleteNoWork);
        assert!(!result.dispatch_authorized);
        assert!(!result.recovery_writer_authorized);
        assert_eq!(result.new_rng_words, 0);
        assert_eq!(result.new_scientific_invocations, 0);
    }

    #[test]
    fn any_uncommitted_original_attempt_fails_closed() {
        let mut f = original();
        f.uncommitted_original_begin = true;
        assert_eq!(
            assess(&f).unwrap_err().code,
            "R2_ORIGINAL_ATTEMPT_UNRESOLVED"
        );
        f.uncommitted_original_begin = false;
        f.uncommitted_original_candidate = true;
        assert_eq!(
            assess(&f).unwrap_err().code,
            "R2_ORIGINAL_ATTEMPT_UNRESOLVED"
        );
    }

    #[test]
    fn returns_exact_next_unstarted_producer_slot_only() {
        let mut f = original();
        f.units[1] = UnitCut {
            generator_committed: false,
            consumers_committed: 0,
            producer_reconciled: false,
            planned_evaluations: 2,
            evaluations_committed: 0,
            evaluation_closed: false,
            planned_consumers: 2,
        };
        f.units[0].evaluations_committed = 0;
        f.units[0].evaluation_closed = false;
        f.verified_snapshots = 0;
        f.verified_reports = 0;
        assert_eq!(
            assess(&f).unwrap().next_unstarted,
            NextUnstarted::Generator { unit: 2 }
        );
        f.units[1].generator_committed = true;
        f.units[1].consumers_committed = 1;
        assert_eq!(
            assess(&f).unwrap().next_unstarted,
            NextUnstarted::Consumer {
                unit: 2,
                ordinal: 2
            }
        );
        f.units[1].consumers_committed = 2;
        assert_eq!(
            assess(&f).unwrap().next_unstarted,
            NextUnstarted::ProducerReconciliation { unit: 2 }
        );
    }

    #[test]
    fn producer_gap_and_premature_evaluation_refuse() {
        let mut f = original();
        f.units[0].producer_reconciled = false;
        assert_eq!(assess(&f).unwrap_err().code, "R2_PRODUCER_PREFIX_GAP");
        f.units[1] = UnitCut {
            planned_consumers: 2,
            generator_committed: false,
            consumers_committed: 0,
            producer_reconciled: false,
            planned_evaluations: 2,
            evaluations_committed: 0,
            evaluation_closed: false,
        };
        assert_eq!(
            assess(&f).unwrap_err().code,
            "R2_EVALUATION_BEFORE_PRODUCER_COMPLETION"
        );
    }

    #[test]
    fn evaluation_prefix_advances_without_recounting_commits() {
        let mut f = original();
        f.verified_reports = 0;
        f.verified_snapshots = 0;
        f.units[1].evaluations_committed = 1;
        f.units[1].evaluation_closed = false;
        assert_eq!(
            assess(&f).unwrap().next_unstarted,
            NextUnstarted::Evaluation {
                unit: 2,
                ordinal: 2
            }
        );
        f.units[1].evaluations_committed = 2;
        assert_eq!(
            assess(&f).unwrap().next_unstarted,
            NextUnstarted::EvaluationClosure { unit: 2 }
        );
        f.units[1].evaluation_closed = true;
        assert_eq!(
            assess(&f).unwrap().next_unstarted,
            NextUnstarted::SealOrReport
        );
    }

    #[test]
    fn impossible_counts_and_historical_gaps_refuse() {
        let mut f = original();
        f.units[0].consumers_committed = 3;
        assert_eq!(
            assess(&f).unwrap_err().code,
            "R2_IMPOSSIBLE_COMMIT_FRONTIER"
        );
        f = original();
        f.units[0].evaluation_closed = false;
        f.units[0].evaluations_committed = 1;
        assert_eq!(assess(&f).unwrap_err().code, "R2_EVALUATION_PREFIX_GAP");
        f = original();
        f.verified_reports = 2;
        assert_eq!(assess(&f).unwrap_err().code, "R2_SNAPSHOT_REPORT_ORDER");
    }

    #[test]
    fn no_unit_or_overlong_original_roster_is_admitted() {
        let mut f = original();
        f.units.clear();
        assert_eq!(assess(&f).unwrap_err().code, "R2_UNIT_ROSTER");
        f.units = vec![unit(); crate::serial::MAX_UNITS + 1];
        assert_eq!(assess(&f).unwrap_err().code, "R2_UNIT_ROSTER");
    }
}
