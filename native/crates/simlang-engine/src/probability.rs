//! Bounded scalar law descriptors shared by source checking, allocation and invocation.
use crate::{exact::Exact, frontend::Json, realization, rng};

pub(crate) const POINT_CONTRACT: &str = "point-mass-scalar-zero-word-r1";
pub(crate) const BERNOULLI_ENDPOINT_CONTRACT: &str = "bernoulli-exact-endpoint-zero-word-r1";
const BERNOULLI_GRID_CONTRACT: &str = "bernoulli-strict-represented-grid-one-word-r1";

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) enum Family {
    PointMass,
    Bernoulli,
}

impl Family {
    pub(crate) fn named(name: &str) -> Option<Self> {
        match name {
            "PointMass" => Some(Self::PointMass),
            "Bernoulli" => Some(Self::Bernoulli),
            _ => None,
        }
    }
    pub(crate) fn name(self) -> &'static str {
        match self {
            Self::PointMass => "PointMass",
            Self::Bernoulli => "Bernoulli",
        }
    }
    pub(crate) fn parameter(self) -> &'static str {
        match self {
            Self::PointMass => "x",
            Self::Bernoulli => "p",
        }
    }
    pub(crate) fn operation(self) -> &'static str {
        match self {
            Self::PointMass => "PointMass.sample",
            Self::Bernoulli => "Bernoulli.sample",
        }
    }
    pub(crate) fn result_domain(self) -> &'static str {
        match self {
            Self::PointMass => "Real",
            Self::Bernoulli => "Natural",
        }
    }
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub(crate) struct ScalarLaw {
    pub(crate) family: Family,
    parameter: Exact,
}

impl ScalarLaw {
    pub(crate) fn new(family: Family, parameter: Exact) -> Result<Self, &'static str> {
        if family == Family::Bernoulli {
            let n = parameter.numerator();
            let d = parameter.denominator();
            if n < 0 || n > d {
                return Err("LAW_PARAMETER_DOMAIN");
            }
            if n > 0 && n < d {
                let p = realization::exact_to_binary64(&parameter);
                if !(p > 0.0 && p < 1.0) {
                    return Err("LAW_PARAMETER_UNRESOLVED");
                }
            }
        }
        Ok(Self { family, parameter })
    }
    pub(crate) fn decode(generator: &Json) -> Option<Self> {
        let family = Family::named(generator.get("law")?.as_str()?)?;
        let parameter = Exact::parse(generator.get(family.parameter())?.as_str()?).ok()?;
        let law = Self::new(family, parameter).ok()?;
        (generator.get("law_revision")?.as_str()? == "r1"
            && generator.get("sampler_profile")?.as_str()? == law.contract()
            && generator.get("represented_parameter")?.as_str()? == law.represented_bits())
        .then_some(law)
    }
    pub(crate) fn contract(&self) -> &'static str {
        match (self.family, self.words_per_observation()) {
            (Family::PointMass, _) => POINT_CONTRACT,
            (Family::Bernoulli, 0) => BERNOULLI_ENDPOINT_CONTRACT,
            (Family::Bernoulli, _) => BERNOULLI_GRID_CONTRACT,
        }
    }
    pub(crate) fn words_per_observation(&self) -> usize {
        usize::from(self.family == Family::Bernoulli && !self.parameter.is_integer())
    }
    pub(crate) fn represented(&self) -> f64 {
        realization::exact_to_binary64(&self.parameter)
    }
    pub(crate) fn represented_bits(&self) -> String {
        format!("{:016x}", self.represented().to_bits())
    }
    pub(crate) fn law_json(&self) -> Json {
        Json::object(vec![
            ("kind", Json::string("law")),
            ("name", Json::string(self.family.name())),
            ("revision", Json::string("r1")),
            ("source_parameter", Json::string(self.parameter.canonical())),
            (
                "represented_parameter",
                Json::string(self.represented_bits()),
            ),
            (
                "evaluation_profile",
                Json::string("represented-atom-query-r1"),
            ),
        ])
    }
    pub(crate) fn decode_value(json: &Json) -> Option<Self> {
        let family = Family::named(json.get("name")?.as_str()?)?;
        let exact = Exact::parse(json.get("source_parameter")?.as_str()?).ok()?;
        let law = Self::new(family, exact).ok()?;
        (law.law_json() == *json).then_some(law)
    }
    pub(crate) fn mean(&self) -> f64 {
        self.represented()
    }
    pub(crate) fn variance(&self) -> f64 {
        match self.family {
            Family::PointMass => 0.0,
            Family::Bernoulli => self.represented() * (1.0 - self.represented()),
        }
    }
    pub(crate) fn mass_or_cdf(&self, threshold: &Exact, mass: bool) -> Result<f64, &'static str> {
        let x = realization::exact_to_binary64(threshold);
        let p = self.represented();
        match self.family {
            Family::PointMass => {
                if x == p && threshold != &self.parameter {
                    return Err("LAW_COMPARISON_UNRESOLVED");
                }
                Ok(if (mass && x == p) || (!mass && x >= p) {
                    1.0
                } else {
                    0.0
                })
            }
            Family::Bernoulli => {
                if (x == 0.0 || x == 1.0) && !threshold.is_integer() {
                    return Err("LAW_COMPARISON_UNRESOLVED");
                }
                Ok(if mass {
                    if x == 0.0 {
                        1.0 - p
                    } else if x == 1.0 {
                        p
                    } else {
                        0.0
                    }
                } else if x < 0.0 {
                    0.0
                } else if x < 1.0 {
                    1.0 - p
                } else {
                    1.0
                })
            }
        }
    }
    pub(crate) fn quantile(&self, probability: &Exact) -> Result<f64, &'static str> {
        let u = realization::exact_to_binary64(probability);
        if !(u > 0.0 && u < 1.0) {
            return Err("FINITE_INTERIOR_QUANTILE");
        }
        if self.family == Family::PointMass {
            return Ok(self.represented());
        }
        // For Bernoulli evaluate u + p <= 1 on the represented operands.
        // If rounded addition lands on the discontinuity, TwoSum recovers
        // the exact sign of the IEEE binary64 addition residual.
        let p = self.represented();
        let sum = u + p;
        let y = sum - u;
        let residual = (u - (sum - y)) + (p - y);
        Ok(if sum > 1.0 || (sum == 1.0 && residual > 0.0) {
            1.0
        } else {
            0.0
        })
    }

    pub(crate) fn sample(&self, numerator: Option<u32>) -> Result<f64, &'static str> {
        match (self.words_per_observation(), numerator) {
            (0, None) => Ok(self.represented()),
            (1, Some(word)) if (1..=rng::MODULI[0]).contains(&word) => {
                Ok(if grid_success(word, self.represented()) {
                    1.0
                } else {
                    0.0
                })
            }
            _ => Err("LAW_PRIMITIVE_SPAN"),
        }
    }
}

// Compare k/(m + 1) < p in integer arithmetic, with p exactly its
// represented binary64 value. Strictness at equality matches the R rule.
fn grid_success(word: u32, p: f64) -> bool {
    let bits = p.to_bits();
    let exponent = ((bits >> 52) & 0x7ff) as u32;
    let shift = 1075 - exponent;
    if shift >= 85 {
        return false;
    }
    // The early return also excludes subnormal probabilities. The product
    // fits in 85 bits and the shifted 32-bit word fits in 117 bits.
    let significand = (bits & ((1u64 << 52) - 1)) | (1u64 << 52);
    ((word as u128) << shift) < u128::from(significand) * (u128::from(rng::MODULI[0]) + 1)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn scalar_endpoint_and_represented_grid_preserve_exact_primitive_counts() {
        let atom = ScalarLaw::new(Family::PointMass, Exact::parse("-5/4").unwrap()).unwrap();
        assert_eq!(atom.words_per_observation(), 0);
        assert_eq!(atom.sample(None), Ok(-1.25));
        assert_eq!(atom.sample(Some(1)), Err("LAW_PRIMITIVE_SPAN"));
        for p in [0, 1] {
            let endpoint = ScalarLaw::new(Family::Bernoulli, Exact::integer(p).unwrap()).unwrap();
            assert_eq!(endpoint.words_per_observation(), 0);
            assert_eq!(endpoint.sample(None), Ok(f64::from(p as u32)));
        }
        let half = ScalarLaw::new(Family::Bernoulli, Exact::parse("1/2").unwrap()).unwrap();
        assert_eq!(half.words_per_observation(), 1);
        let boundary = rng::MODULI[0].div_ceil(2);
        assert_eq!(half.sample(Some(boundary - 1)), Ok(1.0));
        assert_eq!(half.sample(Some(boundary)), Ok(0.0));
        assert_eq!(half.sample(None), Err("LAW_PRIMITIVE_SPAN"));
        assert_eq!(half.sample(Some(0)), Err("LAW_PRIMITIVE_SPAN"));
    }

    #[test]
    fn represented_atom_queries_preserve_support_and_do_not_promote_a_rounded_tie() {
        let atom = ScalarLaw::new(Family::PointMass, Exact::parse("1/2").unwrap()).unwrap();
        let almost_atom = Exact::parse("0.500000000000000001").unwrap();
        assert_eq!(
            atom.mass_or_cdf(&almost_atom, true),
            Err("LAW_COMPARISON_UNRESOLVED")
        );
        assert_eq!(
            atom.mass_or_cdf(&Exact::parse("1/2").unwrap(), false),
            Ok(1.0)
        );
        let law = ScalarLaw::new(Family::Bernoulli, Exact::parse("1/4").unwrap()).unwrap();
        assert_eq!(law.quantile(&Exact::parse("3/4").unwrap()), Ok(0.0));
        assert_eq!(
            law.quantile(&Exact::parse("0.7500000000000001").unwrap()),
            Ok(1.0)
        );
        assert_eq!(law.variance(), 0.1875);
        assert_eq!(ScalarLaw::decode_value(&law.law_json()), Some(law));
    }

    #[test]
    fn a_rounded_endpoint_does_not_justify_zero_primitive_effects() {
        let almost_one = Exact::parse("0.999999999999999999").unwrap();
        assert_eq!(
            ScalarLaw::new(Family::Bernoulli, almost_one),
            Err("LAW_PARAMETER_UNRESOLVED")
        );
        assert_eq!(
            ScalarLaw::new(Family::Bernoulli, Exact::integer(2).unwrap()),
            Err("LAW_PARAMETER_DOMAIN")
        );
    }
}
