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
