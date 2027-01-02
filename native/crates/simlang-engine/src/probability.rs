//! Bounded scalar law descriptors shared by source checking, allocation and invocation.
use crate::{
    discrete::{DiscreteTable, Shape},
    exact::Exact,
    frontend::Json,
    realization, rng,
};
use std::cell::OnceCell;

pub(crate) const POINT_CONTRACT: &str = "point-mass-scalar-zero-word-r1";
pub(crate) const BERNOULLI_ENDPOINT_CONTRACT: &str = "bernoulli-exact-endpoint-zero-word-r1";
const BINOMIAL_ENDPOINT: &str = "binomial-exact-degenerate-zero-word-r1";
const POISSON_ENDPOINT: &str = "poisson-exact-zero-rate-zero-word-r1";
const BINOMIAL_INVERSE: &str = "binomial-bounded-cdf-inverse-one-word-r1";
const POISSON_INVERSE: &str = "poisson-bounded-cdf-inverse-one-word-r1";
const BERNOULLI_GRID_CONTRACT: &str = "bernoulli-strict-represented-grid-one-word-r1";

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) enum Family {
    PointMass,
    Bernoulli,
    Binomial,
    Poisson,
}

impl Family {
    pub(crate) fn named(name: &str) -> Option<Self> {
        match name {
            "PointMass" => Some(Self::PointMass),
            "Bernoulli" => Some(Self::Bernoulli),
            "Binomial" => Some(Self::Binomial),
            "Poisson" => Some(Self::Poisson),
            _ => None,
        }
    }
    pub(crate) fn name(self) -> &'static str {
        match self {
            Self::PointMass => "PointMass",
            Self::Bernoulli => "Bernoulli",
            Self::Binomial => "Binomial",
            Self::Poisson => "Poisson",
        }
    }
    pub(crate) fn parameters(self) -> &'static [&'static str] {
        match self {
            Self::PointMass => &["x"],
            Self::Bernoulli => &["p"],
            Self::Binomial => &["n", "p"],
            Self::Poisson => &["rate"],
        }
    }
    pub(crate) fn operation(self) -> &'static str {
        match self {
            Self::PointMass => "PointMass.sample",
            Self::Bernoulli => "Bernoulli.sample",
            Self::Binomial => "Binomial.sample",
            Self::Poisson => "Poisson.sample",
        }
    }
    pub(crate) fn result_domain(self) -> &'static str {
        match self {
            Self::PointMass => "Real",
            Self::Bernoulli | Self::Binomial | Self::Poisson => "Natural",
        }
    }
}

pub(crate) fn zero_word_contract(contract: &str) -> bool {
    matches!(
        contract,
        POINT_CONTRACT | BERNOULLI_ENDPOINT_CONTRACT | BINOMIAL_ENDPOINT | POISSON_ENDPOINT
    )
}

#[derive(Clone, Debug)]
pub(crate) struct ScalarLaw {
    pub(crate) family: Family,
    parameters: Vec<Exact>,
    table: OnceCell<DiscreteTable>,
}
impl PartialEq for ScalarLaw {
    fn eq(&self, other: &Self) -> bool {
        self.family == other.family && self.parameters == other.parameters
    }
}
impl Eq for ScalarLaw {}

impl ScalarLaw {
    pub(crate) fn new(family: Family, parameters: Vec<Exact>) -> Result<Self, &'static str> {
        if parameters.len() != family.parameters().len() {
            return Err("LAW_PARAMETER_TYPE");
        }
        if matches!(family, Family::Bernoulli | Family::Binomial) {
            let parameter = parameters.last().expect("registered probability");
            let n = parameter.numerator();
            let d = parameter.denominator();
            if n < 0 || n > d {
                return Err("LAW_PARAMETER_DOMAIN");
            }
            if n > 0 && n < d {
                let p = realization::exact_to_binary64(parameter);
                if !(p > 0.0 && p < 1.0) {
                    return Err("LAW_PARAMETER_UNRESOLVED");
                }
            }
        }
        if family == Family::Binomial {
            let count = parameters[0].to_u64().ok_or("LAW_PARAMETER_DOMAIN")?;
            if count > 4096 {
                return Err("LAW_PARAMETER_UNRESOLVED");
            }
        }
        if family == Family::Poisson {
            let rate = &parameters[0];
            if !rate.is_nonnegative() {
                return Err("LAW_PARAMETER_DOMAIN");
            }
            let minimum = Exact::new(1, 1 << 30).expect("registered rate lower bound");
            let maximum = Exact::integer(1024).expect("registered rate upper bound");
            if rate.is_positive()
                && (!realization::exact_positive_range(rate, &minimum, &maximum)
                    || !(2_f64.powi(-30)..=1024.0).contains(&realization::exact_to_binary64(rate)))
            {
                return Err("LAW_PARAMETER_UNRESOLVED");
            }
        }
        Ok(Self {
            family,
            parameters,
            table: OnceCell::new(),
        })
    }
    fn atom_profile(&self) -> bool {
        matches!(self.family, Family::PointMass | Family::Bernoulli)
    }
    pub(crate) fn decode(generator: &Json) -> Option<Self> {
        let family = Family::named(generator.get("law")?.as_str()?)?;
        let parameters = family
            .parameters()
            .iter()
            .map(|name| Exact::parse(generator.get(name)?.as_str()?).ok())
            .collect::<Option<Vec<_>>>()?;
        let law = Self::new(family, parameters).ok()?;
        (generator.get("law_revision")?.as_str()? == "r1"
            && generator.get("sampler_profile")?.as_str()? == law.contract()
            && generator.get("represented_parameter")? == &law.represented_json())
            .then_some(law)
    }
    pub(crate) fn contract(&self) -> &'static str {
        match (self.family, self.words_per_observation()) {
            (Family::PointMass, _) => POINT_CONTRACT,
            (Family::Bernoulli, 0) => BERNOULLI_ENDPOINT_CONTRACT,
            (Family::Bernoulli, _) => BERNOULLI_GRID_CONTRACT,
            (Family::Binomial, 0) => BINOMIAL_ENDPOINT,
            (Family::Binomial, _) => BINOMIAL_INVERSE,
            (Family::Poisson, 0) => POISSON_ENDPOINT,
            (Family::Poisson, _) => POISSON_INVERSE,
        }
    }
    pub(crate) fn words_per_observation(&self) -> usize {
        usize::from(self.atom().is_none())
    }
    fn atom(&self) -> Option<f64> {
        match self.family {
            Family::PointMass => Some(self.last()),
            Family::Bernoulli if self.parameters[0].is_integer() => Some(self.last()),
            Family::Binomial if self.count() == 0 => Some(0.0),
            Family::Binomial if self.parameters[1].is_integer() => {
                Some(f64::from(self.count()) * self.last())
            }
            Family::Poisson if !self.parameters[0].is_positive() => Some(0.0),
            _ => None,
        }
    }
    fn count(&self) -> u32 {
        self.parameters[0].to_u64().expect("validated trial count") as u32
    }
    fn last(&self) -> f64 {
        realization::exact_to_binary64(self.parameters.last().expect("registered parameter"))
    }
    pub(crate) fn represented_json(&self) -> Json {
        if self.atom_profile() {
            return Json::string(format!("{:016x}", self.last().to_bits()));
        }
        Json::object(
            self.family
                .parameters()
                .iter()
                .zip(&self.parameters)
                .map(|(name, value)| {
                    (
                        *name,
                        Json::string(format!(
                            "{:016x}",
                            realization::exact_to_binary64(value).to_bits()
                        )),
                    )
                })
                .collect(),
        )
    }
    pub(crate) fn law_json(&self) -> Json {
        let source = if self.atom_profile() {
            Json::string(self.parameters[0].canonical())
        } else {
            Json::object(
                self.family
                    .parameters()
                    .iter()
                    .zip(&self.parameters)
                    .map(|(name, value)| (*name, Json::string(value.canonical())))
                    .collect(),
            )
        };
        Json::object(vec![
            ("kind", Json::string("law")),
            ("name", Json::string(self.family.name())),
            ("revision", Json::string("r1")),
            ("source_parameter", source),
            ("represented_parameter", self.represented_json()),
            (
                "evaluation_profile",
                Json::string(if self.atom_profile() {
                    "represented-atom-query-r1"
                } else {
                    "bounded-discrete-cdf-query-r1"
                }),
            ),
        ])
    }
    pub(crate) fn decode_value(json: &Json) -> Option<Self> {
        let family = Family::named(json.get("name")?.as_str()?)?;
        let source = json.get("source_parameter")?;
        let parameters = if matches!(family, Family::PointMass | Family::Bernoulli) {
            vec![Exact::parse(source.as_str()?).ok()?]
        } else {
            family
                .parameters()
                .iter()
                .map(|name| Exact::parse(source.get(name)?.as_str()?).ok())
                .collect::<Option<Vec<_>>>()?
        };
        let law = Self::new(family, parameters).ok()?;
        (law.law_json() == *json).then_some(law)
    }
    fn discrete(&self) -> &DiscreteTable {
        self.table.get_or_init(|| {
            DiscreteTable::new(match self.family {
                Family::Binomial => Shape::Binomial {
                    count: self.count(),
                    probability: self.last(),
                },
                Family::Poisson => Shape::Poisson { rate: self.last() },
                _ => unreachable!("only nondegenerate Binomial and Poisson require a table"),
            })
        })
    }
    pub(crate) fn mean(&self) -> f64 {
        if self.family == Family::Binomial {
            f64::from(self.count()) * self.last()
        } else {
            self.last()
        }
    }
    pub(crate) fn variance(&self) -> f64 {
        match self.family {
            Family::PointMass => 0.0,
            Family::Bernoulli | Family::Binomial => self.mean() * (1.0 - self.last()),
            Family::Poisson => self.last(),
        }
    }
    pub(crate) fn mass_or_cdf(&self, threshold: &Exact, mass: bool) -> Result<f64, &'static str> {
        let x = realization::exact_to_binary64(threshold);
        let p = self.last();
        match self.family {
            Family::PointMass => {
                if x == p && threshold != &self.parameters[0] {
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
            Family::Binomial | Family::Poisson => {
                if !threshold.is_nonnegative() || mass && !threshold.is_integer() {
                    return Ok(0.0);
                }
                let floor = threshold.numerator() / threshold.denominator();
                let index = usize::try_from(floor).unwrap_or(usize::MAX);
                if let Some(atom) = self.atom() {
                    let point = atom as usize;
                    return Ok(f64::from(if mass {
                        point == index
                    } else {
                        point <= index
                    }));
                }
                if mass {
                    self.discrete().mass(index)
                } else {
                    self.discrete().cdf(index)
                }
            }
        }
    }
    pub(crate) fn quantile(&self, probability: &Exact) -> Result<f64, &'static str> {
        let u = realization::exact_to_binary64(probability);
        if !(u > 0.0 && u < 1.0) {
            return Err("FINITE_INTERIOR_QUANTILE");
        }
        if let Some(point) = self.atom() {
            return Ok(point);
        }
        if matches!(self.family, Family::Binomial | Family::Poisson) {
            if self.family == Family::Binomial
                && self.last() == 0.5
                && u == 0.5
                && self.count() % 2 == 1
            {
                return Ok(f64::from(self.count() / 2));
            }
            return self.discrete().inverse(u, false);
        }
        // For Bernoulli evaluate u + p <= 1 on the represented operands.
        // If rounded addition lands on the discontinuity, TwoSum recovers
        // the exact sign of the IEEE binary64 addition residual.
        let p = self.last();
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
            (0, None) => self.atom().ok_or("LAW_PRIMITIVE_SPAN"),
            (1, Some(word)) if (1..=rng::MODULI[0]).contains(&word) => {
                if self.family == Family::Bernoulli {
                    return Ok(f64::from(grid_success(word, self.last())));
                }
                let uniform = f64::from(word) * f64::from_bits(rng::UNIFORM_MULTIPLIER_BITS);
                self.discrete().inverse(uniform, true)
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
    fn single_law(family: Family, parameter: Exact) -> Result<ScalarLaw, &'static str> {
        ScalarLaw::new(family, vec![parameter])
    }

    #[test]
    fn scalar_endpoint_and_represented_grid_preserve_exact_primitive_counts() {
        let atom = single_law(Family::PointMass, Exact::parse("-5/4").unwrap()).unwrap();
        assert_eq!(atom.words_per_observation(), 0);
        assert_eq!(atom.sample(None), Ok(-1.25));
        assert_eq!(atom.sample(Some(1)), Err("LAW_PRIMITIVE_SPAN"));
        for p in [0, 1] {
            let endpoint = single_law(Family::Bernoulli, Exact::integer(p).unwrap()).unwrap();
            assert_eq!(endpoint.words_per_observation(), 0);
            assert_eq!(endpoint.sample(None), Ok(f64::from(p as u32)));
        }
        let half = single_law(Family::Bernoulli, Exact::parse("1/2").unwrap()).unwrap();
        assert_eq!(half.words_per_observation(), 1);
        let boundary = rng::MODULI[0].div_ceil(2);
        assert_eq!(half.sample(Some(boundary - 1)), Ok(1.0));
        assert_eq!(half.sample(Some(boundary)), Ok(0.0));
        assert_eq!(half.sample(None), Err("LAW_PRIMITIVE_SPAN"));
        assert_eq!(half.sample(Some(0)), Err("LAW_PRIMITIVE_SPAN"));
    }

    #[test]
    fn represented_atom_queries_preserve_support_and_do_not_promote_a_rounded_tie() {
        let atom = single_law(Family::PointMass, Exact::parse("1/2").unwrap()).unwrap();
        let almost_atom = Exact::parse("0.500000000000000001").unwrap();
        assert_eq!(
            atom.mass_or_cdf(&almost_atom, true),
            Err("LAW_COMPARISON_UNRESOLVED")
        );
        assert_eq!(
            atom.mass_or_cdf(&Exact::parse("1/2").unwrap(), false),
            Ok(1.0)
        );
        let law = single_law(Family::Bernoulli, Exact::parse("1/4").unwrap()).unwrap();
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
            single_law(Family::Bernoulli, almost_one),
            Err("LAW_PARAMETER_UNRESOLVED")
        );
        assert_eq!(
            single_law(Family::Bernoulli, Exact::integer(2).unwrap()),
            Err("LAW_PARAMETER_DOMAIN")
        );
    }
}
