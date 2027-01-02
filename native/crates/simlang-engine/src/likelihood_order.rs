//! Outward enclosures for the registered balanced two-group Poisson deviance.

// Qualified by the independent rational Normal-integral comparison.
const CRITICAL_LOWER: f64 = 3.841_458_820_694_10;
const CRITICAL_UPPER: f64 = 3.841_458_820_694_15;

/// Bounds on the exact normalized deviance of the matched, bounded fits.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct PoissonLikelihoodBounds {
    lower: f64,
    upper: f64,
}

impl PoissonLikelihoodBounds {
    fn exact(value: f64) -> Self {
        Self {
            lower: value,
            upper: value,
        }
    }

    fn sum(self, right: Self) -> Self {
        Self {
            lower: (self.lower + right.lower).next_down().max(0.0),
            upper: (self.upper + right.upper).next_up(),
        }
    }

    fn product(self, right: Self) -> Self {
        Self {
            lower: (self.lower * right.lower).next_down().max(0.0),
            upper: (self.upper * right.upper).next_up(),
        }
    }

    fn quotient(self, denominator: Self) -> Self {
        Self {
            lower: (self.lower / denominator.upper).next_down().max(0.0),
            upper: (self.upper / denominator.lower).next_up(),
        }
    }

    pub fn endpoints(self) -> [f64; 2] {
        [self.lower, self.upper]
    }

    /// Exact threshold ordering where the enclosure proves it.
    pub fn decision(self) -> Option<bool> {
        if self.lower.is_finite()
            && self.upper.is_finite()
            && self.lower >= 0.0
            && self.lower <= self.upper
        {
            if self.lower > CRITICAL_UPPER {
                return Some(true);
            }
            if self.upper <= CRITICAL_LOWER {
                return Some(false);
            }
        }
        None
    }
}

pub(crate) fn deviance_bounds(left: u64, right: u64) -> PoissonLikelihoodBounds {
    if left == right {
        return PoissonLikelihoodBounds::exact(0.0);
    }
    let total = PoissonLikelihoodBounds::exact((left + right) as f64);
    let delta = PoissonLikelihoodBounds::exact(left.abs_diff(right) as f64).quotient(total);
    let squared = delta.product(delta);
    let mut sum = PoissonLikelihoodBounds::exact(0.0);
    let mut power = squared;
    for k in 1..=32 {
        let even = 2 * k;
        let divisor = PoissonLikelihoodBounds::exact((even * (even - 1)) as f64);
        sum = sum.sum(power.quotient(divisor));
        power = power.product(squared);
    }
    let one_minus_squared = PoissonLikelihoodBounds {
        lower: (1.0 - squared.upper).next_down(),
        upper: (1.0 - squared.lower).next_up(),
    };
    let remaining =
        power.quotient(PoissonLikelihoodBounds::exact((66 * 65) as f64).product(one_minus_squared));
    let series = PoissonLikelihoodBounds {
        lower: sum.lower,
        upper: sum.sum(remaining).upper,
    };
    series
        .product(PoissonLikelihoodBounds::exact(2.0))
        .product(total)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn near_cutoff_and_overlap_keep_the_registered_strict_order() {
        assert_eq!(deviance_bounds(40393, 40952).decision(), Some(false));
        assert_eq!(deviance_bounds(31645, 32140).decision(), Some(true));
        assert_eq!(deviance_bounds(81919, 81920).decision(), Some(false));
        assert_eq!(deviance_bounds(1, 81920).decision(), Some(true));
        assert_eq!(
            deviance_bounds(4096, 4096),
            PoissonLikelihoodBounds::exact(0.0)
        );
        assert_eq!(
            PoissonLikelihoodBounds {
                lower: CRITICAL_LOWER,
                upper: CRITICAL_UPPER,
            }
            .decision(),
            None
        );
        assert_eq!(
            PoissonLikelihoodBounds::exact(CRITICAL_UPPER).decision(),
            None
        );
        assert_eq!(
            PoissonLikelihoodBounds::exact(CRITICAL_LOWER).decision(),
            Some(false)
        );
        assert_eq!(
            PoissonLikelihoodBounds {
                lower: 5.0,
                upper: 4.0
            }
            .decision(),
            None
        );
    }
}
