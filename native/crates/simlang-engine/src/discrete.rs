//! Certified discrete CDF comparisons for bounded represented Binomial and Poisson laws.
//! Recurrences use nonnegative weights relative to a near-mode pivot of weight one.
//! Arithmetic is outward-rounded on the qualified IEEE binary64 platform.

#[derive(Clone, Copy, Debug)]
pub(crate) enum Shape {
    Binomial { count: u32, probability: f64 },
    Poisson { rate: f64 },
}

#[derive(Clone, Copy, Debug)]
struct Bound {
    low: f64,
    high: f64,
}
impl Bound {
    const ZERO: Self = Self::point(0.0);
    const ONE: Self = Self::point(1.0);

    const fn point(value: f64) -> Self {
        Self {
            low: value,
            high: value,
        }
    }
    fn rounded(low: f64, high: f64) -> Self {
        Self {
            low: low.next_down().max(0.0),
            high: high.next_up(),
        }
    }
    fn add(self, rhs: Self) -> Self {
        if self.high == 0.0 {
            return rhs;
        }
        if rhs.high == 0.0 {
            return self;
        }
        Self::rounded(self.low + rhs.low, self.high + rhs.high)
    }
    fn mul(self, rhs: Self) -> Self {
        Self::rounded(self.low * rhs.low, self.high * rhs.high)
    }
    fn div(self, rhs: Self) -> Self {
        Self::rounded(self.low / rhs.high, self.high / rhs.low)
    }
    fn complement(self) -> Self {
        Self::rounded(1.0 - self.high, 1.0 - self.low)
    }
    fn value(self) -> Result<f64, &'static str> {
        if self.low == self.high {
            return Ok(self.low);
        }
        // Withhold unresolvable positive underflow and excessively broad
        // represented results. Consequential quantile decisions use bounds.
        if self.low == 0.0 || self.high - self.low > self.low * 1e-10 {
            return Err("DISCRETE_PROBABILITY_UNRESOLVED");
        }
        Ok(self.low + (self.high - self.low) / 2.0)
    }
}

#[derive(Clone, Debug)]
pub(crate) struct DiscreteTable {
    weights: Vec<Bound>,
    prefix: Vec<Bound>,
    suffix: Vec<Bound>,
    tail: Bound,
}

impl DiscreteTable {
    pub(crate) fn new(shape: Shape) -> Self {
        let (pivot, last) = match shape {
            Shape::Binomial { count, probability } => (
                ((f64::from(count) + 1.0) * probability).floor() as u32,
                count,
            ),
            Shape::Poisson { rate } => (rate.floor() as u32, 4096),
        };
        // The pivot need only be close to a mode, including when the rounded
        // product crosses an integer. Every subsequent weight is relative to it.
        let pivot = pivot.min(last);
        let (up, down) = match shape {
            Shape::Binomial { probability, .. } => {
                let p = Bound::point(probability);
                let q = p.complement();
                (p.div(q), q.div(p))
            }
            Shape::Poisson { rate } => (Bound::point(rate), Bound::ONE.div(Bound::point(rate))),
        };
        let mut weights = vec![Bound::ZERO; last as usize + 1];
        weights[pivot as usize] = Bound::ONE;
        for index in (1..=pivot).rev() {
            let k = Bound::point(f64::from(index));
            let ratio = match shape {
                Shape::Binomial { count, .. } => {
                    k.div(Bound::point(f64::from(count - index + 1))).mul(down)
                }
                Shape::Poisson { .. } => k.mul(down),
            };
            weights[index as usize - 1] = weights[index as usize].mul(ratio);
        }
        for index in pivot..last {
            let next = Bound::point(f64::from(index + 1));
            let ratio = match shape {
                Shape::Binomial { count, .. } => {
                    Bound::point(f64::from(count - index)).div(next).mul(up)
                }
                Shape::Poisson { .. } => up.div(next),
            };
            weights[index as usize + 1] = weights[index as usize].mul(ratio);
        }
        let tail = match shape {
            Shape::Binomial { .. } => Bound::ZERO,
            Shape::Poisson { .. } => {
                // The unrepresented upper sequence is at most w_last r/(1-r),
                // where each successive weight ratio is <= r = rate/(last+1).
                let r = up.div(Bound::point(f64::from(last + 1)));
                Bound {
                    low: 0.0,
                    high: weights[last as usize].mul(r).div(r.complement()).high,
                }
            }
        };
        let mut prefix = Vec::with_capacity(weights.len() + 1);
        prefix.push(Bound::ZERO);
        for weight in &weights {
            prefix.push(prefix.last().expect("initial zero").add(*weight));
        }
        let mut suffix = vec![tail; weights.len() + 1];
        for (k, weight) in weights.iter().enumerate().rev() {
            suffix[k] = suffix[k + 1].add(*weight);
        }
        Self {
            weights,
            prefix,
            suffix,
            tail,
        }
    }

    fn cumulative(&self, index: usize) -> Bound {
        let lower = self.prefix[index];
        let upper = self.suffix[index];
        if upper.high == 0.0 {
            return Bound::ONE;
        }
        if lower.high == 0.0 {
            return Bound::ZERO;
        }
        // x/(x+y) increases with x and decreases with y. Retaining a
        // separate upper sum prevents cancellation in the upper tail.
        let low = Bound::point(lower.low)
            .div(Bound::point(lower.low).add(Bound::point(upper.high)))
            .low;
        let high = Bound::point(lower.high)
            .div(Bound::point(lower.high).add(Bound::point(upper.low)))
            .high;
        Bound {
            low,
            high: high.min(1.0),
        }
    }

    pub(crate) fn mass(&self, index: usize) -> Result<f64, &'static str> {
        match self.weights.get(index) {
            Some(weight) => weight.div(self.suffix[0]).value(),
            None if self.tail.high == 0.0 => Ok(0.0),
            None => Err("DISCRETE_TAIL_UNRESOLVED"),
        }
    }

    pub(crate) fn cdf(&self, index: usize) -> Result<f64, &'static str> {
        self.cumulative(index.saturating_add(1).min(self.weights.len()))
            .value()
    }

    pub(crate) fn inverse(&self, u: f64, guard: bool) -> Result<f64, &'static str> {
        let mut first = 0;
        let mut last = self.weights.len();
        while first < last {
            let mid = first + (last - first) / 2;
            let bound = self.cumulative(mid + 1);
            if bound.high < u {
                first = mid + 1;
            } else {
                last = mid;
            }
        }
        if first == self.weights.len() {
            return Err("DISCRETE_TAIL_UNRESOLVED");
        }
        let below = self.cumulative(first);
        let at = self.cumulative(first + 1);
        if !(below.high < u && u <= at.low) {
            return Err("DISCRETE_QUANTILE_UNRESOLVED");
        }
        // Preserve the frozen R guard around both adjacent represented
        // CDF jumps. Outward rounding cannot spuriously clear the margin.
        let margin = 8.0 * f64::EPSILON;
        if guard
            && ((below.high > 0.0 && (u - below.high).next_down() <= margin)
                || (at.high != 1.0 || at.low != 1.0) && (at.low - u).next_down() <= margin)
        {
            return Err("DISCRETE_QUANTILE_UNRESOLVED");
        }
        Ok(first as f64)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn certified_finite_support_and_jump_refusal() {
        let table = DiscreteTable::new(Shape::Binomial {
            count: 4,
            probability: 0.5,
        });
        let mass = table.mass(2).unwrap();
        let cdf = table.cdf(2).unwrap();
        assert!((mass - 6.0 / 16.0).abs() < 1e-14);
        assert!((cdf - 11.0 / 16.0).abs() < 1e-14);
        assert_eq!(table.mass(5), Ok(0.0));
        assert_eq!(table.cdf(4), Ok(1.0));
        assert_eq!(table.inverse(0.01, true), Ok(0.0));
        assert_eq!(table.inverse(0.99, true), Ok(4.0));
        assert_eq!(
            table.inverse(11.0 / 16.0, true),
            Err("DISCRETE_QUANTILE_UNRESOLVED")
        );
    }

    #[test]
    fn poisson_tail_is_bounded_and_underflow_is_withheld() {
        let table = DiscreteTable::new(Shape::Poisson { rate: 1024.0 });
        assert!(table.tail.high > 0.0 && table.tail.high < 1e-300);
        assert_eq!(table.inverse(0.999, true), Ok(1124.0));
        assert_eq!(table.mass(0), Err("DISCRETE_PROBABILITY_UNRESOLVED"));
        assert_eq!(table.mass(5000), Err("DISCRETE_TAIL_UNRESOLVED"));
        assert!(table.cdf(4095).unwrap() > 1.0 - 1e-14);
        let small = DiscreteTable::new(Shape::Poisson {
            rate: 2_f64.powi(-30),
        });
        assert_eq!(small.inverse(0.99, true), Ok(0.0));
        assert!((small.mass(1).unwrap() - 2_f64.powi(-30)).abs() < 1e-18);
    }
}
