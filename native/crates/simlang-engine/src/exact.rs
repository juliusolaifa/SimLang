//! Bounded exact rational values for static scientific descriptors.
//!
//! Literal decoding and arithmetic never pass through floating point. The
//! representation envelope is explicit; an overflowing intermediate is refused.

use std::fmt;

pub const MAX_DECIMAL_DIGITS: usize = 39;
pub const MAX_DECIMAL_EXPONENT: i32 = 38;

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ExactError {
    pub code: &'static str,
    pub message: &'static str,
}

impl fmt::Display for ExactError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}: {}", self.code, self.message)
    }
}

impl std::error::Error for ExactError {}

fn error(code: &'static str, message: &'static str) -> ExactError {
    ExactError { code, message }
}

fn overflow() -> ExactError {
    error(
        "EXACT_REPRESENTATION",
        "exact value exceeds the static i128 rational profile",
    )
}

fn gcd(mut a: u128, mut b: u128) -> u128 {
    while b != 0 {
        (a, b) = (b, a % b);
    }
    a
}

/// A reduced rational with positive denominator and symmetric i128 magnitude.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct Exact {
    numerator: i128,
    denominator: i128,
}

impl Exact {
    pub fn new(numerator: i128, denominator: i128) -> Result<Self, ExactError> {
        if denominator == 0 {
            return Err(error("EXACT_DOMAIN", "zero denominator"));
        }
        if numerator == i128::MIN || denominator == i128::MIN {
            return Err(overflow());
        }
        let (numerator, denominator) = if denominator < 0 {
            (-numerator, -denominator)
        } else {
            (numerator, denominator)
        };
        let common = gcd(numerator.unsigned_abs(), denominator as u128) as i128;
        Ok(Self {
            numerator: numerator / common,
            denominator: denominator / common,
        })
    }

    pub fn integer(value: i128) -> Result<Self, ExactError> {
        Self::new(value, 1)
    }

    /// Decode a finite decimal or a ratio of two finite decimals.
    pub fn parse(text: &str) -> Result<Self, ExactError> {
        if let Some((left, right)) = text.split_once('/') {
            if right.contains('/') {
                return Err(error("EXACT_SYNTAX", "multiple rational separators"));
            }
            return Self::decimal(left)?.checked_div(&Self::decimal(right)?);
        }
        Self::decimal(text)
    }

    fn decimal(text: &str) -> Result<Self, ExactError> {
        if text.is_empty() || !text.is_ascii() || text.bytes().any(|b| b.is_ascii_whitespace()) {
            return Err(error("EXACT_SYNTAX", "expected an exact finite decimal"));
        }
        let (negative, unsigned) = if let Some(rest) = text.strip_prefix('-') {
            (true, rest)
        } else {
            (false, text.strip_prefix('+').unwrap_or(text))
        };
        let mut exponents = unsigned.split(['e', 'E']);
        let mantissa = exponents.next().unwrap_or("");
        let exponent = match exponents.next() {
            Some(value) => {
                let exponent = value
                    .parse::<i32>()
                    .map_err(|_| error("EXACT_SYNTAX", "invalid decimal exponent"))?;
                if exponent.unsigned_abs() > MAX_DECIMAL_EXPONENT as u32 {
                    return Err(error(
                        "EXACT_REPRESENTATION",
                        "decimal exponent exceeds profile",
                    ));
                }
                exponent
            }
            None => 0,
        };
        if exponents.next().is_some() {
            return Err(error("EXACT_SYNTAX", "multiple decimal exponents"));
        }
        let mut parts = mantissa.split('.');
        let integer = parts.next().unwrap_or("");
        let fraction = parts.next();
        if parts.next().is_some()
            || integer.is_empty()
            || !integer.bytes().all(|b| b.is_ascii_digit())
            || fraction.is_some_and(|s| s.is_empty() || !s.bytes().all(|b| b.is_ascii_digit()))
        {
            return Err(error("EXACT_SYNTAX", "invalid decimal coefficient"));
        }
        let fraction = fraction.unwrap_or("");
        if integer.len() + fraction.len() > MAX_DECIMAL_DIGITS {
            return Err(error(
                "EXACT_REPRESENTATION",
                "decimal coefficient exceeds profile",
            ));
        }
        let mut digits = format!("{integer}{fraction}");
        let mut scale = exponent - fraction.len() as i32;
        while digits.ends_with('0') && digits.len() > 1 {
            digits.pop();
            scale += 1;
        }
        let coefficient = digits.parse::<i128>().map_err(|_| overflow())?;
        if coefficient == 0 {
            return Self::new(0, 1);
        }
        let coefficient = if negative { -coefficient } else { coefficient };
        if scale.unsigned_abs() > MAX_DECIMAL_EXPONENT as u32 {
            return Err(overflow());
        }
        let power = 10_i128
            .checked_pow(scale.unsigned_abs())
            .ok_or_else(overflow)?;
        if scale >= 0 {
            Self::new(coefficient.checked_mul(power).ok_or_else(overflow)?, 1)
        } else {
            Self::new(coefficient, power)
        }
    }

    pub fn canonical(&self) -> String {
        format!("{}/{}", self.numerator, self.denominator)
    }

    pub fn numerator(&self) -> i128 {
        self.numerator
    }

    pub fn denominator(&self) -> i128 {
        self.denominator
    }

    pub fn is_positive(&self) -> bool {
        self.numerator > 0
    }

    pub fn is_nonnegative(&self) -> bool {
        self.numerator >= 0
    }

    pub fn is_integer(&self) -> bool {
        self.denominator == 1
    }

    pub fn to_u64(&self) -> Option<u64> {
        (self.denominator == 1)
            .then(|| u64::try_from(self.numerator).ok())
            .flatten()
    }

    pub fn checked_add(&self, other: &Self) -> Result<Self, ExactError> {
        let common = gcd(self.denominator as u128, other.denominator as u128) as i128;
        let left_scale = other.denominator / common;
        let right_scale = self.denominator / common;
        let sum = self
            .numerator
            .checked_mul(left_scale)
            .and_then(|left| {
                other
                    .numerator
                    .checked_mul(right_scale)
                    .and_then(|right| left.checked_add(right))
            })
            .ok_or_else(overflow)?;
        if sum == i128::MIN {
            return Err(overflow());
        }
        let reduce = gcd(sum.unsigned_abs(), common as u128) as i128;
        let denominator = right_scale
            .checked_mul(other.denominator / reduce)
            .ok_or_else(overflow)?;
        Self::new(sum / reduce, denominator)
    }

    pub fn checked_sub(&self, other: &Self) -> Result<Self, ExactError> {
        self.checked_add(&Self::new(-other.numerator, other.denominator)?)
    }

    pub fn checked_mul(&self, other: &Self) -> Result<Self, ExactError> {
        let first = gcd(self.numerator.unsigned_abs(), other.denominator as u128) as i128;
        let second = gcd(other.numerator.unsigned_abs(), self.denominator as u128) as i128;
        let numerator = (self.numerator / first)
            .checked_mul(other.numerator / second)
            .ok_or_else(overflow)?;
        let denominator = (self.denominator / second)
            .checked_mul(other.denominator / first)
            .ok_or_else(overflow)?;
        Self::new(numerator, denominator)
    }

    pub fn checked_div(&self, other: &Self) -> Result<Self, ExactError> {
        if other.numerator == 0 {
            return Err(error("EXACT_DOMAIN", "division by zero"));
        }
        let reciprocal = Self::new(other.denominator, other.numerator)?;
        self.checked_mul(&reciprocal)
    }

    pub fn powi(&self, exponent: i32) -> Result<Self, ExactError> {
        if exponent.unsigned_abs() > MAX_DECIMAL_EXPONENT as u32 {
            return Err(error(
                "EXACT_REPRESENTATION",
                "exact power exceeds static profile",
            ));
        }
        let mut base = if exponent < 0 {
            Self::new(self.denominator, self.numerator)?
        } else {
            self.clone()
        };
        let mut power = exponent.unsigned_abs();
        let mut value = Self::new(1, 1)?;
        while power != 0 {
            if power & 1 != 0 {
                value = value.checked_mul(&base)?;
            }
            power >>= 1;
            if power != 0 {
                base = base.checked_mul(&base)?;
            }
        }
        Ok(value)
    }
}
