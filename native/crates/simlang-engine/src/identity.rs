//! Versioned canonical descriptor bytes and SHA-256 indexing.
//!
//! A digest indexes retained canonical bytes. It does not grant authority or
//! prove scientific equivalence across domains, schemas, or execution bindings.

use crate::exact::Exact;
use std::collections::BTreeSet;
use std::fmt;

pub const CANONICAL_SCHEMA: &str = "SimLang-Canonical-v1";
pub const MAX_CANONICAL_BYTES: usize = 4 * 1024 * 1024;
pub const MAX_CANONICAL_DEPTH: usize = 256;

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum CanonicalValue {
    Null,
    Boolean(bool),
    Integer(i128),
    Text(String),
    Bytes(Vec<u8>),
    List(Vec<CanonicalValue>),
    Record(Vec<(String, CanonicalValue)>),
    Rational(Exact),
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct IdentityError {
    pub code: &'static str,
    pub message: &'static str,
}

impl fmt::Display for IdentityError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}: {}", self.code, self.message)
    }
}

impl std::error::Error for IdentityError {}

fn error(code: &'static str, message: &'static str) -> IdentityError {
    IdentityError { code, message }
}

fn reserve(output: &[u8], additional: usize) -> Result<(), IdentityError> {
    if output
        .len()
        .checked_add(additional)
        .is_none_or(|size| size > MAX_CANONICAL_BYTES)
    {
        return Err(error(
            "IDENTITY_SIZE",
            "canonical descriptor exceeds byte bound",
        ));
    }
    Ok(())
}

fn append(output: &mut Vec<u8>, bytes: &[u8]) -> Result<(), IdentityError> {
    reserve(output, bytes.len())?;
    output.extend_from_slice(bytes);
    Ok(())
}

fn frame(output: &mut Vec<u8>, bytes: &[u8]) -> Result<(), IdentityError> {
    append(output, &(bytes.len() as u64).to_be_bytes())?;
    append(output, bytes)
}

fn value_bytes(
    value: &CanonicalValue,
    output: &mut Vec<u8>,
    depth: usize,
) -> Result<(), IdentityError> {
    if depth > MAX_CANONICAL_DEPTH {
        return Err(error(
            "IDENTITY_DEPTH",
            "canonical descriptor exceeds nesting bound",
        ));
    }
    match value {
        CanonicalValue::Null => append(output, &[0]),
        CanonicalValue::Boolean(value) => append(output, &[1, u8::from(*value)]),
        CanonicalValue::Integer(value) => {
            append(output, &[2])?;
            frame(output, value.to_string().as_bytes())
        }
        CanonicalValue::Text(value) => {
            append(output, &[3])?;
            frame(output, value.as_bytes())
        }
        CanonicalValue::Bytes(value) => {
            append(output, &[4])?;
            frame(output, value)
        }
        CanonicalValue::List(values) => {
            append(output, &[5])?;
            append(output, &(values.len() as u64).to_be_bytes())?;
            for value in values {
                value_bytes(value, output, depth + 1)?;
            }
            Ok(())
        }
        CanonicalValue::Record(values) => {
            let mut keys = BTreeSet::new();
            for (key, _) in values {
                if !keys.insert(key.as_str()) {
                    return Err(error("IDENTITY_FIELDS", "duplicate canonical record key"));
                }
            }
            let mut fields: Vec<_> = values.iter().collect();
            fields.sort_by(|left, right| left.0.as_bytes().cmp(right.0.as_bytes()));
            append(output, &[6])?;
            append(output, &(fields.len() as u64).to_be_bytes())?;
            for (key, value) in fields {
                frame(output, key.as_bytes())?;
                value_bytes(value, output, depth + 1)?;
            }
            Ok(())
        }
        CanonicalValue::Rational(value) => {
            append(output, &[7])?;
            frame(output, value.numerator().to_string().as_bytes())?;
            frame(output, value.denominator().to_string().as_bytes())
        }
    }
}

/// Encode one domain and schema with explicit type and length framing.
/// Record fields are unordered and sorted by their exact UTF-8 bytes. Lists
/// remain ordered. Text is not normalized implicitly by this encoder.
pub fn canonical_bytes(domain: &str, value: &CanonicalValue) -> Result<Vec<u8>, IdentityError> {
    if domain.is_empty()
        || domain.len() > 128
        || !domain
            .bytes()
            .all(|b| b.is_ascii_alphanumeric() || b"-._/".contains(&b))
    {
        return Err(error(
            "IDENTITY_DOMAIN",
            "invalid canonical identity domain",
        ));
    }
    let mut output = Vec::new();
    append(&mut output, b"SimLang-Canonical-v1\0")?;
    frame(&mut output, domain.as_bytes())?;
    value_bytes(value, &mut output, 0)?;
    Ok(output)
}

pub fn hex(bytes: &[u8]) -> String {
    const DIGITS: &[u8; 16] = b"0123456789abcdef";
    let mut output = String::with_capacity(bytes.len() * 2);
    for byte in bytes {
        output.push(DIGITS[(byte >> 4) as usize] as char);
        output.push(DIGITS[(byte & 15) as usize] as char);
    }
    output
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct DescriptorIdentity {
    pub domain: String,
    pub canonical: Vec<u8>,
    pub sha256: String,
}

pub fn identify(domain: &str, value: &CanonicalValue) -> Result<DescriptorIdentity, IdentityError> {
    let canonical = canonical_bytes(domain, value)?;
    let sha256 = sha256_hex(&canonical);
    Ok(DescriptorIdentity {
        domain: domain.to_owned(),
        canonical,
        sha256,
    })
}

/// Standard SHA-256 digest of supplied bytes, used only as a content index.
pub fn sha256(bytes: &[u8]) -> [u8; 32] {
    const K: [u32; 64] = [
        0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5, 0x3956c25b, 0x59f111f1, 0x923f82a4,
        0xab1c5ed5, 0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3, 0x72be5d74, 0x80deb1fe,
        0x9bdc06a7, 0xc19bf174, 0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc, 0x2de92c6f,
        0x4a7484aa, 0x5cb0a9dc, 0x76f988da, 0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7,
        0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967, 0x27b70a85, 0x2e1b2138, 0x4d2c6dfc,
        0x53380d13, 0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85, 0xa2bfe8a1, 0xa81a664b,
        0xc24b8b70, 0xc76c51a3, 0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070, 0x19a4c116,
        0x1e376c08, 0x2748774c, 0x34b0bcb5, 0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3,
        0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208, 0x90befffa, 0xa4506ceb, 0xbef9a3f7,
        0xc67178f2,
    ];
    fn compress(chunk: &[u8; 64], state: &mut [u32; 8], constants: &[u32; 64]) {
        let mut words = [0_u32; 64];
        for (word, input) in words.iter_mut().take(16).zip(chunk.as_chunks::<4>().0) {
            *word = u32::from_be_bytes(*input);
        }
        for index in 16..64 {
            let first = words[index - 15].rotate_right(7)
                ^ words[index - 15].rotate_right(18)
                ^ (words[index - 15] >> 3);
            let second = words[index - 2].rotate_right(17)
                ^ words[index - 2].rotate_right(19)
                ^ (words[index - 2] >> 10);
            words[index] = words[index - 16]
                .wrapping_add(first)
                .wrapping_add(words[index - 7])
                .wrapping_add(second);
        }
        let [mut a, mut b, mut c, mut d, mut e, mut f, mut g, mut h] = *state;
        for (word, constant) in words.iter().zip(constants) {
            let sigma1 = e.rotate_right(6) ^ e.rotate_right(11) ^ e.rotate_right(25);
            let choose = (e & f) ^ ((!e) & g);
            let first = h
                .wrapping_add(sigma1)
                .wrapping_add(choose)
                .wrapping_add(*constant)
                .wrapping_add(*word);
            let sigma0 = a.rotate_right(2) ^ a.rotate_right(13) ^ a.rotate_right(22);
            let majority = (a & b) ^ (a & c) ^ (b & c);
            let second = sigma0.wrapping_add(majority);
            (h, g, f, e, d, c, b, a) = (
                g,
                f,
                e,
                d.wrapping_add(first),
                c,
                b,
                a,
                first.wrapping_add(second),
            );
        }
        for (value, addition) in state.iter_mut().zip([a, b, c, d, e, f, g, h]) {
            *value = value.wrapping_add(addition);
        }
    }
    let mut state = [
        0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a, 0x510e527f, 0x9b05688c, 0x1f83d9ab,
        0x5be0cd19,
    ];
    let (chunks, remainder) = bytes.as_chunks::<64>();
    for chunk in chunks {
        compress(chunk, &mut state, &K);
    }
    let padded_length = if remainder.len() < 56 { 64 } else { 128 };
    let mut tail = [0_u8; 128];
    tail[..remainder.len()].copy_from_slice(remainder);
    tail[remainder.len()] = 0x80;
    tail[padded_length - 8..padded_length]
        .copy_from_slice(&(bytes.len() as u64).wrapping_mul(8).to_be_bytes());
    for chunk in tail[..padded_length].as_chunks::<64>().0 {
        compress(chunk, &mut state, &K);
    }
    let mut output = [0_u8; 32];
    for (word, destination) in state.iter().zip(output.as_chunks_mut::<4>().0) {
        destination.copy_from_slice(&word.to_be_bytes());
    }
    output
}

pub fn sha256_hex(bytes: &[u8]) -> String {
    hex(&sha256(bytes))
}
