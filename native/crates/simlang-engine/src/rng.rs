//! Exact I5A/I5B reference-compatible allocation and primitive arithmetic.
//!
//! This module implements the frozen mathematical contracts. Its values do not
//! grant scientific dispatch, exclusive cursor ownership, or persistence rights.
//! Normal and other distribution transforms belong to later qualified profiles.

use std::collections::{BTreeMap, BTreeSet};
use std::error::Error;
use std::fmt;

pub const MAX_SEED: u32 = 2_147_483_647;
pub const MAX_CAPACITY: u32 = 1_000_000;
pub const MAX_SLOT: u32 = MAX_CAPACITY - 1;
pub const MAX_OFFSET: u32 = 2_147_483_647;
pub const MAX_DRAW_COUNT: u32 = 100_000;
pub const DEFAULT_CAPACITY: u32 = 100_000;
pub const REFERENCE_ALLOCATOR: &str = "append-only-full-stream-r1";
pub const REFERENCE_BACKEND: &str = "R-explicit-MRG32k3a-R-init-r1";
pub const UNIFORM_MULTIPLIER_BITS: u64 = 0x3df0_0000_0d00_000b;
pub(crate) const MODULI: [u32; 2] = [4_294_967_087, 4_294_944_443];
const ROLES: [&str; 7] = [
    "data",
    "method",
    "resampling",
    "partition",
    "reference",
    "policy",
    "other",
];

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct RngError {
    pub code: &'static str,
    pub message: String,
}

impl RngError {
    pub fn new(code: &'static str, message: impl Into<String>) -> Self {
        Self {
            code,
            message: message.into(),
        }
    }
}

impl fmt::Display for RngError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}: {}", self.code, self.message)
    }
}

impl Error for RngError {}
pub type RngResult<T> = Result<T, RngError>;

fn require(ok: bool, code: &'static str, message: &str) -> RngResult<()> {
    if ok {
        Ok(())
    } else {
        Err(RngError::new(code, message))
    }
}

fn bounded(value: u32, minimum: u32, maximum: u32) -> RngResult<()> {
    require(
        value >= minimum && value <= maximum,
        "INTEGER",
        "bounded exact unsigned integer required",
    )
}

fn identity(value: &str) -> RngResult<()> {
    require(!value.is_empty(), "IDENTITY", "empty identity component")?;
    // Rust strings are UTF-8. R strings cannot represent an embedded NUL.
    require(!value.contains('\0'), "TEXT", "embedded NUL in identity")?;
    require(
        value.len() <= 4096,
        "IDENTITY_BUDGET",
        "identity exceeds byte profile",
    )
}

fn length_prefixed(parts: &[&str]) -> String {
    let mut token = String::new();
    for part in parts {
        token.push_str(&part.len().to_string());
        token.push(':');
        token.push_str(part);
    }
    token
}

/// The fields of an exact logical address. Strings retain their original UTF-8
/// bytes; this registry layer does not normalize or infer source identities.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Address {
    pub namespace: String,
    pub scenario: String,
    pub replicate: u32,
    pub role: String,
    pub component: String,
    pub path: Vec<String>,
}

impl Address {
    pub fn new(
        namespace: impl Into<String>,
        scenario: impl Into<String>,
        replicate: u32,
        role: impl Into<String>,
        component: impl Into<String>,
        path: Vec<String>,
    ) -> RngResult<Self> {
        let address = Self {
            namespace: namespace.into(),
            scenario: scenario.into(),
            replicate,
            role: role.into(),
            component: component.into(),
            path,
        };
        address.validate()?;
        Ok(address)
    }

    pub fn validate(&self) -> RngResult<()> {
        identity(&self.namespace)?;
        identity(&self.scenario)?;
        bounded(self.replicate, 1, MAX_OFFSET)?;
        identity(&self.role)?;
        require(
            ROLES.contains(&self.role.as_str()),
            "ROLE",
            "unsupported randomization role",
        )?;
        identity(&self.component)?;
        require(
            self.path.len() <= 32,
            "PATH_BUDGET",
            "nested logical path too long",
        )?;
        for part in &self.path {
            identity(part)?;
        }
        Ok(())
    }

    pub fn token(&self) -> RngResult<String> {
        self.validate()?;
        let replicate = self.replicate.to_string();
        let path_length = self.path.len().to_string();
        let mut parts = vec![
            "SimLang-I5A-address-v0.1",
            self.namespace.as_str(),
            self.scenario.as_str(),
            replicate.as_str(),
            self.role.as_str(),
            self.component.as_str(),
            path_length.as_str(),
        ];
        parts.extend(self.path.iter().map(String::as_str));
        Ok(length_prefixed(&parts))
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Config {
    pub namespace: String,
    pub seed: u32,
    pub capacity: u32,
}

impl Config {
    pub fn new(namespace: impl Into<String>, seed: u32, capacity: u32) -> RngResult<Self> {
        let config = Self {
            namespace: namespace.into(),
            seed,
            capacity,
        };
        config.validate()?;
        Ok(config)
    }

    pub fn validate(&self) -> RngResult<()> {
        identity(&self.namespace)?;
        bounded(self.seed, 0, MAX_SEED)?;
        bounded(self.capacity, 1, MAX_CAPACITY)
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Request {
    pub address: Address,
    pub contract: String,
    pub budget: u32,
}

impl Request {
    pub fn new(address: Address, contract: impl Into<String>, budget: u32) -> RngResult<Self> {
        let request = Self {
            address,
            contract: contract.into(),
            budget,
        };
        request.validate()?;
        Ok(request)
    }

    pub fn validate(&self) -> RngResult<()> {
        self.address.validate()?;
        identity(&self.contract)?;
        if matches!(
            self.contract.as_str(),
            crate::probability::POINT_CONTRACT | crate::probability::BERNOULLI_ENDPOINT_CONTRACT
        ) {
            require(
                self.budget == 0,
                "BUDGET",
                "a registered deterministic law has an exact zero-word effect",
            )
        } else {
            bounded(self.budget, 1, MAX_OFFSET)
        }
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct AllocationRecord {
    pub request: Request,
    pub slot: u32,
    pub primitive_step_bound: u32,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Registry {
    pub config: Config,
    pub records: Vec<AllocationRecord>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Registration {
    pub registry: Registry,
    pub slots: Vec<u32>,
    pub added: u32,
}

impl Registry {
    pub fn new(config: Config) -> RngResult<Self> {
        config.validate()?;
        Ok(Self {
            config,
            records: Vec::new(),
        })
    }

    pub fn validate(&self) -> RngResult<()> {
        self.config.validate()?;
        require(
            self.records.len() <= self.config.capacity as usize,
            "CAPACITY",
            "allocation capacity exceeded",
        )?;
        let mut seen = BTreeSet::new();
        for (index, record) in self.records.iter().enumerate() {
            record.request.validate()?;
            require(
                record.request.address.namespace == self.config.namespace,
                "NAMESPACE",
                "foreign randomization namespace",
            )?;
            require(
                record.slot as usize == index
                    && record.primitive_step_bound == record.request.budget,
                "RECORD",
                "slot or primitive bound differs from registered position",
            )?;
            require(
                seen.insert(record.request.address.token()?),
                "DUPLICATE_ADDRESS",
                "duplicate logical address",
            )?;
        }
        Ok(())
    }

    /// Functional batch registration: failure returns no successor and never
    /// mutates the input registry. New slots follow first occurrence in requests.
    pub fn register(&self, requests: &[Request]) -> RngResult<Registration> {
        self.validate()?;
        require(
            requests.len() <= MAX_CAPACITY as usize,
            "BATCH_BUDGET",
            "too many allocation requests",
        )?;
        let mut tokens = BTreeMap::new();
        for (index, record) in self.records.iter().enumerate() {
            tokens.insert(record.request.address.token()?, index);
        }
        // Preserve the reference validation order: all request shapes, all
        // namespaces, total new capacity, then contract/budget conflicts.
        for request in requests {
            request.validate()?;
        }
        for request in requests {
            require(
                request.address.namespace == self.config.namespace,
                "NAMESPACE",
                "foreign randomization namespace",
            )?;
        }
        let mut new_tokens = BTreeSet::new();
        for request in requests {
            let token = request.address.token()?;
            if !tokens.contains_key(&token) {
                new_tokens.insert(token);
            }
        }
        let next_length = self
            .records
            .len()
            .checked_add(new_tokens.len())
            .ok_or_else(|| RngError::new("CAPACITY", "allocation count overflow"))?;
        require(
            next_length <= self.config.capacity as usize,
            "CAPACITY",
            "no unreserved slot remains",
        )?;
        let original_length = self.records.len();
        let mut records = self.records.clone();
        let mut slots = Vec::with_capacity(requests.len());
        for request in requests {
            let token = request.address.token()?;
            let index = if let Some(&index) = tokens.get(&token) {
                require(
                    records[index].request == *request,
                    "ADDRESS_CONFLICT",
                    "same address with changed contract or budget",
                )?;
                index
            } else {
                let index = records.len();
                let slot = u32::try_from(index).map_err(|_| {
                    RngError::new("CAPACITY", "slot exceeds integer representation")
                })?;
                records.push(AllocationRecord {
                    request: request.clone(),
                    slot,
                    primitive_step_bound: request.budget,
                });
                tokens.insert(token, index);
                index
            };
            slots.push(records[index].slot);
        }
        let added = u32::try_from(records.len() - original_length).map_err(|_| {
            RngError::new("CAPACITY", "record count exceeds integer representation")
        })?;
        Ok(Registration {
            registry: Self {
                config: self.config.clone(),
                records,
            },
            slots,
            added,
        })
    }

    /// Lookup never reserves a slot or advances a primitive state.
    pub fn lookup(&self, address: &Address) -> RngResult<&AllocationRecord> {
        self.validate()?;
        address.validate()?;
        require(
            address.namespace == self.config.namespace,
            "NAMESPACE",
            "foreign randomization namespace",
        )?;
        let token = address.token()?;
        for record in &self.records {
            if record.request.address.token()? == token {
                return Ok(record);
            }
        }
        Err(RngError::new("UNREGISTERED", "lookup cannot allocate"))
    }

    pub fn preserves_prefix_of(&self, successor: &Self) -> RngResult<bool> {
        self.validate()?;
        successor.validate()?;
        Ok(self.config == successor.config && successor.records.starts_with(&self.records))
    }
}

/// The mathematical six-word state. All public primitive entry points validate
/// it, including when a caller constructs or mutates this record directly.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct State {
    pub words: [u32; 6],
}

impl State {
    pub fn new(words: [u32; 6]) -> RngResult<Self> {
        let state = Self { words };
        state.validate()?;
        Ok(state)
    }

    pub fn validate(&self) -> RngResult<()> {
        for (component, modulus) in MODULI.iter().enumerate() {
            let words = &self.words[3 * component..3 * component + 3];
            require(
                words.iter().all(|&word| word < *modulus) && words.iter().any(|&word| word != 0),
                "STATE",
                "invalid unsigned six-word CMRG state",
            )?;
        }
        Ok(())
    }
}

type Matrix = [[u32; 3]; 3];

fn transition(component: usize) -> Matrix {
    if component == 0 {
        [[0, 1, 0], [0, 0, 1], [MODULI[0] - 810_728, 1_403_580, 0]]
    } else {
        [[0, 1, 0], [0, 0, 1], [MODULI[1] - 1_370_589, 0, 527_612]]
    }
}

fn full_stream_jump(component: usize) -> Matrix {
    if component == 0 {
        [
            [2_427_906_178, 3_580_155_704, 949_770_784],
            [226_153_695, 1_230_515_664, 3_580_155_704],
            [1_988_835_001, 986_791_581, 1_230_515_664],
        ]
    } else {
        [
            [1_464_411_153, 277_697_599, 1_610_723_613],
            [32_183_930, 1_464_411_153, 1_022_607_788],
            [2_824_425_944, 32_183_930, 2_093_834_863],
        ]
    }
}

fn multiply_mod(a: u32, b: u32, modulus: u32) -> u32 {
    // A product of two u32 words is less than 2^64, well inside u128.
    ((u128::from(a) * u128::from(b)) % u128::from(modulus)) as u32
}

fn matrix_product(a: Matrix, b: Matrix, modulus: u32) -> Matrix {
    let mut product = [[0; 3]; 3];
    for i in 0..3 {
        for j in 0..3 {
            // Three u32 products sum to less than 3*2^64, inside u128.
            let mut sum = 0_u128;
            for k in 0..3 {
                sum += u128::from(a[i][k]) * u128::from(b[k][j]);
            }
            product[i][j] = (sum % u128::from(modulus)) as u32;
        }
    }
    product
}

fn matrix_vector(a: Matrix, vector: [u32; 3], modulus: u32) -> [u32; 3] {
    let mut output = [0; 3];
    for i in 0..3 {
        let mut sum = 0_u128;
        for k in 0..3 {
            sum += u128::from(a[i][k]) * u128::from(vector[k]);
        }
        output[i] = (sum % u128::from(modulus)) as u32;
    }
    output
}

fn apply_power(
    mut matrix: Matrix,
    mut exponent: u32,
    mut vector: [u32; 3],
    modulus: u32,
) -> [u32; 3] {
    while exponent > 0 {
        if exponent & 1 == 1 {
            vector = matrix_vector(matrix, vector, modulus);
        }
        exponent >>= 1;
        if exponent > 0 {
            matrix = matrix_product(matrix, matrix, modulus);
        }
    }
    vector
}

/// Frozen R-compatible seed expansion, without invoking any host RNG.
pub fn master(seed: u32) -> RngResult<State> {
    bounded(seed, 0, MAX_SEED)?;
    // Explicit wrapping implements the required arithmetic modulo 2^32.
    let advance = |word: u32| word.wrapping_mul(69_069).wrapping_add(1);
    let mut word = seed;
    for _ in 0..50 {
        word = advance(word);
    }
    let mut words = [0; 6];
    for destination in &mut words {
        word = advance(word);
        while word >= MODULI[1] {
            word = advance(word);
        }
        *destination = word;
    }
    State::new(words)
}

/// Apply slot full-stream jumps followed by offset ordinary transitions.
pub fn jump(state: &State, slot: u32, offset: u32) -> RngResult<State> {
    state.validate()?;
    bounded(slot, 0, MAX_SLOT)?;
    bounded(offset, 0, MAX_OFFSET)?;
    let mut words = [0; 6];
    for (component, modulus) in MODULI.iter().copied().enumerate() {
        let start = 3 * component;
        let vector = [
            state.words[start],
            state.words[start + 1],
            state.words[start + 2],
        ];
        let at_slot = apply_power(full_stream_jump(component), slot, vector, modulus);
        let at_offset = apply_power(transition(component), offset, at_slot, modulus);
        words[start..start + 3].copy_from_slice(&at_offset);
    }
    State::new(words)
}

#[derive(Clone, Debug, PartialEq)]
pub struct Primitive {
    pub state: State,
    pub numerator: u32,
    pub uniform: f64,
}

pub fn step(state: &State) -> RngResult<Primitive> {
    state.validate()?;
    let s = state.words;
    let x = ((u64::from(multiply_mod(1_403_580, s[1], MODULI[0]))
        + u64::from(multiply_mod(MODULI[0] - 810_728, s[0], MODULI[0])))
        % u64::from(MODULI[0])) as u32;
    let y = ((u64::from(multiply_mod(527_612, s[5], MODULI[1]))
        + u64::from(multiply_mod(MODULI[1] - 1_370_589, s[3], MODULI[1])))
        % u64::from(MODULI[1])) as u32;
    let numerator = if x > y {
        x - y
    } else {
        (u64::from(x) + u64::from(MODULI[0]) - u64::from(y)) as u32
    };
    Ok(Primitive {
        state: State::new([s[1], s[2], x, s[4], s[5], y])?,
        numerator,
        uniform: f64::from(numerator) * f64::from_bits(UNIFORM_MULTIPLIER_BITS),
    })
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Cursor {
    pub reference_backend: String,
    pub config: Config,
    pub record: AllocationRecord,
    pub used: u32,
    pub state: State,
}

/// Reconstruct a mathematical position. This function does not establish that
/// an attempt owns the cursor or that prior scientific effects were committed.
pub fn cursor_at(
    registry: &Registry,
    address: &Address,
    contract: &str,
    used: u32,
) -> RngResult<Cursor> {
    let record = registry.lookup(address)?;
    identity(contract)?;
    require(
        contract == record.request.contract,
        "CONTRACT",
        "operation contract differs from allocation",
    )?;
    bounded(used, 0, record.request.budget)?;
    Ok(Cursor {
        reference_backend: REFERENCE_BACKEND.into(),
        config: registry.config.clone(),
        record: record.clone(),
        used,
        state: jump(&master(registry.config.seed)?, record.slot, used)?,
    })
}

pub fn open(registry: &Registry, address: &Address, contract: &str) -> RngResult<Cursor> {
    cursor_at(registry, address, contract, 0)
}

pub fn check_cursor(registry: &Registry, cursor: &Cursor) -> RngResult<()> {
    let record = registry.lookup(&cursor.record.request.address)?;
    let expected = cursor_at(
        registry,
        &record.request.address,
        &record.request.contract,
        cursor.used,
    )?;
    require(
        *cursor == expected,
        "CURSOR",
        "cursor differs from registered state reconstruction",
    )
}

#[derive(Clone, Debug, PartialEq)]
pub struct PrimitiveBatch {
    pub numerators: Vec<u32>,
    pub uniforms: Vec<f64>,
    pub primitive_steps: u32,
    pub cursor: Cursor,
}

/// Return an immutable successor only after validating the complete request.
pub fn draw(registry: &Registry, cursor: &Cursor, count: u32) -> RngResult<PrimitiveBatch> {
    check_cursor(registry, cursor)?;
    bounded(count, 0, MAX_DRAW_COUNT)?;
    let remaining = cursor
        .record
        .request
        .budget
        .checked_sub(cursor.used)
        .ok_or_else(|| RngError::new("CURSOR", "cursor exceeds allocation budget"))?;
    require(
        count <= remaining,
        "BUDGET",
        "primitive-step budget exhausted",
    )?;
    let next_used = cursor
        .used
        .checked_add(count)
        .ok_or_else(|| RngError::new("BUDGET", "primitive offset overflow"))?;
    let mut state = cursor.state.clone();
    let mut numerators = Vec::with_capacity(count as usize);
    let mut uniforms = Vec::with_capacity(count as usize);
    for _ in 0..count {
        let primitive = step(&state)?;
        numerators.push(primitive.numerator);
        uniforms.push(primitive.uniform);
        state = primitive.state;
    }
    let mut successor = cursor.clone();
    successor.state = state;
    successor.used = next_used;
    Ok(PrimitiveBatch {
        numerators,
        uniforms,
        primitive_steps: count,
        cursor: successor,
    })
}
