# Native checked-plan canonical identity schema v1

This schema governs the bounded inspection profile in native `0.1.0-dev.2`.
Its identity domains are distinct from historical R digests and serialized
objects. A digest is an index into retained descriptors. It supplies no
scientific evidence, source authority, execution grant or cross-engine reuse
permission. There is no native operation to import this JSON as a trusted plan.

## Canonical byte format

The complete byte stream is the ASCII prefix `SimLang-Canonical-v1` followed by
one zero byte, a framed identity domain, and one typed value. A frame is an
unsigned 64-bit big-endian byte length followed by exactly those bytes. Domain
text is ASCII, 1–128 bytes, using letters, digits, hyphen, period, underscore or
slash. The schema identifier exposed in JSON is `SimLang-Canonical-v1`.

| Tag byte | Value | Payload after tag |
| --- | --- | --- |
| `00` | Null | Empty |
| `01` | Boolean | One byte: `00` false or `01` true |
| `02` | Integer | Framed canonical ASCII decimal |
| `03` | Text | Framed UTF-8 bytes |
| `04` | Raw bytes | Framed original bytes |
| `05` | Ordered list | 64-bit big-endian count, then each typed child |
| `06` | Unordered record | 64-bit big-endian count, then framed key and typed value for each field |
| `07` | Exact rational | Framed canonical numerator, then framed positive denominator |

Canonical decimal has no leading plus or zeros, except the single zero digit.
Negative zero is normalized to zero. Rational values are reduced, with positive
denominator; zero is `0/1`. The bounded exact value implementation excludes
`i128::MIN` and accepts numerator magnitude and denominator at most `2^127-1`.
Tag 02 is a distinct integer carrier. The current descriptor projection uses
JSON integers for counts and canonical `numerator/denominator` **text** for
mathematical exact values. Those text fields use tag 03, not tag 07. Tag 07 is
part of the independently tested typed canonical API; it does not silently
replace the actual descriptor field encoding.

Record keys are unique exact text, sorted lexicographically by their UTF-8
bytes. The encoder refuses duplicate keys. Lists retain order. Record sorting
does not reorder scientific axes, factor levels, scenarios, method invocations,
operation sequences, report columns or other declared lists.

The encoder performs no implicit text normalization. The pinned Unicode 15.1
frontend resolves source identifiers before construction. String contents and
raw source bytes retain their original meaning. Source comments, layout and
spans are excluded from the scientific projection; source text itself is
retained separately. Finite numeric token spellings in the checked projection
are normalized to exact reduced-rational text. General algebraic equivalence
and alpha-renaming equivalence are outside this schema.

Canonical bytes have a 4 MiB bound and value nesting depth at most 256, with
the root at depth zero. Each output identity contains `schema`, `domain`,
`canonical_hex` and lowercase `sha256`. The digest is standard SHA-256 over the
entire framed byte stream. Independent readers reconstruct bytes and compare
them before relying on the index.

## Identity domains and exact inputs

| Output identity | Domain | Encoded descriptor |
| --- | --- | --- |
| `source` | `simlang/source/v1` | Record `{role: "module", selected_study: normalized name, bytes: exact raw UTF-8 bytes}` |
| `scientific` | `simlang/scientific-plan/v1` | Entire top-level `scientific` object |
| `execution_request` | `simlang/execution-request/v1` | Entire top-level `execution_request` object |
| `report_request` | `simlang/report-request/v1` | Entire top-level `report_request` object |
| `binding` | `simlang/operational-binding/v1` | Entire top-level `binding` object |

The `source` identity includes selection and module role. `source.raw_sha256`
is separately the ordinary SHA-256 of original bytes alone. `source.locator`
records provenance and is excluded from all canonical identities. Moving an
identical module without changing selection preserves its content identities.

The scientific envelope contains schema, profile, inspection purpose,
namespace `simlang.native`, revision `1`, selected study and its checked
descriptor. The descriptor retains all seven scientific roles, referenced
definitions, nominal declaration keys, factor/scenario order, exact values and
types, replication/seed recipe, typed graph, grants and outstanding obligations.
The per-scenario graph is a template lifted over the declared replicate indices.
A prospective task is scoped by the full scientific-plan identity, scenario,
replicate index and logical node key. Node and target keys alone are nominal
keys within that plan; they are not globally unique content versions. No
realization or result identity exists at this stage.

The fixed namespace/revision are part of this single-module profile; they do
not claim package import/version resolution. Operation revisions are explicit.

The execution-request object contains schema
`SimLang-Native-ExecutionRequest-v0.1`, the scientific-plan ID and the prospective
execution request. The report-request object uses
`SimLang-Native-ReportRequest-v0.1`, the scientific-plan ID and the prospective
report request. The `request` field is null when absent. Each domain still has
a distinct, reconstructible identity for this explicit absence.

The aggregate binding contains its schema/profile, scientific-plan ID,
source ID, both prospective request records and engine version/build/reference
identity, with `runtime_binding_verified: false`. It records the checked source
and implementation association without claiming a live execution binding or
authenticated report snapshot.

## Intended identity behavior

| Change | Scientific plan | Source content | Relevant request / aggregate binding |
| --- | --- | --- | --- |
| Source locator only | Preserved | Preserved | Preserved |
| Comments, whitespace or line endings | Preserved | Changes | Requests preserved; aggregate changes |
| Equivalent finite decimal spelling | Preserved | Changes | Requests preserved; aggregate changes |
| Execution store or request presence | Preserved | Changes | Execution changes; aggregate changes |
| Report snapshot or column order | Preserved | Changes | Report changes; aggregate changes |
| Scientific seed, replication, design order, target or producer key | Changes | Changes | Requests bind the new plan; aggregate changes |
| Native build identity only | Preserved | Preserved | Aggregate changes |

Changing both paired stores changes both request identities. Report-only edits
preserve execution-request identity; execution-only edits preserve report-
request identity. Store equality is checked when both are supplied. Numeric
equality between target definitions or producer outputs never merges their
nominal keys. An unselected valid study does not affect the selected scientific
projection but does remain in raw source custody.

## Verification boundary

`VerifiedDocument` and its `VerifiedPlan` have private constructors and fields.
The public source operation parses, binds, checks and verifies before returning
them. A separately exposed graph verifier checks closure, exact typed edges,
grants and acyclicity; its structural result cannot be promoted to a trusted
source-bound document by copying identity strings.

Independent qualification in `qualification/p6-m1-checked-plans/canonical.py`
implements encoding and decoding using Python exact integers/fractions and
`hashlib`. It reconstructs every emitted descriptor, checks the complete byte
stream and exercises corruption controls. Rust unit controls also cover
standard digest vectors, type/domain distinctions, rational reduction, record
ordering, ordered-list distinctions and UTF-8 byte framing.

Runtime environment binding, realization provenance, authenticated evidence,
resume compatibility and portable evidence interchange retain their adopted
M1/M4 requirements. This inspection schema grants none of those capabilities.
