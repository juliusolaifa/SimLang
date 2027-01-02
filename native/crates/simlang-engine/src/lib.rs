//! Shared native services. Static plan verification never authorizes execution.

pub mod checked;
pub mod commitment;
pub mod consumers;
mod discrete;
pub mod evaluation;
pub mod exact;
pub mod frontend;
pub mod identity;
pub mod invocation;
mod likelihood_order;
pub mod numerics;
pub mod occurrence;
mod ordered_rows;
mod probability;
pub mod realization;
pub mod recovery;
mod registered_fit;
pub mod regression;
pub mod rng;
pub mod serial;
pub mod source;

pub const VERSION: &str = env!("CARGO_PKG_VERSION");
pub const REFERENCE_VERSION: &str = "0.0.0.9214";
pub const REFERENCE_COMMIT: &str = "ee38b7f630baa7f152c7fde92af88762432a3879";
pub const BOOK_COMMIT: &str = "4bf25f870b01f627a5acda1436beddf816824083";
pub const INCREMENT: &str = "P6-M1 explicit fresh source-to-report CLI; recovery gated";

/// Build provenance only. It is not a scientific identity or execution credential.
pub const BUILD_COMMIT: &str = match option_env!("SIMLANG_BUILD_COMMIT") {
    Some(value) => value,
    None => "development-uncommitted",
};
