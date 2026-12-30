\name{sl_execute}
\alias{sl_execute}
\title{Explicit fixed serial execution of a native SimLang study}
\description{Development lifecycle for the registered fixed Normal estimation profile only. Uses the qualified compact event ledger and reconstructs the native source and request at each entry.}
\usage{
sl_execute(source, execute_source, report_source, namespace,
    revision, capability, store, snapshot_label, path, action,
    metadata = NULL, slots = NULL, retry = FALSE, reason = NULL)
}
\arguments{
\item{source,execute_source,report_source}{Raw native source bytes.}
\item{namespace,revision}{Exact scientific identity strings.}
\item{capability}{Exactly \code{"normal_estimation"} in this profile.}
\item{store,snapshot_label}{Expected logical labels in the native requests.}
\item{path}{Explicit trusted host directory, independent of the logical label. New directory for start; existing bound directory for other actions.}
\item{action}{One of start, run, restore, recover or audit. No implicit execution.}
\item{metadata}{Required source-bound nominal confidence procedure metadata.}
\item{slots}{One to 24 distinct zero-based integer scientific slots for run or audit.}
\item{retry}{Explicit retry of interrupted slots only, for run.}
\item{reason}{Explicit interruption reason for recover only.}
}
\value{A source-bound execution view with structural ledger state, counts, attempt identities and retained receipts. Audit additionally returns the explicitly replayed slots. Returned views are not dispatch credentials.}
\details{Start creates the trusted store binding and ledger, without sampling. Run executes only the explicit selection. Restore reads and validates the retained events, without scientific recomputation. Recover records interruption of an active attempt; retry is separate. Audit explicitly replays selected recorded units. CompleteRecorded describes custody, not universal scientific admission. Start publication may be incomplete after a host failure; no automatic deletion or repair. Trusted-local RDS only, same build and numerical environment; no concurrency, authentication, complete-tail-deletion detection, power-loss durability or cross-build portability. General execution and parallel backends remain unsupported.}
