\name{sl_execute}
\alias{sl_execute}
\title{Explicit bounded serial execution of a native SimLang study}
\description{Development lifecycle for registered scientific capabilities. Uses the qualified compact event ledger and reconstructs the native source and request at each entry.}
\usage{
sl_execute(source, execute_source, report_source, namespace,
    revision, capability, store, snapshot_label, path, action,
    metadata = NULL, slots = NULL, retry = FALSE, reason = NULL,
    checkpoint_anchor = NULL, resources = NULL, evaluation_profile = NULL)
}
\arguments{
\item{evaluation_profile}{Optional \code{"certified_scalar_r1"} for common probability. Select the same profile for planning, binding, execution and report custody. NULL keeps the default exact-reference contracts.}
\item{resources}{Optional exact named common-probability operational limits. Use the same contract to validate, dispatch, inspect and restore. NULL selects the historical bounded route.}
\item{source,execute_source,report_source}{Raw native source bytes.}
\item{namespace,revision}{Exact scientific identity strings.}
\item{capability}{An explicitly enabled capability from \code{sl_capabilities()}.}
\item{store,snapshot_label}{Expected logical labels in the native requests.}
\item{path}{Explicit trusted host directory, independent of the logical label. New directory for start; existing bound directory for other actions.}
\item{action}{One of start, run, run_look, restore, recover or audit. No implicit execution.}
\item{metadata}{Exact source-bound nominal confidence or hypothesis metadata when required; otherwise NULL.}
\item{slots}{One to 24 distinct zero-based integer scientific slots for run or audit. For run_look, exactly one zero-based slot identifying the current next registered monitoring endpoint of a selected sequential-precision scenario.}
\item{retry}{Explicit retry of interrupted slots only, for run.}
\item{reason}{Explicit interruption reason for recover only.}
\item{checkpoint_anchor}{Independently retained producer checkpoint anchor for retained_origin boundary restoration, audit or continuation; otherwise NULL.}
}
\value{A source-bound execution view with structural ledger state, counts, attempt identities and retained receipts. Audit additionally returns the explicitly replayed slots. Returned views are not dispatch credentials.}
\details{Capabilities \code{"common_scientific"} and \code{"common_probability"} select the native module's embedded execute and report requests. Pass \code{NULL} for \code{execute_source} and \code{report_source} and supply the declared store and snapshot labels with an explicit trusted local path.
Start creates the trusted store binding and ledger, without sampling. Run executes only the explicit selection. Restore reads and validates the retained events, without scientific recomputation. Recover records interruption of an active attempt; retry is separate. Audit explicitly replays selected recorded units. CompleteRecorded describes custody, not universal scientific admission. Start publication may be incomplete after a host failure; no automatic deletion or repair. Trusted-local RDS only, same build and numerical environment; no concurrency, authentication, complete-tail-deletion detection, power-loss durability or cross-build portability. Sequential precision supports explicitly ordered batches bounded by the current registered monitoring look, or run_look for one explicitly selected current monitoring endpoint. The latter executes only its pending suffix using the same bounded event loop; no implicit retry, skipped look, automatic later-look scheduling, post-terminal execution or general parallel execution. Conditional stopping remains conditional on the stated scientific model premises, not certified backend independence. The retained_origin capability binds the original every-100 checkpoint and full replicate-results retention to ordered execution, returning a producer checkpoint anchor at each boundary. Recovery after an anchored boundary is not qualified. Other capabilities retain their original bounded serial scope.}
