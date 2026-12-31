\name{sl_bind_requests}
\alias{sl_bind_requests}
\title{Bind native execute and report declarations to a scoped prospective study}
\description{Validate the source study and bind its existing native requests to the exact prospective scientific plan. This is a development interface, not an executor or report renderer.}
\usage{
sl_bind_requests(source, execute_source, report_source, namespace,
    revision, capability, store, snapshot_label, metadata = NULL,
    resources = NULL, evaluation_profile = NULL)
}
\arguments{
\item{evaluation_profile}{Optional \code{"certified_scalar_r1"} for common probability. Select the same profile for planning, binding, execution and report custody. NULL keeps the default exact-reference contracts.}
\item{resources}{Optional exact named common-probability operational limits. Use the same contract to validate, dispatch, inspect and restore. NULL selects the historical bounded route.}
\item{source,execute_source,report_source}{Raw bytes of the native study, execute and report declarations.}
\item{namespace,revision}{Exact scientific identity strings.}
\item{capability}{An explicitly registered prospective capability from \code{sl_capabilities()}.}
\item{store,snapshot_label}{Expected literal logical labels, not paths resolved or accessed by this function.}
\item{metadata}{Required exact source-bound nominal metadata when the selected capability requires it.}
}
\value{A source-derived binding record, with retained validation, request fingerprints, evaluation keys, optional registered summary, and diagnostics. A bound request does not authorize dispatch.}
\details{Only the scoped store binding, snapshot binding, full ordered evaluation table and the registered precision or failure summary are recognized. The retained_origin capability additionally binds the registered every(100, unit = replicates) checkpoint and replicate_results retention request; other checkpoint policies, parallel execution and reuse are refused rather than silently ignored. Compatible extension has its own explicit source-pair request interface \code{sl_extend}. The custom metric profile retains its associated metric declaration. No file is created, no result is computed, and no untrusted import is performed. Later execution must reconstruct the source-bound contracts and use explicit host custody.}
