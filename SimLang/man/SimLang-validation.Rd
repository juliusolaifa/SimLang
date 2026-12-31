\name{sl_validate}
\alias{sl_validate}
\alias{sl_capabilities}
\title{Inspect registered capabilities and validate native SimLang source}
\description{Development interfaces for explicitly selected, scoped source validation. Neither function executes scientific tasks or admits scientific evidence.}
\usage{
sl_capabilities()
sl_validate(source, namespace, revision, capability,
    metadata = NULL, study = NULL, resources = NULL, evaluation_profile = NULL)
}
\arguments{
\item{evaluation_profile}{Optional \code{"certified_scalar_r1"} for common probability. Select the same profile for planning, binding, execution and report custody. NULL keeps the default exact-reference contracts.}
\item{resources}{Optional exact named common-probability operational limits. Use the same contract to validate, dispatch, inspect and restore. NULL selects the historical bounded route.}
\item{source}{Raw native source bytes, ordinarily returned by \code{sl_read}.}
\item{namespace,revision}{Explicit scientific identity strings.}
\item{capability}{One exact capability identifier listed by \code{sl_capabilities()}. No inferred fallback.}
\item{metadata}{Explicit source-bound nominal confidence or hypothesis metadata for the corresponding registered capability; otherwise NULL.}
\item{study}{Explicit study name for static validation; optional exact source name for prospective validation.}
}
\value{A scoped capability inventory or validation record containing source and software fingerprints, status, retained static contract or prospective plan, and diagnostics. No returned record authorizes execution or admission.}
\details{Static validation retains the existing staged obligations and blocked readiness. Prospective validation reconstructs the selected registered plan; it is not a claim of general scientific readiness. The twelve prospective scientific lifecycle profiles are registered for explicit host execution through \code{sl_execute}; validation still does not authorize dispatch. Known typed SimLang source and contract refusals retain their condition details. Unexpected host errors propagate. Unsupported capabilities are explicit; extension requires the distinct source-pair interface \code{sl_extend}, and parallel execution is not qualified. The retained_origin capability derives its registered Student procedure metadata from native source and requires the periodic retention request for execution. Native scientific source is authoritative; no alternate R declaration syntax is provided. Existing legacy exports are unchanged.}
\examples{
caps <- sl_capabilities()
names(caps$validation)
sl_validate(charToRaw("study {"), "example", "r1", "static",
    study = "Example")
}
