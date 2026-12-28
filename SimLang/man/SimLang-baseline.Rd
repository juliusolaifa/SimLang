\name{SimLang-baseline}
\alias{sl_6d_start}
\alias{sl_6d_pending}
\alias{sl_6d_run}
\alias{sl_6d_save}
\alias{sl_6d_restore}
\alias{sl_6d_result}
\alias{sl_6e_report}
\alias{sl_6e_export}
\alias{sl_6e_verify_export}
\title{Bounded inherited scientific workflow}
\description{Development interfaces for the fixed serial Normal sample-mean profile. These are not general study execution interfaces. RDS inputs must be trusted local evidence.}
\usage{
sl_6d_start(source, namespace, revision, procedure, capacity = 24L,
    profile = sl_6d_profile())
sl_6d_pending(s, profile = sl_6d_profile())
sl_6d_run(s, selectors = NULL, profile = sl_6d_profile())
sl_6d_save(s, path, profile = sl_6d_profile())
sl_6d_restore(path, profile = sl_6d_profile())
sl_6d_result(s, procedure, profile = sl_6d_profile())
sl_6e_report(s, procedure, profile = sl_6e_profile())
sl_6e_export(report, s, path, profile = sl_6e_profile())
sl_6e_verify_export(path, s, procedure, profile = sl_6e_profile())
}
\arguments{
\item{source}{Single native SimLang source string, not raw bytes.}
\item{namespace,revision}{Explicit scientific identity strings.}
\item{procedure}{Registered procedure fixed_iid_normal_mean_delta_v1.}
\item{capacity}{Bounded allocation capacity, at most 24.}
\item{profile}{Internal Unicode profile; ordinarily omit.}
\item{s}{Inherited trusted-local execution ledger.}
\item{selectors}{Optional registered pending selectors.}
\item{path}{Explicit checkpoint or report path. Export requires a new directory.}
\item{report}{Replay-validated scientific report.}
}
\value{Depending on the operation, a ledger, pending selector list, scientific result, report, checkpoint/export path or verification outcome.}
\details{No general language execution, cross-backend equivalence, crash atomicity or secure untrusted RDS handling is claimed.}
