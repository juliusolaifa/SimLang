\name{sl_m2_execute}
\alias{sl_m2_execute}
\alias{sl_m2_report}
\alias{sl_m2_export}
\alias{sl_m2_inspect_export}
\title{Run and verify a bounded M2 scientific study}
\usage{
sl_m2_execute(source, namespace, revision, study, path, action,
  slots = NULL, retry = FALSE, reason = NULL)
sl_m2_report(source, namespace, revision, study, path)
sl_m2_export(source, namespace, revision, study, path, store)
sl_m2_inspect_export(source, namespace, revision, study, store, anchor)
}
\arguments{
\item{source}{Exact raw native module with the matching execute and report declarations.}
\item{namespace, revision, study}{Exact source namespace, revision and study identifier.}
\item{path}{Explicit trusted same-build local ledger directory.}
\item{action}{An explicit action: \code{start}, \code{run}, \code{restore}, \code{recover} or \code{audit}.}
\item{slots}{Distinct zero-based integer slots for a run or audit.}
\item{retry}{Whether to retry one interrupted slot under its original randomization address.}
\item{reason}{Recorded reason for recovering one outstanding active attempt.}
\item{store}{Distinct existing trusted directory for export files.}
\item{anchor}{Independently retained producer anchor returned by export.}
}
\value{Execution returns local ledger state. Report and inspection return a
verified scientific projection. Export returns the digest and snapshot anchor.}
\description{Use one source-verified serial plan under the explicit bounded
M2 structured scientific profile. Reporting and export consume effective recorded evidence
without running additional scientific units. Audit separately requests exact
same-build replay of selected recorded units. Do not import untrusted RDS files.}
