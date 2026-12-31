\name{sl_finite_cost}
\alias{sl_finite_cost}
\title{Measure an explicitly scoped warm serial shared computation}
\usage{
sl_finite_cost(source, namespace, revision, path, contract, action,
  slots = NULL, retry = FALSE, reason = NULL)
}
\arguments{
\item{source, namespace, revision}{Exact native shared Statistics study and identity.}
\item{path}{Trusted local attempt directory.}
\item{contract}{Registered warm serial timing contract.}
\item{action}{One of start, run, recover, report or audit, in lowercase.}
\item{slots}{Explicit zero-based unit indices.}
\item{retry, reason}{Explicit retry and recovery controls.}
}
\description{Measures a shared operation and its incremental consumer, and
a separately scoped fresh standalone replay. Attempts and observed
time stay separate from scientific results. Audit verifies scientific
replay and recorded accounting without measuring replay time.}
\value{Ledger state, accounting report or audit report, as requested.}
