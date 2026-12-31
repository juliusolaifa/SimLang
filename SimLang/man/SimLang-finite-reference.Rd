\name{sl_finite_bounded_reference}
\alias{sl_finite_bounded_reference}
\title{Evaluate coverage under one shared bounded reference}
\usage{
sl_finite_bounded_reference(source, namespace, revision, study, path,
  scenario, evaluation, lower, upper)
}
\arguments{
\item{source, namespace, revision, study}{Exact native M1 study source and identity.}
\item{path}{Trusted local event directory.}
\item{scenario, evaluation}{Exact registered scenario and scalar Student coverage evaluation name.}
\item{lower, upper}{Exactly representable finite decimal endpoints enclosing the source reference.}
}
\description{Reconstructs a deterministic enclosure of one fixed reference
shared by all registered units. The admitted closed intervals use one common
reference completion. An unavailable interval withholds the joint result.}
\value{A source and snapshot-bound deterministic completion result.}
