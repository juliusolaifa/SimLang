\name{sl_m2_compile}
\alias{sl_m2_compile}
\alias{sl_m2_plan}
\title{Verify a bounded M2 scientific module}
\usage{sl_m2_compile(source, namespace, revision, study)
sl_m2_plan(source, namespace, revision, study, candidate = NULL)}
\arguments{
\item{source}{Exact raw native SimLang module bytes.}
\item{candidate}{Optional static candidate to check against fresh source verification.}
\item{namespace, revision, study}{Exact source namespace, revision and study identifier.}
}
\value{A replayable scientific IR candidate or a prospective fixed-cohort plan. Compilation does not grant dispatch or admit scientific evidence.}
\description{The M2 profile resolves the authorized bivariate identity-Normal study
with structured targets, typed output ports and complete-cohort first moments.
The static candidate and prospective plan carry no execution authorization.}
