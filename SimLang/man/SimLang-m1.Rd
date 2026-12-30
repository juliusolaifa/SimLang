\name{sl_m1_compile}
\alias{sl_m1_compile}
\alias{sl_m1_plan}
\title{Verify a bounded M1 scientific module}
\usage{sl_m1_compile(source, namespace, revision, study)
sl_m1_plan(source, namespace, revision, study, candidate = NULL)}
\arguments{
\item{source}{Exact raw native SimLang module bytes.}
\item{candidate}{Optional static candidate to check against fresh source verification.}
\item{namespace, revision, study}{Exact source namespace, revision and study identifier.}
}
\value{A replayable scientific IR candidate or a prospective fixed-cohort plan. Compilation does not grant dispatch or admit scientific evidence.}
\description{The explicit M1 profile resolves registered scalar native method
procedures, typed outputs and fixed-cohort evaluation requests. The existing
compiler and registered execution routes retain their own defaults.}
