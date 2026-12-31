\name{sl_finite_paired_normal}
\alias{sl_finite_paired_normal}
\title{Evaluate a registered paired Normal contrast}
\usage{
sl_finite_paired_normal(source, namespace, revision, left, right, action,
  units = NULL, receipts = NULL)
}
\arguments{
\item{source, namespace, revision}{Exact W2F native source and registered identity.}
\item{left, right}{Exact distinct scenario identities of the registered comparison.}
\item{action}{One of plan, run, evaluate or marginal, in lowercase.}
\item{units}{Distinct one-based pair indices for execution.}
\item{receipts}{Exact pair receipts for evaluation.}
}
\description{Registers explicit left-anchored shared Normal primitives and
uses both source marginal laws. The scientific comparison is a signed
Normal mean error difference. Monte Carlo uncertainty is conditional on
the registered fixed iid pair model and a complete admitted cohort.}
\value{Selected pair plan, runnable evidence, marginal point contrast or paired evaluation.}
