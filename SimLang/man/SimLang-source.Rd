\name{sl_read}
\alias{sl_read}
\alias{sl_parse_source}
\alias{sl_compile}
\title{Read and interpret native SimLang source}
\description{Read raw source bytes, parse native source, or elaborate the restricted frozen Normal-mean scientific profile. Parsing is not scientific admission or execution.}
\usage{
sl_read(path)
sl_parse_source(source, mode = c("module", "expression"), max_depth = 100L)
sl_compile(source, namespace, revision, study = NULL, capability = NULL)
}
\arguments{
\item{path}{Native source file path.}
\item{source}{Raw source bytes.}
\item{mode}{Module or expression parsing.}
\item{max_depth}{Parser depth limit.}
\item{namespace,revision}{Explicit scientific identity strings.}
\item{capability}{Optional \code{"common_scientific"} for the bounded RC1 static scientific candidate or \code{"common_probability"} for RC2 graphs.}
\item{study}{Optional exact study name selecting the scoped C1 common static elaboration path. The default NULL preserves the inherited compiler; no automatic fallback.}
}
\value{Raw bytes, a parsed AST, or a restricted static scientific candidate, respectively.}
\details{The selected-study path is developmental and limited to the supported inline finite design, direct-draw observation, reusable method, scalar scenario estimand and registered reusable RMSE metric profile. It retains unresolved obligations and is not executable. No general scientific normalization or admission is claimed.}
