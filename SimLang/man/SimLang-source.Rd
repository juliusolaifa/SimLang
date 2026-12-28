\name{sl_read}
\alias{sl_read}
\alias{sl_parse_source}
\alias{sl_compile}
\title{Read and interpret native SimLang source}
\description{Read raw source bytes, parse native source, or elaborate the restricted frozen Normal-mean scientific profile. Parsing is not scientific admission or execution.}
\usage{
sl_read(path)
sl_parse_source(source, mode = c("module", "expression"), max_depth = 100L)
sl_compile(source, namespace, revision)
}
\arguments{
\item{path}{Native source file path.}
\item{source}{Raw source bytes.}
\item{mode}{Module or expression parsing.}
\item{max_depth}{Parser depth limit.}
\item{namespace,revision}{Explicit scientific identity strings.}
}
\value{Raw bytes, a parsed AST, or the restricted scientific intermediate representation, respectively.}
