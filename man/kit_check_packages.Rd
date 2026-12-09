\name{kit_check_packages}
\alias{kit_check_packages}
\title{Soft Package Allowlist Guardrail}
\usage{
kit_check_packages(packages, allow_external = FALSE)
}
\arguments{
  \item{packages}{Character vector of R package names requested for an analysis.}
  \item{allow_external}{Logical; if \code{FALSE} (default), non-\pkg{kitverse} packages such as \code{TAM} are soft-blocked. If \code{TRUE}, external packages are allowed with an explicit disclaimer warning.}
}
\description{
Checks whether requested R packages belong to the \pkg{kitverse}/\pkg{kitmcp} dependency ecosystem before running custom R code.
}
\value{
A structured \code{kit_result} list.
}
