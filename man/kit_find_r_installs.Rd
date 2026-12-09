\name{kit_find_r_installs}
\alias{kit_find_r_installs}
\title{Find Installed R Versions and kitmcp Versions}
\usage{
kit_find_r_installs(probe = TRUE)
}
\arguments{
  \item{probe}{Logical; probe non-current \code{Rscript} binaries to read their R and \pkg{kitmcp} versions.}
}
\description{
Discovers installed R binaries on Windows, macOS, or Linux and checks which version of \pkg{kitmcp} is installed in each.
}
\value{
A data frame with columns \code{rscript_path}, \code{r_version}, \code{kitmcp_version}, and \code{is_current}.
}
