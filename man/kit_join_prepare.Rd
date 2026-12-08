\name{kit_join_prepare}
\alias{kit_join_prepare}
\title{kit_join_prepare}
\usage{
kit_join_prepare(files, waves, id_col = "id", keep_cols = NULL, mode = c("wide", "long"), join_type = c("full", "left"), recode_missing = TRUE, out_dir = NULL)
}
\arguments{
  \item{files}{Parameter \code{files}.}
  \item{waves}{Parameter \code{waves}.}
  \item{id_col}{Parameter \code{id_col}.}
  \item{keep_cols}{Parameter \code{keep_cols}.}
  \item{mode}{Parameter \code{mode}.}
  \item{join_type}{Parameter \code{join_type}.}
  \item{recode_missing}{Parameter \code{recode_missing}.}
  \item{out_dir}{Parameter \code{out_dir}.}
}
\description{
Part of the \pkg{kitmcp} local MCP server and setup utilities.
}
\value{
A structured list or character string.
}
