\name{kit_score_wle}
\alias{kit_score_wle}
\title{kit_score_wle}
\usage{
kit_score_wle(artifact_id_or_path, id_col = "id", wave_col = "wave", items, dataset_source = "data1", ceiling_warn = 0.05, ceiling_crit = 0.15, floor_warn = 0.05, floor_crit = 0.15, out_dir = NULL)
}
\arguments{
  \item{artifact_id_or_path}{Parameter \code{artifact_id_or_path}.}
  \item{id_col}{Parameter \code{id_col}.}
  \item{wave_col}{Parameter \code{wave_col}.}
  \item{items}{Parameter \code{items}.}
  \item{dataset_source}{Parameter \code{dataset_source}.}
  \item{ceiling_warn}{Parameter \code{ceiling_warn}.}
  \item{ceiling_crit}{Parameter \code{ceiling_crit}.}
  \item{floor_warn}{Parameter \code{floor_warn}.}
  \item{floor_crit}{Parameter \code{floor_crit}.}
  \item{out_dir}{Parameter \code{out_dir}.}
}
\description{
Part of the \pkg{kitmcp} local MCP server and setup utilities.
}
\value{
A structured list or character string.
}
