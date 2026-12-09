\name{kit_check_dif}
\alias{kit_check_dif}
\title{Check Group Differential Item Functioning via kits::kits_dif}
\usage{
kit_check_dif(
  artifact_id_or_path,
  items,
  group_col,
  wave_col = "wave",
  wave = NULL,
  dataset_source = "auto",
  already_reverse_coded = FALSE,
  out_dir = NULL
)
}
\arguments{
\item{artifact_id_or_path}{CSV/SAV path or artifact_id.}
\item{items}{Character vector of item names.}
\item{group_col}{Grouping column name (each group must have n >= 10).}
\item{wave_col}{Wave column name.}
\item{wave}{Optional single wave to subset before DIF testing.}
\item{dataset_source}{Dataset source or "auto".}
\item{already_reverse_coded}{Set TRUE only after reverse-coded items have been reversed.}
\item{out_dir}{Optional output directory.}
}
\value{
A guardrailed kitmcp result list with DIF diagnostics, summary_table_md, and reproducible_r_code.
}
\description{
Tests group-level Differential Item Functioning (DIF) using kits::kits_dif() with an n >= 10 per-group privacy gate.
}
