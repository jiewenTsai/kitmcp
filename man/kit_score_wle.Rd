\name{kit_score_wle}
\alias{kit_score_wle}
\title{Run Pure kits PCM/WLE Scoring with Psychometric Guardrails}
\usage{
kit_score_wle(
  artifact_id_or_path,
  id_col = "id",
  wave_col = "wave",
  items,
  dataset_source = "auto",
  already_reverse_coded = FALSE,
  ceiling_warn = 0.05,
  ceiling_crit = 0.15,
  floor_warn = 0.05,
  floor_crit = 0.15,
  out_dir = NULL
)
}
\arguments{
\item{artifact_id_or_path}{Long-format CSV/SAV path or artifact_id.}
\item{id_col}{Participant ID column name.}
\item{wave_col}{Wave column name.}
\item{items}{Character vector of item names.}
\item{dataset_source}{Dataset source or "auto" (default).}
\item{already_reverse_coded}{Set TRUE only after reverse-coded items have been reversed.}
\item{ceiling_warn}{Ceiling warning threshold (default 0.05).}
\item{ceiling_crit}{Ceiling critical threshold (default 0.15).}
\item{floor_warn}{Floor warning threshold (default 0.05).}
\item{floor_crit}{Floor critical threshold (default 0.15).}
\item{out_dir}{Optional output directory within workspace.}
}
\value{
A guardrailed kitmcp result list with score_artifact_id, reliability, summary_table_md, warnings, and reproducible_r_code.
}
\description{
Calibrates Partial Credit Model items and scores person WLE abilities using kits inside a callr subprocess.
}
