\name{kit_check_drift}
\alias{kit_check_drift}
\title{Check Cross-Wave Item Drift via kits::kits_drift}
\usage{
kit_check_drift(
  artifact_id_or_path,
  items,
  wave_col = "wave",
  ref_wave = NULL,
  target_wave = NULL,
  cut = 2,
  min_n = 30L,
  dataset_source = "auto",
  already_reverse_coded = FALSE,
  out_dir = NULL
)
}
\arguments{
\item{artifact_id_or_path}{Long-format CSV/SAV path or artifact_id.}
\item{items}{Character vector of item names.}
\item{wave_col}{Wave column name.}
\item{ref_wave}{Reference wave name (defaults to first wave).}
\item{target_wave}{Target wave name (defaults to last wave).}
\item{cut}{Drift residual cutoff (default 2).}
\item{min_n}{Minimum sample size per item (default 30L).}
\item{dataset_source}{Dataset source or "auto".}
\item{already_reverse_coded}{Set TRUE only after reverse-coded items have been reversed.}
\item{out_dir}{Optional output directory.}
}
\value{
A guardrailed kitmcp result list with drift diagnostics, summary_table_md, and reproducible_r_code.
}
\description{
Tests cross-wave item parameter drift between two waves using kits::kits_drift() inside a callr subprocess.
}
