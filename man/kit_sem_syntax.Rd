\name{kit_sem_syntax}
\alias{kit_sem_syntax}
\title{Generate Guardrailed lavaan/JASP SEM Syntax}
\usage{
kit_sem_syntax(
  model = c("lgm", "lbm", "riclpm"),
  vars_x = NULL,
  vars_y = NULL,
  error_vars_x = NULL,
  error_vars_y = NULL,
  rel_x = NULL,
  rel_y = NULL,
  si = TRUE,
  si_preset = c("wle_bechger", "sum_omega", "custom"),
  score_artifact_id_x = NULL,
  score_artifact_id_y = NULL,
  suffix_x = "",
  suffix_y = "",
  out_dir = NULL
)
}
\arguments{
\item{model}{Model type: lgm, lbm, or riclpm.}
\item{vars_x}{Optional variable names for X.}
\item{vars_y}{Optional variable names for Y (RI-CLPM).}
\item{error_vars_x}{Optional error variances for X.}
\item{error_vars_y}{Optional error variances for Y.}
\item{rel_x}{Optional reliabilities for X.}
\item{rel_y}{Optional reliabilities for Y.}
\item{si}{If TRUE, apply Single-Indicator (SI) reliability correction.}
\item{si_preset}{Default SI pair: "wle_bechger" (WLE + Bechger reliability), "sum_omega" (Sum score + McDonald's omega), or "custom" (allowed without blocking).}
\item{score_artifact_id_x}{Authoritative score_artifact_id for X.}
\item{score_artifact_id_y}{Authoritative score_artifact_id for Y.}
\item{suffix_x}{Optional variable suffix for X.}
\item{suffix_y}{Optional variable suffix for Y.}
\item{out_dir}{Optional output directory for saved .lav syntax file.}
}
\value{
A guardrailed kitmcp result list with lavaan_syntax and syntax_path.
}
\description{
Generates guardrailed lavaan/JASP syntax for LGM, Latent Basis LBM, and RI-CLPM with SI correction.
}
