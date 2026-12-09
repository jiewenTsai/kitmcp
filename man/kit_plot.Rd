\name{kit_plot}
\alias{kit_plot}
\title{Render Privacy-Safe Aggregate PNG Plots}
\usage{
kit_plot(
  kind = c("trajectory", "ability_dist", "item_fit", "item_map"),
  score_artifact_id,
  title = NULL,
  out_dir = NULL
)
}
\arguments{
\item{kind}{Plot kind: trajectory, ability_dist, item_fit, or item_map (kits::autoplot).}
\item{score_artifact_id}{score_artifact_id returned by kit_score_wle.}
\item{title}{Optional custom plot title.}
\item{out_dir}{Optional output directory within workspace.}
}
\value{
A guardrailed kitmcp result list with plot_artifact_id, plot_path, and reproducible_r_code.
}
\description{
Renders privacy-safe aggregate PNG plots using ggplot2 and kits autoplot without individual points or IDs.
}
