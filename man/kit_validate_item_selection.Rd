\name{kit_validate_item_selection}
\alias{kit_validate_item_selection}
\title{Validate Selected KIT Items Against Psychometric Guardrails}
\usage{
kit_validate_item_selection(
  items,
  dataset_source = "auto",
  allow_custom_items = TRUE,
  already_reverse_coded = FALSE
)
}
\arguments{
\item{items}{Character vector of item names.}
\item{dataset_source}{Expected dataset source, or "auto" (default) to allow any single source while blocking cross-source mixing.}
\item{allow_custom_items}{If TRUE, allow unindexed items with a warning.}
\item{already_reverse_coded}{If TRUE, allow reverse-coded items after the user has reversed them.}
}
\value{
A guardrailed kitmcp result list with status ok, warning, or blocked.
}
\description{
Validates item selections for construct pollution, cross-source mixing, PCM eligibility, and reverse-coded items.
}
