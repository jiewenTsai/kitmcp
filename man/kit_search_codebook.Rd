\name{kit_search_codebook}
\alias{kit_search_codebook}
\title{Search Full KIT Codebook with Token-Safe Pagination}
\usage{
kit_search_codebook(query = "", domain = NULL, wave = NULL, respondent = NULL, limit = 25L, include_label = TRUE, max_label_chars = 50L)
}
\arguments{
  \item{query}{Chinese or English keyword(s) to match against variable name, domain, subscale, item label, or trap warning.}
  \item{domain}{Optional domain or subscale filter.}
  \item{wave}{Optional wave filter (e.g., \code{"M24"}, \code{"M36"}).}
  \item{respondent}{Optional respondent filter: \code{"parent"}, \code{"childcare_teacher"}, or \code{"child_adolescent"}.}
  \item{limit}{Maximum number of items returned (default 25, hard cap 80) to prevent LLM token overflow.}
  \item{include_label}{Logical; include truncated item labels in returned items.}
  \item{max_label_chars}{Maximum characters per item label (default 50, max 120).}
}
\description{
Searches the bundled 2,603-item KIT codebook (\code{parent}, \code{childcare_teacher}, \code{child_adolescent}) with curated workshop guardrail overrides and token-safe pagination.
}
\value{
A structured \code{kit_result} list containing \code{n_matched}, \code{n_returned}, \code{truncated}, \code{matched_summary}, \code{summary_table_md}, and \code{items}.
}
