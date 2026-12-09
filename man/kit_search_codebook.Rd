\name{kit_search_codebook}
\alias{kit_search_codebook}
\title{Search the Built-in KIT Codebook}
\usage{
kit_search_codebook(
  query = "",
  domain = NULL,
  wave = NULL,
  respondent = NULL,
  limit = 20L,
  offset = 0L,
  reverse_only = FALSE,
  pcm_only = FALSE,
  include_label = TRUE,
  max_label_chars = 60L,
  compact = TRUE
)
}
\arguments{
\item{query}{Optional 1-3 short Chinese/English keywords (AND-first, fallback-OR).}
\item{domain}{Optional domain or subscale filter.}
\item{wave}{Optional wave filter (supports M24, 24M, M36, or Chinese age expressions with exact token matching).}
\item{respondent}{Optional respondent filter (parent, childcare_teacher, child_adolescent, or Chinese aliases).}
\item{limit}{Maximum items per page (default 20L, hard cap 80L).}
\item{offset}{Pagination offset (default 0L).}
\item{reverse_only}{If TRUE, return only reverse-coded items.}
\item{pcm_only}{If TRUE, return only PCM-eligible items.}
\item{include_label}{If TRUE, include truncated Chinese item labels.}
\item{max_label_chars}{Maximum characters per item label (default 60L, cap 120L).}
\item{compact}{If TRUE (default), omit redundant columns from items to minimize token usage.}
}
\value{
A guardrailed kitmcp result list with matched_summary, summary_table_md, items, warnings, and provenance_footer.
}
\description{
Searches the full 2,603-item KIT codebook (parent, childcare_teacher, child_adolescent) with token-safe pagination and psychometric trap warnings.
}
