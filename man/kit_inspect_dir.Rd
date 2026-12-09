\name{kit_inspect_dir}
\alias{kit_inspect_dir}
\title{Safely Inspect Local Directory Metadata}
\usage{
kit_inspect_dir(
  path,
  max_full_read_mb = 50,
  deep_scan = FALSE,
  max_cols_preview = 30L
)
}
\arguments{
\item{path}{Local directory path within the allowed workspace.}
\item{max_full_read_mb}{Size threshold in MB above which only schema is read.}
\item{deep_scan}{If TRUE, read full files up to max_full_read_mb; default FALSE uses fast 200-row sampling for files > 2 MB.}
\item{max_cols_preview}{Maximum column names to return per file (default 30L).}
}
\value{
A guardrailed kitmcp result list with file metadata and summary_table_md (zero participant IDs or rows).
}
\description{
Inspects local .sav/.csv files inside a callr subprocess without exposing participant IDs or raw rows.
}
