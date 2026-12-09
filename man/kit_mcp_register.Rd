\name{kit_mcp_register}
\alias{kit_mcp_register}
\title{Safely Register kitmcp in AI Agent Clients}
\usage{
kit_mcp_register(clients = "auto", lib_paths = NULL, workspace = NULL, backup = TRUE, dry_run = FALSE, install_rules = TRUE, prefer = c("newest_kitmcp", "current", "newest_r"), probe_r = is.null(config_paths), config_paths = NULL, rule_paths = NULL)
}
\arguments{
  \item{clients}{Character vector of clients or \code{"auto"} to register only detected installed clients.}
  \item{lib_paths}{Optional library paths to prepend in the MCP launch command.}
  \item{workspace}{Optional approved workspace root directory for \code{KITMCP_ROOT}.}
  \item{backup}{Logical; create a \code{.bak} backup before modifying an existing config file.}
  \item{dry_run}{Logical; inspect planned actions without writing files.}
  \item{install_rules}{Logical; safely append marker-delimited output rules to supported client rule files (e.g., \code{GEMINI.md}, \code{CLAUDE.md}).}
  \item{prefer}{When multiple R versions exist, prefer \code{"newest_kitmcp"}, \code{"current"}, or \code{"newest_r"}.}
  \item{probe_r}{Logical; probe other R installations on the machine.}
  \item{config_paths}{Optional named list of override config file paths for testing.}
  \item{rule_paths}{Optional named list of override rule file paths for testing.}
}
\description{
Idempotently merges the \pkg{kitmcp} server entry into JSON or TOML client configuration files without overwriting existing MCP servers or non-MCP settings.
}
\value{
A list with \code{status}, \code{registered}, \code{skipped}, \code{warnings}, \code{rscript_selected}, \code{rules_updated}, and \code{details}.
}
