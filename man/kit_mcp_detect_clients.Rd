\name{kit_mcp_detect_clients}
\alias{kit_mcp_detect_clients}
\title{Detect Installed AI Agent Clients}
\usage{
kit_mcp_detect_clients(config_paths = NULL)
}
\arguments{
  \item{config_paths}{Optional named list of override config file paths for testing.}
}
\description{
Detects installed AI Agent clients (Antigravity, Claude Desktop, Claude Code, Gemini CLI, Codex, Cursor) and checks whether \pkg{kitmcp} is already registered.
}
\value{
A data frame with columns \code{client}, \code{detected}, \code{config_path}, \code{config_exists}, and \code{registered}.
}
