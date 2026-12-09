\name{kit_mcp_unregister}
\alias{kit_mcp_unregister}
\title{Remove kitmcp Registration from AI Agent Clients}
\usage{
kit_mcp_unregister(clients = "all", backup = TRUE, config_paths = NULL)
}
\arguments{
  \item{clients}{Character vector of clients or \code{"all"} to unregister from all registered clients.}
  \item{backup}{Logical; create a \code{.bak} backup before modifying an existing config file.}
  \item{config_paths}{Optional named list of override config file paths for testing.}
}
\description{
Safely removes only the \pkg{kitmcp} server entry while preserving all other MCP servers and settings.
}
\value{
A list with \code{status} and \code{unregistered}.
}
