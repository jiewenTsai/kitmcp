# Idempotent, non-destructive MCP client detection and registration

ktv_mcp_clients <- function() {
  c("antigravity", "claude_desktop", "claude_code", "gemini_cli", "codex", "cursor")
}

ktv_mcp_home <- function() {
  sys <- Sys.info()[["sysname"]]
  if (identical(sys, "Windows")) {
    normalizePath(Sys.getenv("USERPROFILE", unset = path.expand("~")), winslash = "/", mustWork = FALSE)
  } else {
    normalizePath("~", winslash = "/", mustWork = FALSE)
  }
}

ktv_mcp_entry <- function(lib_paths = NULL, workspace = NULL) {
  rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  rscript <- normalizePath(rscript, winslash = "/", mustWork = FALSE)

  lib_expr <- if (!is.null(lib_paths) && length(lib_paths) > 0L) {
    lp_vec <- vapply(
      normalizePath(lib_paths, winslash = "/", mustWork = FALSE),
      function(p) paste(deparse(p, width.cutoff = 500L), collapse = ""),
      character(1)
    )
    sprintf(".libPaths(c(%s, .libPaths())); ", paste(lp_vec, collapse = ", "))
  } else {
    ""
  }
  expr <- sprintf("%skitmcp::kit_mcp_serve()", lib_expr)

  entry <- list(
    command = rscript,
    args = c("--vanilla", "--slave", "-e", expr)
  )
  if (!is.null(workspace) && nzchar(workspace)) {
    entry$env <- list(KITMCP_ROOT = normalizePath(workspace, winslash = "/", mustWork = FALSE))
  }
  entry
}

ktv_toml_escape <- function(s) {
  s <- gsub("\\\\", "\\\\\\\\", s)
  gsub('"', '\\\\"', s, fixed = TRUE)
}

ktv_toml_section_block <- function(entry) {
  lines <- c(
    "[mcp_servers.kitmcp]",
    sprintf('command = "%s"', ktv_toml_escape(entry$command)),
    sprintf('args = ["--vanilla", "--slave", "-e", "%s"]', ktv_toml_escape(entry$args[4L]))
  )
  if (!is.null(entry$env) && !is.null(entry$env$KITMCP_ROOT)) {
    lines <- c(
      lines,
      "",
      "[mcp_servers.kitmcp.env]",
      sprintf('KITMCP_ROOT = "%s"', ktv_toml_escape(entry$env$KITMCP_ROOT))
    )
  }
  lines
}

ktv_toml_strip_kitmcp <- function(lines) {
  if (length(lines) == 0L) return(character(0))
  out <- character(0)
  skip <- FALSE
  for (ln in lines) {
    tr <- trimws(ln)
    if (grepl("^\\[.*\\]$", tr)) {
      if (tr %in% c("[mcp_servers.kitmcp]", "[mcp_servers.kitmcp.env]")) {
        skip <- TRUE
        next
      } else {
        skip <- FALSE
      }
    }
    if (!skip) out <- c(out, ln)
  }
  # Trim trailing blank lines
  while (length(out) > 0L && !nzchar(trimws(out[length(out)]))) {
    out <- out[-length(out)]
  }
  out
}

ktv_is_registered_file <- function(client, path) {
  if (!file.exists(path)) return(FALSE)
  if (identical(client, "codex")) {
    lines <- tryCatch(readLines(path, warn = FALSE, encoding = "UTF-8"), error = function(e) character(0))
    return(any(trimws(lines) == "[mcp_servers.kitmcp]"))
  }
  obj <- tryCatch(jsonlite::read_json(path, simplifyVector = FALSE), error = function(e) NULL)
  is.list(obj) && is.list(obj$mcpServers) && !is.null(obj$mcpServers$kitmcp)
}

kit_mcp_detect_clients <- function(config_paths = NULL) {
  clients <- ktv_mcp_clients()
  sys <- Sys.info()[["sysname"]]
  home <- ktv_mcp_home()
  localapp <- if (identical(sys, "Windows")) {
    normalizePath(Sys.getenv("LOCALAPPDATA", unset = file.path(home, "AppData", "Local")), winslash = "/", mustWork = FALSE)
  } else {
    ""
  }

  rows <- lapply(clients, function(cl) {
    cfg <- if (!is.null(config_paths) && !is.null(config_paths[[cl]])) {
      normalizePath(config_paths[[cl]], winslash = "/", mustWork = FALSE)
    } else {
      kit_mcp_config_path(cl)
    }
    exists_cfg <- file.exists(cfg)
    detected <- exists_cfg || switch(
      cl,
      antigravity = dir.exists(file.path(home, ".gemini", "antigravity")),
      claude_desktop = dir.exists(dirname(cfg)) ||
        (identical(sys, "Windows") && dir.exists(file.path(localapp, "AnthropicClaude"))) ||
        (identical(sys, "Darwin") && dir.exists("/Applications/Claude.app")),
      claude_code = nzchar(Sys.which("claude")),
      gemini_cli = nzchar(Sys.which("gemini")),
      codex = nzchar(Sys.which("codex")) || dir.exists(dirname(cfg)),
      cursor = nzchar(Sys.which("cursor")) || dir.exists(dirname(cfg)) ||
        (identical(sys, "Darwin") && dir.exists("/Applications/Cursor.app")),
      FALSE
    )
    data.frame(
      client = cl,
      detected = isTRUE(detected),
      config_path = cfg,
      config_exists = isTRUE(exists_cfg),
      registered = ktv_is_registered_file(cl, cfg),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

ktv_atomic_write <- function(lines, path, backup = TRUE) {
  parent <- dirname(path)
  if (!dir.exists(parent)) dir.create(parent, recursive = TRUE, showWarnings = FALSE)
  if (isTRUE(backup) && file.exists(path)) {
    file.copy(path, paste0(path, ".bak"), overwrite = TRUE)
  }
  tmp <- tempfile(pattern = ".kitmcp_tmp_", tmpdir = parent)
  on.exit(if (file.exists(tmp)) unlink(tmp), add = TRUE)
  writeLines(enc2utf8(lines), tmp, useBytes = TRUE)
  ok <- file.rename(tmp, path)
  if (!isTRUE(ok)) {
    ok <- file.copy(tmp, path, overwrite = TRUE)
    unlink(tmp)
  }
  isTRUE(ok)
}

ktv_rule_block <- function() {
  c(
    "<!-- kitmcp-rule:start -->",
    "## kitmcp Output Rule",
    "After calling any `kitmcp` tool, structure your reply in 4 parts: (1) concise summary metrics without raw participant IDs or rows, (2) any `warnings` or `blocked_reasons`, (3) `reproducible_r_code` or `lavaan_syntax` if returned, and (4) ALWAYS copy the exact `provenance_footer` verbatim onto the very last line of your reply (`[\u4f86\u6e90\uff1a...]` or `[\u4f86\u6e90\uff1a... \uff5c \u8b66\u8a9e\uff1a...]`).",
    "<!-- kitmcp-rule:end -->"
  )
}

ktv_rule_strip <- function(lines) {
  if (length(lines) == 0L) return(character(0))
  out <- character(0)
  skip <- FALSE
  for (ln in lines) {
    tr <- trimws(ln)
    if (identical(tr, "<!-- kitmcp-rule:start -->")) {
      skip <- TRUE
      next
    }
    if (identical(tr, "<!-- kitmcp-rule:end -->")) {
      skip <- FALSE
      next
    }
    if (!skip) out <- c(out, ln)
  }
  while (length(out) > 0L && !nzchar(trimws(out[length(out)]))) {
    out <- out[-length(out)]
  }
  out
}

ktv_client_rule_path <- function(client, rule_paths = NULL) {
  if (!is.null(rule_paths) && !is.null(rule_paths[[client]])) {
    return(normalizePath(rule_paths[[client]], winslash = "/", mustWork = FALSE))
  }
  home <- ktv_mcp_home()
  if (client %in% c("antigravity", "gemini_cli")) {
    return(file.path(home, ".gemini", "GEMINI.md"))
  }
  if (identical(client, "claude_code")) {
    return(file.path(home, ".claude", "CLAUDE.md"))
  }
  NULL
}

kit_mcp_register <- function(clients = "auto",
                             lib_paths = NULL,
                             workspace = NULL,
                             backup = TRUE,
                             dry_run = FALSE,
                             install_rules = TRUE,
                             config_paths = NULL,
                             rule_paths = NULL) {
  det <- kit_mcp_detect_clients(config_paths = config_paths)
  target_clients <- if (identical(clients, "auto")) {
    det$client[det$detected]
  } else {
    bad <- setdiff(clients, ktv_mcp_clients())
    if (length(bad) > 0L) {
      stop("Unknown client(s): ", paste(bad, collapse = ", "), call. = FALSE)
    }
    unique(clients)
  }

  if (length(target_clients) == 0L) {
    return(list(
      status = "none_detected",
      registered = character(0),
      skipped = character(0),
      details = data.frame(
        client = character(0),
        config_path = character(0),
        action = character(0),
        stringsAsFactors = FALSE
      )
    ))
  }

  entry <- ktv_mcp_entry(lib_paths = lib_paths, workspace = workspace)
  reg_ok <- character(0)
  skipped <- character(0)
  detail_rows <- lapply(target_clients, function(cl) {
    cfg <- det$config_path[det$client == cl][1L]
    action <- "unchanged"

    if (identical(cl, "codex")) {
      old_lines <- if (file.exists(cfg)) {
        tryCatch(readLines(cfg, warn = FALSE, encoding = "UTF-8"), error = function(e) NULL)
      } else {
        character(0)
      }
      if (is.null(old_lines)) {
        skipped <<- c(skipped, cl)
        action <- "skipped_unreadable"
      } else {
        clean_lines <- ktv_toml_strip_kitmcp(old_lines)
        block <- ktv_toml_section_block(entry)
        new_lines <- if (length(clean_lines) > 0L) c(clean_lines, "", block) else block
        if (isTRUE(dry_run)) {
          action <- "dry_run"
        } else if (ktv_atomic_write(new_lines, cfg, backup = backup)) {
          reg_ok <<- c(reg_ok, cl)
          action <- "registered"
        } else {
          skipped <<- c(skipped, cl)
          action <- "write_failed"
        }
      }
    } else {
      obj <- if (file.exists(cfg)) {
        tryCatch(jsonlite::read_json(cfg, simplifyVector = FALSE), error = function(e) NULL)
      } else {
        list()
      }
      if (is.null(obj) || !is.list(obj)) {
        skipped <<- c(skipped, cl)
        action <- "skipped_invalid_json"
      } else {
        if (is.null(obj$mcpServers) || !is.list(obj$mcpServers)) {
          obj$mcpServers <- list()
        }
        obj$mcpServers$kitmcp <- entry
        json_txt <- as.character(jsonlite::toJSON(obj, pretty = TRUE, auto_unbox = TRUE))
        if (isTRUE(dry_run)) {
          action <- "dry_run"
        } else if (ktv_atomic_write(json_txt, cfg, backup = backup)) {
          reg_ok <<- c(reg_ok, cl)
          action <- "registered"
        } else {
          skipped <<- c(skipped, cl)
          action <- "write_failed"
        }
      }
    }

    data.frame(client = cl, config_path = cfg, action = action, stringsAsFactors = FALSE)
  })

  rules_updated <- character(0)
  if (isTRUE(install_rules) && !isTRUE(dry_run) && length(reg_ok) > 0L) {
    rpaths <- unique(unlist(lapply(reg_ok, ktv_client_rule_path, rule_paths = rule_paths)))
    rpaths <- rpaths[!is.na(rpaths) & nzchar(rpaths)]
    for (rp in rpaths) {
      old_r <- if (file.exists(rp)) {
        tryCatch(readLines(rp, warn = FALSE, encoding = "UTF-8"), error = function(e) NULL)
      } else {
        character(0)
      }
      if (!is.null(old_r)) {
        clean_r <- ktv_rule_strip(old_r)
        new_r <- if (length(clean_r) > 0L) c(clean_r, "", ktv_rule_block()) else ktv_rule_block()
        if (ktv_atomic_write(new_r, rp, backup = backup)) {
          rules_updated <- c(rules_updated, rp)
        }
      }
    }
  }

  list(
    status = if (length(skipped) > 0L && length(reg_ok) == 0L) "failed" else if (isTRUE(dry_run)) "dry_run" else "ok",
    registered = reg_ok,
    skipped = skipped,
    rules_updated = rules_updated,
    details = do.call(rbind, detail_rows)
  )
}

kit_mcp_unregister <- function(clients = "all",
                               backup = TRUE,
                               remove_rules = TRUE,
                               config_paths = NULL,
                               rule_paths = NULL) {
  det <- kit_mcp_detect_clients(config_paths = config_paths)
  target_clients <- if (identical(clients, "all")) {
    det$client[det$registered]
  } else {
    bad <- setdiff(clients, ktv_mcp_clients())
    if (length(bad) > 0L) {
      stop("Unknown client(s): ", paste(bad, collapse = ", "), call. = FALSE)
    }
    unique(clients)
  }

  removed <- character(0)
  for (cl in target_clients) {
    cfg <- det$config_path[det$client == cl][1L]
    if (!file.exists(cfg)) next
    if (identical(cl, "codex")) {
      old_lines <- tryCatch(readLines(cfg, warn = FALSE, encoding = "UTF-8"), error = function(e) NULL)
      if (!is.null(old_lines)) {
        new_lines <- ktv_toml_strip_kitmcp(old_lines)
        if (ktv_atomic_write(new_lines, cfg, backup = backup)) removed <- c(removed, cl)
      }
    } else {
      obj <- tryCatch(jsonlite::read_json(cfg, simplifyVector = FALSE), error = function(e) NULL)
      if (is.list(obj) && is.list(obj$mcpServers) && !is.null(obj$mcpServers$kitmcp)) {
        obj$mcpServers$kitmcp <- NULL
        json_txt <- as.character(jsonlite::toJSON(obj, pretty = TRUE, auto_unbox = TRUE))
        if (ktv_atomic_write(json_txt, cfg, backup = backup)) removed <- c(removed, cl)
      }
    }
  }

  rules_cleaned <- character(0)
  if (isTRUE(remove_rules) && length(removed) > 0L) {
    rpaths <- unique(unlist(lapply(removed, ktv_client_rule_path, rule_paths = rule_paths)))
    rpaths <- rpaths[!is.na(rpaths) & nzchar(rpaths)]
    for (rp in rpaths) {
      if (!file.exists(rp)) next
      old_r <- tryCatch(readLines(rp, warn = FALSE, encoding = "UTF-8"), error = function(e) NULL)
      if (!is.null(old_r) && any(trimws(old_r) == "<!-- kitmcp-rule:start -->")) {
        clean_r <- ktv_rule_strip(old_r)
        if (ktv_atomic_write(clean_r, rp, backup = backup)) {
          rules_cleaned <- c(rules_cleaned, rp)
        }
      }
    }
  }

  list(status = "ok", unregistered = removed, rules_cleaned = rules_cleaned)
}
