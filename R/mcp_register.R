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

ktv_current_rscript <- function() {
  rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  rscript <- normalizePath(rscript, winslash = "/", mustWork = FALSE)
  ktv_stable_rscript(rscript)
}

# A path that survives an R upgrade: Homebrew's /opt/homebrew/bin/Rscript instead of
# .../Cellar/r/4.5.3/..., CRAN's R.framework/Resources (the "Current" link) instead of
# Versions/4.5/... -- but only when it is the same R as this one.
ktv_stable_rscript <- function(rscript) {
  if (.Platform$OS.type == "windows") return(rscript)
  home <- normalizePath(R.home(), mustWork = FALSE)
  for (cand in c("/Library/Frameworks/R.framework/Resources/bin/Rscript",
                 "/opt/homebrew/bin/Rscript", "/usr/local/bin/Rscript", "/usr/bin/Rscript")) {
    if (!file.exists(cand)) next
    # Same R when the candidate resolves into this R's home
    real <- normalizePath(cand, mustWork = FALSE)
    if (startsWith(real, paste0(home, "/")) || identical(dirname(dirname(real)), home)) return(cand)
    # Homebrew's bin/Rscript is a link to ../Cellar/r/<v>/bin/Rscript, a wrapper of lib/R/bin
    if (grepl("/Cellar/r/", real) && startsWith(home, sub("/bin/Rscript$", "", real))) return(cand)
  }
  rscript
}

ktv_probe_rscript <- function(rscript_path) {
  # Unset parent R library/home env vars so sibling R versions inspect their OWN
  # version-specific library rather than inheriting the calling R's R_LIBS_USER.
  env_vars <- c("R_LIBS_USER", "R_LIBS", "R_LIBS_SITE")
  old_vals <- Sys.getenv(env_vars, unset = NA_character_)
  on.exit({
    for (v in env_vars) {
      if (is.na(old_vals[[v]])) {
        Sys.unsetenv(v)
      } else {
        do.call(Sys.setenv, stats::setNames(list(old_vals[[v]]), v))
      }
    }
  }, add = TRUE)
  Sys.unsetenv(env_vars)

  res_probe <- tryCatch(
    suppressWarnings(system2(
      rscript_path,
      args = c(
        "--vanilla", "--slave", "-e",
        shQuote("cat('KITPROBE', as.character(getRversion()), if (all(vapply(c('kitmcp','kits','haven','jsonlite','callr','lavaan'), requireNamespace, logical(1), quietly=TRUE))) as.character(utils::packageVersion('kitmcp')) else '', .libPaths()[1L], sep='|')")
      ),
      stdout = TRUE,
      stderr = FALSE,
      # An R that AppLocker holds or that hangs must not stop registration
      timeout = 60
    )),
    error = function(e) character(0)
  )
  # Another R prints "WARNING: ignoring environment value of R_HOME" on stdout, without a line
  # break: keep only what follows the marker
  txt <- paste(res_probe, collapse = "\n")
  if (!grepl("KITPROBE|", txt, fixed = TRUE)) return(character(0))
  sub("^.*KITPROBE\\|", "", txt)
}

# R homes the R installer recorded in the registry (current user and machine, 64- and 32-bit
# views, the "Current Version" and every version subkey). Empty outside Windows.
ktv_windows_registry_r_homes <- function() {
  if (.Platform$OS.type != "windows") return(character(0))
  out <- character(0)
  for (hive in c("HCU", "HLM")) {
    for (key in c("SOFTWARE\\R-core\\R", "SOFTWARE\\R-core\\R64", "SOFTWARE\\WOW6432Node\\R-core\\R")) {
      reg <- tryCatch(utils::readRegistry(key, hive = hive, maxdepth = 2L), error = function(e) NULL)
      if (is.null(reg)) next
      if (!is.null(reg$InstallPath)) out <- c(out, reg$InstallPath)
      for (sub in reg) {
        if (is.list(sub) && !is.null(sub$InstallPath)) out <- c(out, sub$InstallPath)
      }
    }
  }
  out <- unique(normalizePath(as.character(out), winslash = "/", mustWork = FALSE))
  out[nzchar(out)]
}

kit_find_r_installs <- function(probe = TRUE) {
  cands <- ktv_current_rscript()
  sys <- Sys.info()[["sysname"]]

  if (identical(sys, "Windows")) {
    # Computer-lab images put R in many places: Program Files, Program Files (x86), C:/R or
    # D:/R, the per-user folder (no admin rights), or only in the registry / PATH.
    homes <- ktv_windows_registry_r_homes()
    roots <- unique(c(
      file.path(Sys.getenv("ProgramFiles", unset = "C:/Program Files"), "R"),
      file.path(Sys.getenv("ProgramFiles(x86)", unset = "C:/Program Files (x86)"), "R"),
      file.path(Sys.getenv("LOCALAPPDATA", unset = ""), "Programs", "R"),
      file.path(Sys.getenv("USERPROFILE", unset = ""), "Documents", "R"),
      "C:/R", "D:/R"
    ))
    roots <- roots[nzchar(roots) & dir.exists(roots)]
    for (rt in roots) {
      subs <- list.dirs(rt, full.names = TRUE, recursive = FALSE)
      homes <- c(homes, subs[grepl("^R-[0-9]+\\.[0-9]+", basename(subs))])
    }
    on_path <- Sys.which("Rscript.exe")
    if (nzchar(on_path)) cands <- c(cands, on_path)
    for (d in unique(homes[nzchar(homes) & dir.exists(homes)])) {
      for (sub_bin in c(file.path(d, "bin", "x64", "Rscript.exe"), file.path(d, "bin", "Rscript.exe"))) {
        if (file.exists(sub_bin)) {
          cands <- c(cands, sub_bin)
          break
        }
      }
    }
  } else if (identical(sys, "Darwin")) {
    fw <- "/Library/Frameworks/R.framework/Versions"
    if (dir.exists(fw)) {
      vers <- list.dirs(fw, full.names = TRUE, recursive = FALSE)
      vers <- vers[basename(vers) != "Current"]
      for (v in vers) {
        p <- file.path(v, "Resources", "bin", "Rscript")
        if (file.exists(p)) cands <- c(cands, p)
      }
    }
    for (p in c("/opt/homebrew/bin/Rscript", "/usr/local/bin/Rscript")) {
      if (file.exists(p)) cands <- c(cands, p)
    }
  } else {
    for (p in c("/usr/bin/Rscript", "/usr/local/bin/Rscript")) {
      if (file.exists(p)) cands <- c(cands, p)
    }
    if (dir.exists("/opt/R")) {
      for (d in list.dirs("/opt/R", full.names = TRUE, recursive = FALSE)) {
        p <- file.path(d, "bin", "Rscript")
        if (file.exists(p)) cands <- c(cands, p)
      }
    }
  }

  cands <- unique(normalizePath(cands[file.exists(cands)], winslash = "/", mustWork = FALSE))
  # Deduplicate Windows bin/Rscript.exe vs bin/x64/Rscript.exe pointing to same R home
  if (identical(sys, "Windows")) {
    key <- tolower(sub("/bin/x64/Rscript\\.exe$", "", sub("/bin/Rscript\\.exe$", "", cands)))
    keep <- !duplicated(key)
    cands <- cands[keep]
  } else {
    cands <- cands[!duplicated(cands)]
  }

  if (length(cands) == 0L) {
    return(data.frame(
      rscript_path = character(0),
      r_version = character(0),
      kitmcp_version = character(0),
      is_current = logical(0),
      stringsAsFactors = FALSE
    ))
  }

  cur <- normalizePath(ktv_current_rscript(), winslash = "/", mustWork = FALSE)
  cur_key <- if (identical(sys, "Windows")) tolower(sub("/bin/(x64/)?Rscript\\.exe$", "", cur)) else cur

  rows <- lapply(cands, function(p) {
    p_key <- if (identical(sys, "Windows")) tolower(sub("/bin/(x64/)?Rscript\\.exe$", "", p)) else p
    is_cur <- identical(p_key, cur_key)
    if (is_cur) {
      kv <- tryCatch(as.character(utils::packageVersion("kitmcp")), error = function(e) NA_character_)
      return(data.frame(
        rscript_path = p,
        r_version = as.character(getRversion()),
        kitmcp_version = kv,
        is_current = TRUE,
        stringsAsFactors = FALSE
      ))
    }
    if (!isTRUE(probe)) {
      return(data.frame(
        rscript_path = p,
        r_version = NA_character_,
        kitmcp_version = NA_character_,
        is_current = FALSE,
        stringsAsFactors = FALSE
      ))
    }
    res <- ktv_probe_rscript(p)
    parts <- if (length(res) > 0L) strsplit(paste(res, collapse = ""), "|", fixed = TRUE)[[1L]] else character(0)
    rv <- if (length(parts) >= 1L && nzchar(trimws(parts[1L]))) trimws(parts[1L]) else NA_character_
    kv <- if (length(parts) >= 2L && nzchar(trimws(parts[2L]))) trimws(parts[2L]) else NA_character_
    data.frame(
      rscript_path = p,
      r_version = rv,
      kitmcp_version = kv,
      is_current = FALSE,
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

ktv_ver_num <- function(v) {
  if (is.na(v) || !nzchar(v)) return(numeric_version("0.0.0"))
  tryCatch(numeric_version(v), error = function(e) numeric_version("0.0.0"))
}

ktv_select_r_install <- function(r_df,
                                 prefer = c("newest_kitmcp", "current", "newest_r"),
                                 current_rscript = ktv_current_rscript()) {
  prefer <- match.arg(prefer)
  if (is.null(r_df) || nrow(r_df) == 0L || identical(prefer, "current")) {
    return(list(rscript_path = current_rscript, warning = NULL))
  }

  has_kit <- !is.na(r_df$kitmcp_version) & nzchar(r_df$kitmcp_version)
  cand <- if (any(has_kit) && identical(prefer, "newest_kitmcp")) r_df[has_kit, , drop = FALSE] else r_df
  if (nrow(cand) == 0L) cand <- r_df

  ord <- if (identical(prefer, "newest_kitmcp")) {
    order(
      vapply(cand$kitmcp_version, function(x) as.integer(ktv_ver_num(x) >= numeric_version("0.0.1")) * 1e9 +
               sum(as.numeric(unlist(ktv_ver_num(x))) * c(1e6, 1e3, 1, 1e-3)[seq_along(unlist(ktv_ver_num(x)))]), numeric(1)),
      vapply(cand$r_version, function(x) sum(as.numeric(unlist(ktv_ver_num(x))) * c(1e6, 1e3, 1, 1e-3)[seq_along(unlist(ktv_ver_num(x)))]), numeric(1)),
      decreasing = TRUE
    )
  } else {
    order(
      vapply(cand$r_version, function(x) sum(as.numeric(unlist(ktv_ver_num(x))) * c(1e6, 1e3, 1, 1e-3)[seq_along(unlist(ktv_ver_num(x)))]), numeric(1)),
      decreasing = TRUE
    )
  }
  best <- cand[ord[1L], , drop = FALSE]

  warn_msg <- NULL
  kit_rows <- r_df[has_kit, , drop = FALSE]
  if (nrow(kit_rows) >= 2L && length(unique(kit_rows$kitmcp_version)) > 1L) {
    summary_str <- paste(sprintf("R %s (kitmcp %s)", kit_rows$r_version, kit_rows$kitmcp_version), collapse = ", ")
    warn_msg <- sprintf(
      "Multiple R versions have mismatched kitmcp versions: %s. Registered %s (R %s, kitmcp %s).",
      summary_str, best$rscript_path, best$r_version, best$kitmcp_version
    )
  }
  list(rscript_path = best$rscript_path, warning = warn_msg)
}

ktv_mcp_entry <- function(lib_paths = NULL, workspace = NULL, rscript = ktv_current_rscript()) {
  # Not normalizePath() on a path that exists: it resolves links, and the upgrade-proof
  # /opt/homebrew/bin/Rscript would become .../Cellar/r/<version>/... again
  rscript <- if (file.exists(rscript)) gsub("\\", "/", path.expand(rscript), fixed = TRUE) else
    normalizePath(rscript, winslash = "/", mustWork = FALSE)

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
  if (!is.null(workspace) && length(workspace) > 0L && any(nzchar(workspace))) {
    ws <- vapply(workspace[nzchar(workspace)], kit_clean_path, character(1), USE.NAMES = FALSE)
    entry$env <- list(KITMCP_ROOT = paste(ws, collapse = .Platform$path.sep))
  }
  # Desktop AI apps start servers with only a few environment variables: the campus proxy, the CA
  # bundle and the package library settings of this computer would be lost
  pass <- ktv_passthrough_env()
  if (length(pass) > 0L) {
    if (is.null(entry$env)) entry$env <- list()
    for (nm in names(pass)) entry$env[[nm]] <- pass[[nm]]
  }
  if (.Platform$OS.type != "windows") {
    if (is.null(entry$env)) entry$env <- list()
    entry$env$LANG <- "en_US.UTF-8"
    entry$env$LC_CTYPE <- "en_US.UTF-8"
  }
  entry
}

ktv_passthrough_env <- function() {
  vars <- c("HTTPS_PROXY", "HTTP_PROXY", "NO_PROXY", "https_proxy", "http_proxy", "no_proxy",
            "CURL_CA_BUNDLE", "SSL_CERT_FILE", "KITMCP_CRAN", "KITVERSE_CRAN")
  # Not R_LIBS_USER: R sets it in every session to that R version's library, and another R
  # version chosen for the server would load packages built for this one (the library paths
  # are in the -e expression instead)
  vals <- Sys.getenv(vars, unset = "")
  vals <- vals[nzchar(vals)]
  as.list(vals)
}

ktv_toml_escape <- function(s) {
  s <- gsub("\\\\", "\\\\\\\\", s)
  # fixed = TRUE inserts the replacement literally: one backslash, then the quote
  gsub('"', '\\"', s, fixed = TRUE)
}

ktv_toml_section_block <- function(entry) {
  lines <- c(
    "[mcp_servers.kitmcp]",
    sprintf('command = "%s"', ktv_toml_escape(entry$command)),
    sprintf('args = ["--vanilla", "--slave", "-e", "%s"]', ktv_toml_escape(entry$args[4L])),
    # R starts slowly on a lab PC right after a reset (antivirus scans); scoring and package
    # installs can take minutes. Codex's defaults (10 s start, 60 s per tool) are too short.
    "startup_timeout_sec = 60",
    "tool_timeout_sec = 600"
  )
  if (!is.null(entry$env) && length(entry$env) > 0L) {
    lines <- c(lines, "", "[mcp_servers.kitmcp.env]")
    for (nm in names(entry$env)) {
      val <- entry$env[[nm]]
      if (!is.null(val) && nzchar(as.character(val))) {
        lines <- c(lines, sprintf('%s = "%s"', nm, ktv_toml_escape(as.character(val))))
      }
    }
  }
  lines
}

ktv_toml_strip_kitmcp <- function(lines) {
  if (length(lines) == 0L) return(character(0))
  # Any spelling of the kitmcp tables: [mcp_servers.kitmcp], [ mcp_servers."kitmcp" ] # note,
  # [mcp_servers.kitmcp.env], [mcp_servers.kitmcp.tools.x]
  kit_hdr <- "^\\[\\s*mcp_servers\\s*\\.\\s*(\"kitmcp\"|'kitmcp'|kitmcp)\\s*(\\..*)?\\]$"
  srv_hdr <- "^\\[\\s*(\"mcp_servers\"|mcp_servers)\\s*\\]$"
  out <- character(0)
  skip <- FALSE
  in_servers <- FALSE
  for (ln in lines) {
    tr <- trimws(sub("\\s#[^\"']*$", "", ln))
    if (startsWith(trimws(ln), "#")) tr <- ""
    if (grepl("^\\[", tr) && grepl("\\]$", tr)) {
      skip <- grepl(kit_hdr, tr)
      in_servers <- grepl(srv_hdr, tr)
      if (skip) next
    } else if (in_servers && grepl("^(\"kitmcp\"|'kitmcp'|kitmcp)\\s*[.=]", tr)) {
      # kitmcp = { ... } or kitmcp.command = ... inside [mcp_servers]
      next
    }
    if (!skip) out <- c(out, ln)
  }
  # Trim trailing blank lines
  while (length(out) > 0L && !nzchar(trimws(out[length(out)]))) {
    out <- out[-length(out)]
  }
  out
}

#' KITMCP_ROOT of an existing Codex entry (NULL when there is none)
#' @noRd
ktv_toml_kitmcp_root <- function(lines) {
  in_env <- FALSE
  for (ln in lines) {
    tr <- trimws(ln)
    if (grepl("^\\[", tr)) in_env <- grepl("^\\[\\s*mcp_servers\\s*\\.\\s*\"?kitmcp\"?\\s*\\.\\s*env\\s*\\]", tr)
    if (in_env) {
      m <- regmatches(tr, regexec('^KITMCP_ROOT\\s*=\\s*"((\\\\.|[^"\\\\])*)"', tr))[[1L]]
      if (length(m) >= 2L) return(gsub('\\\\(.)', "\\1", m[2L]))
    }
  }
  NULL
}

#' The new kitmcp entry on top of the one already in a client's config
#'
#' Keeps what the user or an earlier registration set and this one does not: KITMCP_ROOT (when
#' no workspace is given now; the updater re-registers without one), other env values, and
#' fields such as timeout, trust or disabled.
#' @noRd
ktv_merge_entry <- function(old, new, workspace_given) {
  if (!is.list(old) || is.null(names(old))) return(new)
  out <- old
  out$command <- new$command
  out$args <- new$args
  env <- if (is.list(old$env) && !is.null(names(old$env))) old$env else list()
  env$R_LIBS_USER <- NULL  # written by kitmcp 0.6.9-0.6.10; see ktv_passthrough_env()
  if (isTRUE(workspace_given)) env$KITMCP_ROOT <- NULL
  for (nm in names(new$env)) env[[nm]] <- new$env[[nm]]
  if (length(env) > 0L) out$env <- env else out$env <- NULL
  out
}

ktv_read_json_config <- function(path) {
  if (!file.exists(path)) return(list())
  sz <- file.info(path)$size
  raw_txt <- if (!is.na(sz) && sz == 0) {
    ""
  } else {
    tryCatch(paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n"), error = function(e) NULL)
  }
  if (is.null(raw_txt)) return(NULL)
  raw_txt <- sub("^\ufeff", "", raw_txt)
  if (!nzchar(trimws(raw_txt))) return(list())
  obj <- tryCatch(jsonlite::fromJSON(raw_txt, simplifyVector = FALSE),
                  error = function(e) NULL)
  # A file that is not a JSON object (or whose mcpServers is a list, not an object) is not a
  # config kitmcp understands: leave it alone instead of turning it into an object
  if (is.list(obj) && length(obj) > 0L && is.null(names(obj))) return(NULL)
  if (is.list(obj) && is.list(obj$mcpServers) && length(obj$mcpServers) > 0L && is.null(names(obj$mcpServers))) return(NULL)
  obj
}

ktv_registered_command <- function(client, path) {
  if (!file.exists(path)) return(NA_character_)
  if (identical(client, "codex")) {
    lines <- tryCatch(readLines(path, warn = FALSE, encoding = "UTF-8"), error = function(e) character(0))
    hdr <- trimws(sub("\\s#[^\"']*$", "", lines))
    idx <- which(grepl("^\\[\\s*mcp_servers\\s*\\.\\s*(\"kitmcp\"|'kitmcp'|kitmcp)\\s*\\]$", hdr))
    if (length(idx) == 0L) return(NA_character_)
    sub_lines <- lines[seq(idx[1L] + 1L, length.out = max(0L, length(lines) - idx[1L]))]
    next_hdr <- which(grepl("^\\[", trimws(sub_lines)))
    if (length(next_hdr) > 0L) sub_lines <- sub_lines[seq_len(next_hdr[1L] - 1L)]
    m <- regmatches(trimws(sub_lines), regexec('^command\\s*=\\s*"((\\\\.|[^"\\\\])*)"', trimws(sub_lines)))
    m <- Filter(function(x) length(x) >= 2L, m)
    if (length(m) == 0L) return(NA_character_)
    return(gsub('\\\\(.)', "\\1", m[[1L]][2L]))
  }
  obj <- ktv_read_json_config(path)
  if (is.list(obj) && is.list(obj$mcpServers) && is.list(obj$mcpServers$kitmcp) && !is.null(obj$mcpServers$kitmcp$command)) {
    return(as.character(obj$mcpServers$kitmcp$command))
  }
  NA_character_
}

#' The library folders a registered entry puts first (.libPaths(c("...")) in its -e expression)
#' @noRd
ktv_registered_lib_paths <- function(client, path) {
  if (is.na(path) || !file.exists(path)) return(character(0))
  txt <- if (identical(client, "codex")) {
    paste(tryCatch(readLines(path, warn = FALSE, encoding = "UTF-8"), error = function(e) ""), collapse = "\n")
  } else {
    obj <- ktv_read_json_config(path)
    a <- if (is.list(obj) && is.list(obj$mcpServers) && is.list(obj$mcpServers[["kitmcp"]])) obj$mcpServers[["kitmcp"]]$args else NULL
    paste(unlist(a), collapse = " ")
  }
  m <- regmatches(txt, regexpr("\\.libPaths\\(c\\(([^)]*)\\)", txt))
  if (length(m) == 0L) return(character(0))
  q <- regmatches(m, gregexpr('\\\\?"([^"\\\\]*)\\\\?"', m))[[1L]]
  unique(gsub('^\\\\?"|\\\\?"$', "", q))
}

ktv_is_registered_file <- function(client, path) {
  !is.na(ktv_registered_command(client, path))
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
      antigravity = dir.exists(file.path(home, ".gemini", "antigravity")) ||
        nzchar(Sys.which("agy")) || nzchar(Sys.which("antigravity")) ||
        (identical(sys, "Windows") && (
          dir.exists(file.path(localapp, "Programs", "Antigravity")) ||
          dir.exists(file.path(localapp, "Antigravity"))
        )) ||
        (identical(sys, "Darwin") && (
          dir.exists("/Applications/Antigravity.app") ||
          dir.exists(file.path(home, "Applications", "Antigravity.app")) ||
          dir.exists(file.path(home, "Library", "Application Support", "Antigravity"))
        )),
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
    reg_cmd <- ktv_registered_command(cl, cfg)
    data.frame(
      client = cl,
      detected = isTRUE(detected),
      config_path = cfg,
      config_exists = isTRUE(exists_cfg),
      registered = !is.na(reg_cmd),
      registered_command = if (is.na(reg_cmd)) NA_character_ else reg_cmd,
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

ktv_atomic_write <- function(lines, path, backup = TRUE) {
  # Never stops: on a locked-down computer (no permission, file held open by the AI app,
  # read-only roaming profile) it returns FALSE with the reason in attr(, "error"), so the
  # installer can still finish and say which client could not be written.
  # Write the file a symlink points to, so the link stays a link
  link <- Sys.readlink(path)
  if (!is.na(link) && nzchar(link)) {
    path <- if (grepl("^(/|[A-Za-z]:)", link)) link else file.path(dirname(path), link)
    path <- normalizePath(path, winslash = "/", mustWork = FALSE)
  }
  res <- tryCatch({
    parent <- dirname(path)
    if (!dir.exists(parent)) dir.create(parent, recursive = TRUE, showWarnings = FALSE)
    if (!dir.exists(parent)) stop("cannot create directory ", parent)
    tmp <- tempfile(pattern = ".kitmcp_tmp_", tmpdir = parent)
    on.exit(if (file.exists(tmp)) unlink(tmp), add = TRUE)
    made_tmp <- tryCatch({ writeLines(enc2utf8(lines), tmp, useBytes = TRUE); TRUE },
                         error = function(e) FALSE, warning = function(w) FALSE)
    if (!isTRUE(made_tmp)) {
      # The folder is read-only but the file may not be (a managed profile): write it in place
      if (file.exists(path) && file.access(path, 2L) == 0L) {
        old_txt <- tryCatch(readLines(path, warn = FALSE, encoding = "UTF-8"), error = function(e) NULL)
        if (identical(old_txt, enc2utf8(lines))) return(TRUE)
        con <- file(path, open = "wb")
        on.exit(try(close(con), silent = TRUE), add = TRUE)
        writeLines(enc2utf8(lines), con, useBytes = TRUE)
        return(TRUE)
      }
      stop("cannot write in ", parent)
    }
    if (file.exists(path)) {
      # Nothing to change: do not rewrite, and do not overwrite the backup with the same text
      same <- tryCatch(identical(unname(tools::md5sum(tmp)), unname(tools::md5sum(path))),
                       error = function(e) FALSE)
      if (isTRUE(same)) return(TRUE)
      if (isTRUE(backup)) {
        # The first copy kitmcp ever saw is kept once and never overwritten
        orig <- paste0(path, ".kitmcp-orig.bak")
        if (!file.exists(orig)) suppressWarnings(file.copy(path, orig, copy.mode = TRUE))
        suppressWarnings(file.copy(path, paste0(path, ".bak"), overwrite = TRUE, copy.mode = TRUE))
      }
      # Keep the file's permissions (e.g. 600 on ~/.claude.json)
      mode <- file.info(path)$mode
      if (!is.na(mode)) suppressWarnings(Sys.chmod(tmp, mode, use_umask = FALSE))
    }
    ok <- suppressWarnings(file.rename(tmp, path))
    if (!isTRUE(ok)) {
      ok <- suppressWarnings(file.copy(tmp, path, overwrite = TRUE))
      unlink(tmp)
    }
    if (!isTRUE(ok)) stop("cannot write ", path, " (permission denied or file in use)")
    TRUE
  }, error = function(e) structure(FALSE, error = conditionMessage(e)),
     warning = function(w) structure(FALSE, error = conditionMessage(w)))
  res
}

# Other apps' settings must survive the round trip: full number precision, null stays null
ktv_to_json <- function(obj) {
  as.character(jsonlite::toJSON(obj, pretty = TRUE, auto_unbox = TRUE, digits = NA,
                                null = "null", na = "null"))
}

ktv_write_fail_hint <- function(cl, cfg) {
  sprintf(paste0(
    "Could not write the %s config (%s): no permission or the file is open. ",
    "Close the AI tool and run kitmcp::kit_mcp_register() again. ",
    "\u7121\u6cd5\u5beb\u5165 %s \u7684\u8a2d\u5b9a\u6a94\uff1a\u8acb\u5148\u95dc\u6389\u8a72 AI \u5de5\u5177\uff0c",
    "\u518d\u96d9\u64ca\u684c\u9762\u300cKIT \u5de5\u5177\u66f4\u65b0\u300d\u6216\u5728 R \u57f7\u884c kitmcp::kit_mcp_register()\u3002"
  ), cl, cfg, cl)
}

# The package libraries the MCP server needs. The server runs Rscript --vanilla, which skips
# ~/.Renviron; on lab computers R_LIBS_USER is often set there (e.g. to a network drive or
# D:/), and then the server could not find kitmcp at all. Baking the libraries of this R
# session into the entry makes it independent of .Renviron.
ktv_session_lib_paths <- function() {
  norm <- function(x) normalizePath(x, winslash = "/", mustWork = FALSE)
  pkg_lib <- tryCatch(dirname(system.file(package = "kitmcp")), error = function(e) "")
  libs <- c(if (nzchar(pkg_lib) && pkg_lib != ".") pkg_lib, .libPaths())
  libs <- libs[dir.exists(libs)]
  sys_libs <- norm(c(.Library, .Library.site))
  libs <- norm(libs)
  libs <- libs[!libs %in% sys_libs]
  unique(libs)
}

ktv_same_r <- function(a, b) {
  key <- function(p) {
    p <- normalizePath(p, winslash = "/", mustWork = FALSE)
    if (.Platform$OS.type == "windows") tolower(sub("/bin/(x64/)?Rscript\\.exe$", "", p, ignore.case = TRUE)) else p
  }
  identical(key(a), key(b))
}

ktv_rule_block <- function() {
  c(
    "<!-- kitmcp-rule:start -->",
    "## kitmcp Output & Package Rule",
    "- After calling any `kitmcp` tool, structure your reply in 4 parts: (1) present numerical reports and multi-wave/multi-file/multi-item summaries as a **Markdown table** (not bullet lists, and never raw participant IDs or rows; reuse `summary_table_md` if returned), (2) any `warnings` or `blocked_reasons`, (3) `reproducible_r_code` or `lavaan_syntax` if returned, and (4) ALWAYS put the `provenance_footer` on the very last line of your reply: for a single tool, copy its `provenance_footer` verbatim; when multiple `kitmcp` tools are called in one reply, merge them into ONE single last line joining tool sources with ` + `, keeping `kitmcp v<ver>` and the accountability watermark once, and appending any deduplicated `\u8b66\u8a9e\uff1a` separated by `\uff1b` (e.g. `[\u4f86\u6e90\uff1akitmcp v0.6.3\uff5ckit_sem_run (\u5957\u4ef6\uff1alavaan) + kit_export_jasp (\u5957\u4ef6\uff1aDBI, RSQLite, jsonlite)\uff5c\u672c\u6a5f kitmcp \u8a08\u7b97\u9a57\u8b49\uff0cAI \u8f14\u52a9\u6587\u5b57\u6574\u7406\uff0c\u7814\u7a76\u8005\u8ca0\u6700\u7d42\u8a6e\u91cb\u8cac\u4efb]`).",
    "- 3-tier package guardrail: (1) Core first: prefer `kitmcp` tools and `kitverse` core (`kits`, `kitJoin`, `kitsUI`, `lavaan`, `haven`, `ggplot2`, base R). (2) Approved on-demand whitelist (not pre-installed: `lme4`, `lmerTest`, `glmmTMB`, `survey`, `mice`, `semTools`, `tidySEM`, `mxsem`, `mclust`, `tidyLPA`, `poLCA`, `emmeans`, `broom`, `broom.mixed`, `performance`, `effectsize`, `report`, `parameters`, `lavaanExtra`, `flextable`, `mgcv`, `RTMB`, `rstan`, `cmdstanr`, `brms`, `rjags`, `R2jags`, `mirt`, `TAM`, `psychotools`, `dexter`, `eRm`, `cNORM`): if an analysis needs one that is not installed, ask the user for consent first (e.g., '\u8981\u505a\u9019\u9805\u5206\u6790\uff0c\u6211\u5011\u9700\u8981\u5b89\u88dd <pkg>\uff0c\u8acb\u554f\u662f\u5426\u540c\u610f\uff1f'), then install via `kit_install_package(packages = ..., user_confirmed = TRUE)` after they agree and complete the analysis (for standard KIT PCM/WLE workflows, still prefer `kits` over `mirt`/`TAM`/`psychotools`/`dexter`/`eRm`). (3) Unlisted external packages (e.g., `ltm`, `sirt`): do NOT switch to them unless the user explicitly insists; if overridden, add a warning that results are not guaranteed to match `kitverse` expectations.",
    "- SEM reporting & path diagrams: when a user asks for SEM analysis (`lavaan`), prefer `kit_sem_run()` (compact key-parameter filtering + anomaly alerts + full CSV export by default) or `kit_export_jasp()` (double-click `.jasp` archive), and base APA tables, fit-index interpretation, and optional path diagrams on `effectsize`, `report`, `lavaanExtra` (`nice_fit`, `nice_lavaan`, `lavaan_plot`), and `flextable` (ask consent via `kit_install_package` first if not installed).",
    "- SI correction default pairs: For end-to-end Single-Indicator (SI) SEM workflows, default to (1) `wle_bechger` (WLE + Bechger reliability) or (2) `sum_omega` (Sum score + McDonald's omega); allow custom pairings without blocking if the user explicitly requests them.",
    "<!-- kitmcp-rule:end -->"
  )
}

# Removes kitmcp rule blocks. Returns NULL (leave the file alone) when the markers are not in
# start/end pairs: stripping from a lone start marker to the end of the file deleted the user's
# own rules.
ktv_rule_strip <- function(lines) {
  if (length(lines) == 0L) return(character(0))
  tr <- trimws(lines)
  is_start <- tr == "<!-- kitmcp-rule:start -->"
  is_end <- tr == "<!-- kitmcp-rule:end -->"
  depth <- 0L
  for (i in seq_along(tr)) {
    if (is_start[i]) {
      if (depth != 0L) return(NULL)
      depth <- 1L
    } else if (is_end[i]) {
      if (depth != 1L) return(NULL)
      depth <- 0L
    }
  }
  if (depth != 0L) return(NULL)
  out <- character(0)
  skip <- FALSE
  for (i in seq_along(lines)) {
    if (is_start[i]) { skip <- TRUE; next }
    if (is_end[i]) { skip <- FALSE; next }
    if (!skip) out <- c(out, lines[i])
  }
  while (length(out) > 0L && !nzchar(trimws(out[length(out)]))) {
    out <- out[-length(out)]
  }
  out
}

ktv_rule_unbalanced_warning <- function(rp) {
  sprintf(paste0(
    "%s has unpaired <!-- kitmcp-rule:start/end --> markers; left unchanged. ",
    "\u898f\u5247\u6a94\u7684 kitmcp \u6a19\u8a18\u4e0d\u6210\u5c0d\uff0c\u70ba\u4e86\u4e0d\u522a\u5230\u4f60\u81ea\u5df1\u7684\u5167\u5bb9\uff0c\u6c92\u6709\u4fee\u6539\u3002"
  ), rp)
}

ktv_client_rule_path <- function(client, rule_paths = NULL, overrides_only = FALSE) {
  if (!is.null(rule_paths) && !is.null(rule_paths[[client]])) {
    return(normalizePath(rule_paths[[client]], winslash = "/", mustWork = FALSE))
  }
  if (isTRUE(overrides_only)) return(NULL)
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
                             prefer = c("newest_kitmcp", "current", "newest_r"),
                             probe_r = is.null(config_paths),
                             config_paths = NULL,
                             rule_paths = NULL) {
  prefer <- match.arg(prefer)
  det <- kit_mcp_detect_clients(config_paths = config_paths)
  target_clients <- if (identical(clients, "auto")) {
    # With config_paths (tests, scratch runs), never reach a client's real file
    if (!is.null(config_paths)) intersect(det$client[det$detected], names(config_paths)) else det$client[det$detected]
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
      warnings = character(0),
      rscript_selected = ktv_current_rscript(),
      rules_updated = character(0),
      details = data.frame(
        client = character(0),
        config_path = character(0),
        action = character(0),
        stringsAsFactors = FALSE
      )
    ))
  }

  r_warns <- character(0)
  selected_r <- ktv_current_rscript()
  if (is.null(lib_paths) && isTRUE(probe_r) && !identical(prefer, "current")) {
    r_df <- kit_find_r_installs(probe = TRUE)
    sel <- ktv_select_r_install(r_df, prefer = prefer, current_rscript = selected_r)
    selected_r <- sel$rscript_path
    if (!is.null(sel$warning)) {
      r_warns <- c(r_warns, sel$warning)
      warning(sel$warning, call. = FALSE)
    }
  }

  if (!file.exists(selected_r)) {
    msg <- sprintf("Selected Rscript not found (%s); using this R session's Rscript instead.", selected_r)
    r_warns <- c(r_warns, msg)
    selected_r <- ktv_current_rscript()
  }
  if (!file.exists(selected_r)) {
    alt <- Sys.which(if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
    r_warns <- c(r_warns, "Rscript of this R session was not found next to R; check the R installation.")
    if (nzchar(alt)) selected_r <- normalizePath(alt, winslash = "/", mustWork = FALSE)
  }
  # This R under its upgrade-proof path (see ktv_stable_rscript())
  if (ktv_same_r(selected_r, ktv_current_rscript())) selected_r <- ktv_current_rscript()
  if (is.null(lib_paths) && ktv_same_r(selected_r, ktv_current_rscript())) {
    lib_paths <- ktv_session_lib_paths()
  }
  entry <- ktv_mcp_entry(lib_paths = lib_paths, workspace = workspace, rscript = selected_r)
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
        cl_entry <- entry
        prev_root <- if (is.null(entry$env$KITMCP_ROOT)) ktv_toml_kitmcp_root(old_lines) else NULL
        if (!is.null(prev_root) && nzchar(prev_root)) cl_entry$env$KITMCP_ROOT <- prev_root
        block <- ktv_toml_section_block(cl_entry)
        new_lines <- if (length(clean_lines) > 0L) c(clean_lines, "", block) else block
        if (isTRUE(dry_run)) {
          action <- "dry_run"
        } else if (ktv_atomic_write(new_lines, cfg, backup = backup)) {
          reg_ok <<- c(reg_ok, cl)
          action <- "registered"
        } else {
          skipped <<- c(skipped, cl)
          r_warns <<- c(r_warns, ktv_write_fail_hint(cl, cfg))
          action <- "write_failed"
        }
      }
    } else {
      obj <- ktv_read_json_config(cfg)
      if (is.null(obj) || !is.list(obj)) {
        skipped <<- c(skipped, cl)
        action <- "skipped_invalid_json"
      } else {
        if (is.null(obj$mcpServers) || !is.list(obj$mcpServers)) {
          obj$mcpServers <- list()
        }
        obj$mcpServers$kitmcp <- ktv_merge_entry(obj$mcpServers[["kitmcp"]], entry,
                                                 workspace_given = !is.null(workspace) && any(nzchar(workspace)))
        json_txt <- ktv_to_json(obj)
        if (isTRUE(dry_run)) {
          action <- "dry_run"
        } else if (ktv_atomic_write(json_txt, cfg, backup = backup)) {
          reg_ok <<- c(reg_ok, cl)
          action <- "registered"
        } else {
          skipped <<- c(skipped, cl)
          r_warns <<- c(r_warns, ktv_write_fail_hint(cl, cfg))
          action <- "write_failed"
        }
      }
    }

    data.frame(client = cl, config_path = cfg, action = action, stringsAsFactors = FALSE)
  })

  rules_updated <- character(0)
  if (isTRUE(install_rules) && !isTRUE(dry_run) && length(reg_ok) > 0L) {
    rpaths <- unique(unlist(lapply(reg_ok, ktv_client_rule_path, rule_paths = rule_paths,
                                    overrides_only = !is.null(config_paths))))
    rpaths <- rpaths[!is.na(rpaths) & nzchar(rpaths)]
    for (rp in rpaths) {
      old_r <- if (file.exists(rp)) {
        tryCatch(readLines(rp, warn = FALSE, encoding = "UTF-8"), error = function(e) NULL)
      } else {
        character(0)
      }
      if (!is.null(old_r)) {
        clean_r <- ktv_rule_strip(old_r)
        if (is.null(clean_r)) {
          r_warns <- c(r_warns, ktv_rule_unbalanced_warning(rp))
          next
        }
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
    warnings = r_warns,
    rscript_selected = selected_r,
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
    if (!is.null(config_paths)) intersect(det$client[det$registered], names(config_paths)) else det$client[det$registered]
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
      obj <- ktv_read_json_config(cfg)
      if (is.list(obj) && is.list(obj$mcpServers) && !is.null(obj$mcpServers$kitmcp)) {
        obj$mcpServers$kitmcp <- NULL
        json_txt <- ktv_to_json(obj)
        if (ktv_atomic_write(json_txt, cfg, backup = backup)) removed <- c(removed, cl)
      }
    }
  }

  rules_cleaned <- character(0)
  if (isTRUE(remove_rules) && length(removed) > 0L) {
    rpaths <- unique(unlist(lapply(removed, ktv_client_rule_path, rule_paths = rule_paths,
                                    overrides_only = !is.null(config_paths))))
    rpaths <- rpaths[!is.na(rpaths) & nzchar(rpaths)]
    for (rp in rpaths) {
      if (!file.exists(rp)) next
      old_r <- tryCatch(readLines(rp, warn = FALSE, encoding = "UTF-8"), error = function(e) NULL)
      if (!is.null(old_r) && any(trimws(old_r) == "<!-- kitmcp-rule:start -->")) {
        clean_r <- ktv_rule_strip(old_r)
        if (is.null(clean_r)) {
          warning(ktv_rule_unbalanced_warning(rp), call. = FALSE)
          next
        }
        if (ktv_atomic_write(clean_r, rp, backup = backup)) {
          rules_cleaned <- c(rules_cleaned, rp)
        }
      }
    }
  }

  list(status = "ok", unregistered = removed, rules_cleaned = rules_cleaned)
}
