# Guardrails: status state machine, error sanitizer, minimum cell size gate, provenance footer

kit_ensure_utf8_locale <- function() {
  cur <- tryCatch(Sys.getlocale("LC_CTYPE"), error = function(e) "")
  if (grepl("utf-?8", cur, ignore.case = TRUE)) {
    return(invisible(cur))
  }
  cands <- if (.Platform$OS.type == "windows") {
    c("Chinese (Traditional)_Taiwan.utf8", "English_United States.utf8", ".UTF-8")
  } else {
    c("en_US.UTF-8", "C.UTF-8", "zh_TW.UTF-8", "UTF-8")
  }
  for (loc in cands) {
    res <- suppressWarnings(tryCatch(Sys.setlocale("LC_CTYPE", loc), error = function(e) ""))
    if (nzchar(res) && grepl("utf-?8", res, ignore.case = TRUE)) {
      return(invisible(res))
    }
  }
  invisible(cur)
}

kit_callr_env <- function(extra = NULL) {
  ev <- Sys.getenv()
  # Rscript --vanilla (how AI clients start the server) sets these to "". Passed on, they replace
  # the profile callr gives its child, and an error in the child then comes back as NULL instead
  # of an error: tools reported "ok" with empty results. callr sets its own.
  ev <- ev[setdiff(names(ev), c("R_ENVIRON", "R_ENVIRON_USER", "R_PROFILE", "R_PROFILE_USER"))]
  if (.Platform$OS.type != "windows") {
    lang_val <- if ("LANG" %in% names(ev)) ev[["LANG"]] else ""
    lc_val <- if ("LC_CTYPE" %in% names(ev)) ev[["LC_CTYPE"]] else ""
    if (!grepl("utf-?8", lang_val, ignore.case = TRUE)) {
      ev[["LANG"]] <- "en_US.UTF-8"
    }
    if (!grepl("utf-?8", lc_val, ignore.case = TRUE)) {
      ev[["LC_CTYPE"]] <- "en_US.UTF-8"
    }
  }
  if (!is.null(extra) && length(extra) > 0L) {
    for (nm in names(extra)) ev[[nm]] <- extra[[nm]]
  }
  ev
}

kit_mark_utf8 <- function(x) {
  if (is.null(x) || !is.character(x) || length(x) == 0L) return(x)
  out <- x
  for (i in seq_along(out)) {
    s <- out[[i]]
    if (is.na(s) || !nzchar(s)) next
    if (identical(Encoding(s), "unknown") && isTRUE(validUTF8(s))) {
      raw_b <- charToRaw(s)
      if (any(raw_b > as.raw(0x7f))) {
        Encoding(s) <- "UTF-8"
      }
    }
    out[[i]] <- enc2utf8(s)
  }
  out
}

kit_clean_path <- function(path) {
  if (is.null(path) || !is.character(path) || length(path) != 1L || is.na(path) || !nzchar(path)) {
    return(path)
  }
  kit_ensure_utf8_locale()
  p <- kit_mark_utf8(path)
  p <- path.expand(p)
  # On macOS, handle NFC vs NFD mismatch if the literal form does not exist on disk
  if (identical(Sys.info()[["sysname"]], "Darwin") && !file.exists(p) && !dir.exists(p)) {
    p_nfd <- suppressWarnings(tryCatch(iconv(p, from = "UTF-8", to = "UTF-8-MAC"), error = function(e) NA_character_))
    if (!is.na(p_nfd) && (file.exists(p_nfd) || dir.exists(p_nfd))) {
      p <- p_nfd
    } else {
      p_nfc <- suppressWarnings(tryCatch(iconv(p, from = "UTF-8-MAC", to = "UTF-8"), error = function(e) NA_character_))
      if (!is.na(p_nfc) && (file.exists(p_nfc) || dir.exists(p_nfc))) {
        p <- p_nfc
      }
    }
  }
  norm <- normalizePath(p, winslash = "/", mustWork = FALSE)
  kit_mark_utf8(norm)
}

kit_path_compare_key <- function(path, .depth = 0L) {
  norm <- kit_drive_root_slash(sub("/+$", "", kit_clean_path(path)))
  # A link whose target does not exist: judge where it points, since writing to it writes there
  if (nzchar(norm) && !file.exists(norm) && .depth < 8L) {
    lk <- Sys.readlink(norm)
    if (!is.na(lk) && nzchar(lk)) {
      tgt <- if (grepl("^(/|[A-Za-z]:)", lk)) lk else file.path(dirname(norm), lk)
      return(kit_path_compare_key(tgt, .depth = .depth + 1L))
    }
  }
  # A file or out_dir that does not exist yet is not resolved by normalizePath() (symlinks such
  # as macOS /var -> /private/var, Windows 8.3 short names), while the workspace root is. Resolve
  # the nearest existing parent and put the rest back on.
  if (nzchar(norm) && !file.exists(norm)) {
    tail_parts <- character(0)
    cur <- norm
    while (!file.exists(cur) && !identical(dirname(cur), cur)) {
      tail_parts <- c(basename(cur), tail_parts)
      cur <- dirname(cur)
    }
    if (file.exists(cur)) {
      base <- sub("/+$", "", kit_clean_path(cur))
      # Resolve "." and ".." in the part that does not exist yet: "<root>/new/../../x" is
      # outside the root, and dir.create() would walk it there
      kept <- character(0)
      for (part in tail_parts) {
        if (part %in% c("", ".")) next
        if (part == "..") {
          if (length(kept) > 0L) kept <- kept[-length(kept)] else base <- sub("/+$", "", kit_clean_path(dirname(base)))
        } else {
          kept <- c(kept, part)
        }
      }
      norm <- paste(c(base, kept), collapse = "/")
    }
  }
  if (identical(Sys.info()[["sysname"]], "Darwin")) {
    nfc <- suppressWarnings(tryCatch(iconv(norm, from = "UTF-8-MAC", to = "UTF-8"), error = function(e) NA_character_))
    if (!is.na(nfc) && nzchar(nfc)) norm <- nfc
  }
  if (.Platform$OS.type == "windows") {
    norm <- tolower(kit_drive_root_slash(norm))
  }
  norm
}

#' "C:" alone is the current folder on drive C, not its root: give a bare drive its slash back
#' @noRd
kit_drive_root_slash <- function(x) {
  ifelse(grepl("^[A-Za-z]:$", x), paste0(x, "/"), x)
}

encode_file_uri <- function(path) {
  norm <- sub("^/+", "", kit_clean_path(path))
  parts <- strsplit(norm, "/", fixed = TRUE)[[1L]]
  enc_parts <- vapply(parts, function(seg) {
    if (grepl("^[A-Za-z]:$", seg)) seg else utils::URLencode(enc2utf8(seg), reserved = FALSE)
  }, character(1))
  paste0("file:///", paste(enc_parts, collapse = "/"))
}

kit_user_home <- function() {
  h <- if (.Platform$OS.type == "windows") Sys.getenv("USERPROFILE", unset = "") else ""
  if (!nzchar(h)) h <- path.expand("~")
  kit_clean_path(h)
}

# TRUE when `dir` is a place an AI client starts its server in, not a folder the user works in:
# C:/Windows/System32, Program Files, the AI app's own folder, R's own folder, or the file
# system root. Claude Desktop and other desktop clients on Windows start the MCP server there, so
# using getwd() as the workspace blocked every file the student pointed to.
kit_is_system_dir <- function(dir) {
  if (is.null(dir) || is.na(dir) || !nzchar(dir)) return(TRUE)
  key <- kit_path_compare_key(dir)
  # Only the system drive's root counts: D:/, E:/ (USB) and H:/ (network home) are where lab
  # students keep data
  if (identical(key, "") || identical(key, "/")) return(TRUE)
  if (.Platform$OS.type == "windows") {
    sysdrive <- tolower(sub("[/\\\\]+$", "", Sys.getenv("SystemDrive", unset = "C:")))
    if (key %in% c(sysdrive, paste0(sysdrive, "/"))) return(TRUE)
  }
  sys_dirs <- c(R.home())
  if (.Platform$OS.type == "windows") {
    sys_dirs <- c(
      sys_dirs,
      Sys.getenv("SystemRoot", unset = "C:/Windows"),
      Sys.getenv("ProgramFiles", unset = "C:/Program Files"),
      Sys.getenv("ProgramFiles(x86)", unset = "C:/Program Files (x86)"),
      Sys.getenv("ProgramData", unset = "C:/ProgramData"),
      file.path(Sys.getenv("LOCALAPPDATA", unset = ""), "AnthropicClaude"),
      file.path(Sys.getenv("LOCALAPPDATA", unset = ""), "Programs")
    )
  } else {
    sys_dirs <- c(sys_dirs, "/Applications", "/System", "/usr", "/bin", "/opt", "/Library")
  }
  sys_dirs <- sys_dirs[nzchar(sys_dirs) & !grepl("^/?(AnthropicClaude|Programs)$", sys_dirs)]
  any(vapply(sys_dirs, function(s) {
    sk <- sub("/+$", "", kit_path_compare_key(s))
    nzchar(sk) && (identical(key, sk) || startsWith(key, paste0(sk, "/")))
  }, logical(1)))
}

# The folders the tools may read and write. KITMCP_ROOT may hold several folders separated by
# ";" (Windows) or ":" (macOS/Linux). Without it, the folder the server was started in, unless
# that is a system or app folder (see kit_is_system_dir()); then the user's home folder.
kit_workspace_roots <- function() {
  env_root <- kit_mark_utf8(Sys.getenv("KITMCP_ROOT", unset = ""))
  if (nzchar(env_root)) {
    parts <- strsplit(env_root, .Platform$path.sep, fixed = TRUE)[[1L]]
    # On Windows ";" separates; a lone "C" from "C:/x" split on ":" cannot happen there
    parts <- trimws(parts)
    parts <- parts[nzchar(parts)]
    # Only separators (" ; "): as if it were not set, not a folder called "NA"
    if (length(parts) > 0L) return(vapply(parts, kit_clean_path, character(1), USE.NAMES = FALSE))
  }
  wd <- tryCatch(kit_clean_path(getwd()), error = function(e) "")
  if (nzchar(wd) && !kit_is_system_dir(wd)) return(wd)
  unique(c(kit_user_home(), kit_user_known_folders()))
}

# Desktop, Documents and Downloads where Windows really keeps them: computer labs redirect them to
# H:/ or a network share, and OneDrive moves them; then they are not inside USERPROFILE.
kit_user_known_folders <- function() {
  if (.Platform$OS.type != "windows") return(character(0))
  expand <- function(x) {
    x <- as.character(x)
    for (v in regmatches(x, gregexpr("%[^%]+%", x))[[1L]]) {
      val <- Sys.getenv(gsub("%", "", v, fixed = TRUE), unset = "")
      if (nzchar(val)) x <- sub(v, val, x, fixed = TRUE)
    }
    x
  }
  out <- character(0)
  reg <- tryCatch(
    utils::readRegistry("Software\\Microsoft\\Windows\\CurrentVersion\\Explorer\\User Shell Folders", hive = "HCU"),
    error = function(e) NULL
  )
  if (is.list(reg)) {
    for (k in c("Desktop", "Personal", "{374DE290-123F-4565-9164-39C4925E467B}")) {
      if (!is.null(reg[[k]])) out <- c(out, expand(reg[[k]]))
    }
  }
  for (v in c("OneDrive", "OneDriveCommercial", "OneDriveConsumer")) {
    val <- Sys.getenv(v, unset = "")
    if (nzchar(val)) out <- c(out, val)
  }
  out <- out[nzchar(out) & !grepl("%", out, fixed = TRUE)]
  out <- vapply(out, kit_clean_path, character(1), USE.NAMES = FALSE)
  # Folders already inside the home folder add nothing
  home <- kit_path_compare_key(kit_user_home())
  keep <- vapply(out, function(p) {
    k <- kit_path_compare_key(p)
    !(identical(k, home) || startsWith(k, paste0(home, "/")))
  }, logical(1))
  unique(out[keep])
}

# The blocked message for a path outside the workspace, with what the user can do about it
kit_outside_reason <- function(msg) {
  roots <- tryCatch(kit_workspace_roots(), error = function(e) character(0))
  paste0(
    msg,
    " Allowed folder(s) / \u76ee\u524d\u5141\u8a31\u7684\u8cc7\u6599\u593e\uff1a",
    if (length(roots)) paste(roots, collapse = " ; ") else "(none)",
    ". \u89e3\u6cd5\uff1a\u628a\u8cc7\u6599\u6a94\u642c\u5230\u4e0a\u9762\u7684\u8cc7\u6599\u593e\u88e1\uff1b",
    "\u6216\u5728 R \u57f7\u884c kitmcp::kit_mcp_register(workspace = \"D:/\u4f60\u7684\u8cc7\u6599\u593e\")",
    " \u5f8c\u91cd\u65b0\u555f\u52d5 AI \u5de5\u5177\u3002",
    " Fix: move the data into an allowed folder, or run kitmcp::kit_mcp_register(workspace = \"<your folder>\") in R and restart the AI tool."
  )
}

kit_allowed_roots <- function(allow_artifact_dir = TRUE) {
  roots <- kit_workspace_roots()
  if (isTRUE(allow_artifact_dir)) {
    roots <- c(
      roots,
      kit_clean_path(tempdir()),
      kit_clean_path(kit_artifact_dir(NULL))
    )
    cache_dir <- kit_mark_utf8(Sys.getenv("KITMCP_CACHE_DIR", unset = ""))
    if (nzchar(cache_dir)) {
      roots <- c(roots, kit_clean_path(cache_dir))
    }
  }
  unique(kit_drive_root_slash(sub("/+$", "", roots)))
}

is_path_allowed <- function(path, allow_artifact_dir = TRUE) {
  if (is.null(path) || !is.character(path) || length(path) != 1L || is.na(path) || !nzchar(path)) {
    return(FALSE)
  }
  norm_p <- kit_path_compare_key(path)
  roots <- vapply(kit_allowed_roots(allow_artifact_dir = allow_artifact_dir), kit_path_compare_key, character(1))
  any(vapply(roots, function(r) {
    # A drive root ("d:/") already ends in "/"
    identical(norm_p, r) || startsWith(norm_p, paste0(sub("/+$", "", r), "/"))
  }, logical(1)))
}

kit_read_csv_safe <- function(path, nrows = -1L) {
  d <- utils::read.csv(
    path,
    nrows = nrows,
    check.names = FALSE,
    stringsAsFactors = FALSE,
    fileEncoding = "UTF-8-BOM"
  )
  if (ncol(d) > 0L) {
    names(d)[1L] <- sub("^\ufeff", "", names(d)[1L])
  }
  d
}

summarize_columns_preview <- function(cols, max_preview = 30L) {
  n_c <- length(cols)
  if (n_c <= max_preview) {
    return(list(columns = I(cols), columns_truncated = FALSE, column_prefix_summary = NULL))
  }
  pref <- sub("[0-9_].*$", "", cols)
  pref[!nzchar(pref)] <- "(other)"
  tb <- sort(table(pref), decreasing = TRUE)
  top_tb <- utils::head(tb, 12L)
  pref_str <- paste(sprintf("%s*:%d", names(top_tb), as.integer(top_tb)), collapse = ", ")
  list(
    columns = I(cols[seq_len(max_preview)]),
    columns_truncated = TRUE,
    column_prefix_summary = pref_str
  )
}

format_md_table <- function(df, digits = 4L) {
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0L) return("")
  cols <- names(df)
  fmt_col <- function(v) {
    if (is.numeric(v)) {
      ifelse(is.na(v), "NA", formatC(round(v, digits), format = "fg", flag = "#"))
    } else {
      ifelse(is.na(v), "", as.character(v))
    }
  }
  mat <- vapply(cols, function(cn) fmt_col(df[[cn]]), character(nrow(df)))
  if (!is.matrix(mat)) mat <- matrix(mat, nrow = nrow(df))
  hdr <- paste0("| ", paste(cols, collapse = " | "), " |")
  sep <- paste0("| ", paste(rep("---", length(cols)), collapse = " | "), " |")
  rows <- apply(mat, 1L, function(r) paste0("| ", paste(r, collapse = " | "), " |"))
  paste(c(hdr, sep, rows), collapse = "\n")
}

format_clickable_source <- function(source_tool) {
  if (is.null(source_tool) || !nzchar(source_tool)) {
    return("kitmcp")
  }
  source_tool
}

#' The kitmcp version this R process runs (the namespace in memory)
#' @noRd
kit_running_version <- function() {
  tryCatch(as.character(getNamespaceVersion("kitmcp")), error = function(e) "dev")
}

#' The kitmcp version installed where this R process loaded it from (read from disk now)
#'
#' NA when it cannot be read: the package is being reinstalled, or was removed.
#' @noRd
kit_installed_version <- function() {
  path <- tryCatch(getNamespaceInfo("kitmcp", "path"), error = function(e) "")
  f <- file.path(path, "DESCRIPTION")
  if (!nzchar(path) || !file.exists(f)) return(NA_character_)
  v <- tryCatch(read.dcf(f, fields = "Version")[1L, 1L], error = function(e) NA_character_)
  if (is.na(v) || !nzchar(v)) NA_character_ else as.character(v)
}

#' A warning when this server runs an older kitmcp than the one installed
#'
#' Updating kitmcp does not restart the servers AI tools already started; they keep the old code
#' (and its bugs) until the tool is quit completely. character(0) when the versions agree.
#' @noRd
kit_stale_server_warning <- function(running = kit_running_version(), installed = kit_installed_version()) {
  if (is.na(installed) || identical(running, "dev") || identical(running, installed)) return(character(0))
  newer <- tryCatch(numeric_version(installed) > numeric_version(running), error = function(e) TRUE)
  if (!isTRUE(newer)) return(character(0))
  sprintf(paste0(
    # 原文：這個 kitmcp 伺服器還在執行 v%s，但電腦上已安裝 v%s：請完全結束 AI 工具（Claude 要從系統匣按 Quit，並確認真的關了）再重新開啟。
    "\u9019\u500b kitmcp \u4f3a\u670d\u5668\u9084\u5728\u57f7\u884c v%s\uff0c\u4f46\u96fb\u8166\u4e0a\u5df2\u5b89\u88dd v%s\uff1a",
    "\u8acb\u5b8c\u5168\u7d50\u675f AI \u5de5\u5177\uff08Claude \u8981\u5f9e\u7cfb\u7d71\u5323\u6309 Quit\uff0c\u4e26\u78ba\u8a8d\u771f\u7684\u95dc\u4e86\uff09\u518d\u91cd\u65b0\u958b\u555f\u3002",
    " This kitmcp server still runs v%s but v%s is installed: quit the AI tool completely and start it again."
  ), running, installed, running, installed)
}

kit_result <- function(status = c("ok", "warning", "blocked"),
                       data = list(),
                       warnings = character(0),
                       blocked_reasons = character(0),
                       reproducible_r_code = NULL,
                       source_tool = "kitmcp",
                       disclaimer = NULL) {
  status <- match.arg(status)

  if (status == "blocked") {
    data$artifact_id <- NULL
    data$score_artifact_id <- NULL
    data$output_artifact_id <- NULL
  }

  src_link <- sub("^kitmcp::", "", format_clickable_source(source_tool))
  # The version of the code that answers, not the DESCRIPTION on disk: after an update, a server
  # the AI tool never restarted runs the old code while packageVersion() reads the new number
  kv <- kit_running_version()
  stale <- kit_stale_server_warning()
  if (length(stale) > 0L) warnings <- c(as.character(warnings), stale)
  watermark <- "\u672c\u6a5f kitmcp \u8a08\u7b97\u9a57\u8b49\uff0cAI \u8f14\u52a9\u6587\u5b57\u6574\u7406\uff0c\u7814\u7a76\u8005\u8ca0\u6700\u7d42\u8a6e\u91cb\u8cac\u4efb"
  footer <- if (!is.null(disclaimer) && nzchar(disclaimer)) {
    sprintf("[\u4f86\u6e90\uff1akitmcp v%s\uff5c%s\uff5c%s\uff5c\u8b66\u8a9e\uff1a%s]", kv, src_link, watermark, disclaimer)
  } else {
    sprintf("[\u4f86\u6e90\uff1akitmcp v%s\uff5c%s\uff5c%s]", kv, src_link, watermark)
  }

  list(
    status = status,
    warnings = I(as.character(warnings)),
    blocked_reasons = I(as.character(blocked_reasons)),
    data = data,
    reproducible_r_code = reproducible_r_code,
    provenance_footer = footer,
    output_structure = list(
      sections = c("summary_metrics", "warnings_or_blocked", "reproducible_r_code", "provenance_footer"),
      privacy_rule = "Never print raw participant rows or IDs."
    )
  )
}

sanitize_error <- function(err, code = "ERR_INTERNAL", log_dir = tempdir()) {
  log_file <- file.path(log_dir, "kitmcp_error.log")
  stamp <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  raw_msg <- conditionMessage(err)
  entry <- sprintf("[%s] [%s] %s", stamp, code, raw_msg)
  try(cat(entry, "\n", file = log_file, append = TRUE), silent = TRUE)

  # Privacy: NEVER return local_log path or raw conditionMessage to LLM. Only a fixed category
  # and a fixed hint, so students on locked-down computers know what to do.
  cls <- kit_classify_error(raw_msg)
  if (identical(code, "ERR_INTERNAL") && !is.null(cls)) code <- cls$code
  reason <- sprintf("Internal error (%s). Details written to local audit log only.", code)
  if (!is.null(cls)) reason <- paste(reason, cls$hint)
  kit_result(
    status = "blocked",
    data = list(error_code = code),
    blocked_reasons = reason,
    source_tool = paste0("kitmcp::sanitize_error (", code, ")")
  )
}

# Common Windows computer-lab failures, as a fixed code and hint (never the raw message)
kit_classify_error <- function(msg) {
  low <- tolower(paste(as.character(msg), collapse = " "))
  if (!nzchar(low)) return(NULL)
  if (grepl("group policy|software restriction|applocker|blocked by your system administrator|\u7cfb\u7d71\u7ba1\u7406\u54e1", low)) {
    return(list(code = "ERR_POLICY_BLOCKED", hint = paste0(
      "\u9019\u53f0\u96fb\u8166\u7684\u7ba1\u7406\u653f\u7b56\u64cb\u4f4f\u4e86\u7a0b\u5f0f\u57f7\u884c\uff0c\u8acb\u806f\u7d61\u96fb\u8166\u6559\u5ba4\u7ba1\u7406\u8005\u6216\u52a9\u6559\u3002",
      " A system policy (AppLocker / Group Policy) blocked a program; ask the lab administrator."
    )))
  }
  if (grepl("permission denied|access is denied|not writable|cannot create dir|cannot open file|\u62d2\u7d55\u5b58\u53d6|\u6c92\u6709\u6b0a\u9650", low)) {
    return(list(code = "ERR_PERMISSION", hint = paste0(
      "\u6c92\u6709\u5beb\u5165\u6216\u8b80\u53d6\u9019\u500b\u4f4d\u7f6e\u7684\u6b0a\u9650\uff1a\u8acb\u628a\u8cc7\u6599\u8207 out_dir \u653e\u5728\u81ea\u5df1\u7684\u8cc7\u6599\u593e\uff08\u4f8b\u5982\u684c\u9762\u6216\u6587\u4ef6\uff09\uff0c",
      "\u4e0d\u8981\u653e\u5728 C:/Program Files\u3001\u5171\u7528\u69ae\u789f\u6216\u552f\u8b80\u7684 USB\u3002",
      " No permission to read/write this location; keep data and out_dir in your own folder (Desktop/Documents)."
    )))
  }
  if (grepl("being used by another process|sharing violation|locked|\u53e6\u4e00\u500b\u7a0b\u5e8f", low)) {
    return(list(code = "ERR_FILE_LOCKED", hint = paste0(
      "\u6a94\u6848\u6b63\u88ab\u5176\u4ed6\u7a0b\u5f0f\uff08\u4f8b\u5982 Excel\u3001SPSS\uff09\u958b\u555f\uff0c\u8acb\u5148\u95dc\u6389\u518d\u8a66\u3002",
      " The file is open in another program (e.g. Excel/SPSS); close it and retry."
    )))
  }
  if (grepl("no such file|does not exist|cannot find the (file|path)", low)) {
    return(list(code = "ERR_NOT_FOUND", hint = paste0(
      "\u627e\u4e0d\u5230\u6a94\u6848\u6216\u8cc7\u6599\u593e\uff0c\u8acb\u78ba\u8a8d\u8def\u5f91\u3002",
      " File or folder not found; check the path."
    )))
  }
  NULL
}

kit_core_packages <- function() {
  c(
    # Base R & recommended
    "base", "stats", "utils", "tools", "graphics", "grDevices", "methods", "datasets", "mgcv",
    # kitverse core
    "kitverse", "kits", "kitJoin", "kitsUI", "kitDesign", "kitmcp",
    # kitverse / kitmcp direct & suggested ecosystem
    "lavaan", "haven", "ggplot2", "jsonlite", "callr",
    "dplyr", "tidyr", "tibble", "readr", "readxl", "purrr", "labelled",
    "psych", "patchwork", "plotly", "bslib", "shiny",
    "rlang", "vctrs", "cli", "ragg", "systemfonts", "zip", "ellmer", "mcptools"
  )
}

kit_optional_packages <- function() {
  data.frame(
    package = c(
      "lme4", "lmerTest", "glmmTMB",
      "survey", "mice",
      "semTools", "tidySEM", "mxsem",
      "mclust", "tidyLPA", "poLCA",
      "emmeans", "broom", "broom.mixed", "performance",
      "effectsize", "report", "parameters", "lavaanExtra", "flextable",
      "DBI", "RSQLite",
      "mgcv", "RTMB",
      "rstan", "cmdstanr", "brms", "rjags", "R2jags",
      "mirt", "TAM", "psychotools", "dexter", "eRm", "cNORM"
    ),
    category = c(
      "HLM/LMM", "HLM/LMM", "GLMM",
      "Survey Weights", "Missing Data",
      "SEM", "SEM", "SEM",
      "LPA/LCA", "LPA/LCA", "LPA/LCA",
      "Post-hoc/Tidiers", "Post-hoc/Tidiers", "Post-hoc/Tidiers", "Diagnostics",
      "SEM/Reporting", "SEM/Reporting", "SEM/Reporting", "SEM/Reporting", "SEM/Reporting",
      "JASP Export", "JASP Export",
      "GAM", "Custom Psychometrics",
      "Bayesian", "Bayesian", "Bayesian", "Bayesian", "Bayesian",
      "Advanced IRT", "Advanced IRT", "Advanced IRT", "Advanced IRT", "Advanced IRT", "Norming"
    ),
    purpose = c(
      "Linear and generalized linear mixed-effects models (HLM/LMM/GLMM)",
      "Satterthwaite/Kenward-Roger p-values for lme4 linear mixed models",
      "Generalized linear mixed models including zero-inflation and dispersion",
      "Complex survey design and sampling weights analysis",
      "Multiple imputation by chained equations for missing data",
      "SEM measurement invariance, MI-SEM pooling, and reliability helpers",
      "SEM, LPA, and longitudinal modeling workflow and visualization",
      "SEM syntax interface powered by OpenMx",
      "Latent profile analysis (LPA) and Gaussian mixture modeling",
      "Tidy interface for Latent Profile Analysis (LPA)",
      "Latent Class Analysis (LCA) for categorical indicators",
      "Estimated marginal means and post-hoc contrasts",
      "Tidy model summary tables",
      "Tidy mixed-effects model summary tables",
      "Model fit indices, ICC, and regression diagnostics",
      "Standardized effect sizes and literature-based SEM fit index interpretation (e.g., Hu & Bentler 1999)",
      "Automated APA-style model reporting and fit/parameter summaries for lavaan and regression models",
      "Formatted parameter tables with CIs and standardized estimates (easystats)",
      "APA SEM fit/parameter tables (nice_fit, nice_lavaan) and SEM path diagrams (lavaan_plot)",
      "Publication-ready APA tables with Word (.docx) and HTML export",
      "Database interface used by kit_export_jasp() to write JASP SQLite archives",
      "SQLite backend used by kit_export_jasp() to write .jasp files",
      "Generalized Additive Models (GAM) for nonlinear trajectories",
      "Automatic differentiation custom statistical and psychometric models",
      "Bayesian modeling via Stan (R interface)",
      "Bayesian modeling via CmdStan (requires cmdstanr::install_cmdstan())",
      "Bayesian multilevel and regression models via Stan",
      "Bayesian MCMC interface to JAGS (requires system JAGS binary)",
      "High-level R interface to JAGS (requires system JAGS binary)",
      "Multidimensional / 2PL / GRM IRT (use kits first for standard KIT PCM/WLE)",
      "Advanced / multidimensional Rasch & IRT (use kits first for standard KIT PCM/WLE)",
      "Psychometric modeling infrastructure and Rasch/PCM tools (use kits first for standard KIT PCM/WLE)",
      "Rasch/ENORM test data management and psychometrics (use kits first for standard KIT PCM/WLE)",
      "Extended Rasch Modeling including CML PCM/RSM (use kits first for standard KIT PCM/RSM)",
      "Continuous norming and developmental norm curves"
    ),
    repo = c(
      rep("CRAN", 25L),
      "https://stan-dev.r-universe.dev",
      rep("CRAN", 9L)
    ),
    needs_toolchain = c(
      rep(FALSE, 24L),
      TRUE, TRUE, TRUE, TRUE, TRUE,
      rep(FALSE, 6L)
    ),
    stringsAsFactors = FALSE
  )
}

kit_normalize_package_names <- function(packages) {
  pkgs <- unique(trimws(as.character(packages)))
  pkgs <- pkgs[nzchar(pkgs)]
  alias_map <- c(jags = "rjags", r2jags = "R2jags")
  vapply(pkgs, function(p) {
    low <- tolower(p)
    if (low %in% names(alias_map)) alias_map[[low]] else p
  }, character(1), USE.NAMES = FALSE)
}

kit_allowed_packages <- function(include_optional = TRUE) {
  if (isTRUE(include_optional)) {
    unique(c(kit_core_packages(), kit_optional_packages()$package))
  } else {
    kit_core_packages()
  }
}

kit_check_packages <- function(packages, allow_external = FALSE) {
  pkgs <- kit_normalize_package_names(packages)
  core <- kit_core_packages()
  opt_tbl <- kit_optional_packages()
  opt_names <- opt_tbl$package

  in_core <- intersect(pkgs, core)
  in_opt <- setdiff(intersect(pkgs, opt_names), core)
  external <- setdiff(pkgs, union(core, opt_names))

  is_installed <- function(p) nzchar(system.file(package = p))
  opt_installed <- in_opt[vapply(in_opt, is_installed, logical(1))]
  opt_missing <- setdiff(in_opt, opt_installed)

  tier_of <- function(p) {
    if (p %in% core) "core"
    else if (p %in% opt_names) "optional"
    else "external"
  }
  purpose_of <- function(p) {
    idx <- match(p, opt_names)
    if (!is.na(idx)) opt_tbl$purpose[idx]
    else if (p %in% core) "Core kitverse/base R ecosystem"
    else "Unlisted external package"
  }
  summary_df <- if (length(pkgs) > 0L) {
    data.frame(
      package = pkgs,
      tier = vapply(pkgs, tier_of, character(1)),
      installed = vapply(pkgs, is_installed, logical(1)),
      purpose = vapply(pkgs, purpose_of, character(1)),
      stringsAsFactors = FALSE
    )
  } else {
    data.frame(package = character(0), tier = character(0), installed = logical(0), purpose = character(0), stringsAsFactors = FALSE)
  }
  summary_md <- format_md_table(summary_df)

  irt_opt <- intersect(in_opt, c("mirt", "TAM", "psychotools", "dexter", "eRm"))
  irt_advisory <- if (length(irt_opt) > 0L) {
    sprintf(
      "Note: %s is on the optional whitelist for advanced IRT (e.g., 2PL/GRM/multidimensional), but kitverse 'kits' (or kitmcp::kit_score_wle) remains the default for standard KIT PCM/WLE workflows.",
      paste(irt_opt, collapse = ", ")
    )
  } else {
    character(0)
  }

  # Tier 3: Unlisted external packages
  if (length(external) > 0L) {
    irt_alt <- intersect(external, c("ltm", "sirt"))
    hint <- if (length(irt_alt) > 0L) {
      sprintf(" Use kitverse's built-in 'kits' (or kitmcp::kit_score_wle) for IRT/PCM/WLE instead of %s.", paste(irt_alt, collapse = ", "))
    } else {
      ""
    }
    if (!isTRUE(allow_external)) {
      return(kit_result(
        status = "blocked",
        data = list(
          packages = I(pkgs),
          core_packages = I(in_core),
          optional_installed = I(opt_installed),
          optional_missing = I(opt_missing),
          external_packages = I(external),
          allow_external_required = TRUE,
          consent_required = length(opt_missing) > 0L,
          summary_table_md = summary_md
        ),
        blocked_reasons = sprintf(
          "Soft package guardrail: non-whitelisted external package(s) requested (%s).%s Prefer kitverse core or approved optional packages first; only proceed with allow_external = TRUE if the user explicitly insists.",
          paste(external, collapse = ", "),
          hint
        ),
        source_tool = "kitmcp::kit_check_packages (\u5957\u4ef6\uff1abase)"
      ))
    }

    return(kit_result(
      status = "warning",
      data = list(
        packages = I(pkgs),
        core_packages = I(in_core),
        optional_installed = I(opt_installed),
        optional_missing = I(opt_missing),
        external_packages = I(external),
        override_approved = TRUE,
        consent_required = length(opt_missing) > 0L,
        summary_table_md = summary_md
      ),
      warnings = c(
        sprintf(
          "External non-whitelisted package(s) allowed by explicit override: %s. Results are not guaranteed to match kitverse/kits expectations.",
          paste(external, collapse = ", ")
        ),
        irt_advisory
      ),
      source_tool = "kitmcp::kit_check_packages (\u5957\u4ef6\uff1abase)",
      disclaimer = sprintf(
        "\u5df2\u653e\u884c\u975e\u767d\u540d\u55ae\u5916\u90e8\u5957\u4ef6\uff08%s\uff09\uff0c\u7121\u6cd5\u4fdd\u8b49\u6578\u503c\u8207\u91cf\u5c3a\u8207\u5de5\u4f5c\u574a\u9810\u671f\u4e00\u81f4\u3002",
        paste(external, collapse = ", ")
      )
    ))
  }

  # Tier 2: Approved optional whitelist packages that are not yet installed -> ask user consent
  if (length(opt_missing) > 0L) {
    tc_pkgs <- opt_missing[opt_tbl$needs_toolchain[match(opt_missing, opt_names)]]
    warns <- c(
      sprintf(
        "Optional whitelisted package(s) not installed: %s. Ask the user for consent before calling kit_install_package(..., user_confirmed = TRUE).",
        paste(opt_missing, collapse = ", ")
      ),
      if (length(tc_pkgs) > 0L) sprintf(
        "System prerequisite notice: %s may require a C++ compiler toolchain (Rtools/Xcode) or external binary (CmdStan/JAGS).",
        paste(tc_pkgs, collapse = ", ")
      ) else character(0),
      irt_advisory
    )
    return(kit_result(
      status = "warning",
      data = list(
        packages = I(pkgs),
        core_packages = I(in_core),
        optional_installed = I(opt_installed),
        optional_missing = I(opt_missing),
        external_packages = I(character(0)),
        consent_required = TRUE,
        consent_prompt = sprintf(
          "\u8981\u505a\u9019\u9805\u5206\u6790\uff0c\u6211\u5011\u9700\u8981\u5b89\u88dd\u767d\u540d\u55ae\u5957\u4ef6\uff1a%s\uff0c\u8acb\u554f\u662f\u5426\u540c\u610f\u5b89\u88dd\uff1f",
          paste(opt_missing, collapse = ", ")
        ),
        summary_table_md = summary_md
      ),
      warnings = warns,
      source_tool = "kitmcp::kit_check_packages (\u5957\u4ef6\uff1abase)"
    ))
  }

  # All requested packages are core or already-installed optional whitelist
  kit_result(
    status = "ok",
    data = list(
      packages = I(pkgs),
      core_packages = I(in_core),
      optional_installed = I(opt_installed),
      optional_missing = I(character(0)),
      external_packages = I(character(0)),
      consent_required = FALSE,
      summary_table_md = summary_md
    ),
    warnings = irt_advisory,
    source_tool = "kitmcp::kit_check_packages (\u5957\u4ef6\uff1abase)"
  )
}

check_min_cell_size <- function(n, min_n = 10L) {
  if (is.na(n) || n < min_n) {
    return(kit_result(
      status = "blocked",
      blocked_reasons = sprintf("Cell size n = %s is below minimum privacy threshold (%d).", as.character(n), min_n),
      source_tool = "kitmcp::privacy_gate"
    ))
  }
  NULL
}
