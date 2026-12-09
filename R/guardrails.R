# Guardrails: status state machine, error sanitizer, minimum cell size gate, provenance footer

encode_file_uri <- function(path) {
  norm <- sub("^/+", "", normalizePath(path, winslash = "/", mustWork = FALSE))
  parts <- strsplit(norm, "/", fixed = TRUE)[[1L]]
  enc_parts <- vapply(parts, function(seg) {
    if (grepl("^[A-Za-z]:$", seg)) seg else utils::URLencode(seg, reserved = FALSE)
  }, character(1))
  paste0("file:///", paste(enc_parts, collapse = "/"))
}

kit_allowed_roots <- function(allow_artifact_dir = TRUE) {
  roots <- character(0)
  env_root <- Sys.getenv("KITMCP_ROOT", unset = "")
  if (nzchar(env_root)) {
    roots <- c(roots, normalizePath(env_root, winslash = "/", mustWork = FALSE))
  } else {
    roots <- c(roots, normalizePath(getwd(), winslash = "/", mustWork = FALSE))
  }
  if (isTRUE(allow_artifact_dir)) {
    roots <- c(
      roots,
      normalizePath(tempdir(), winslash = "/", mustWork = FALSE),
      normalizePath(kit_artifact_dir(NULL), winslash = "/", mustWork = FALSE)
    )
    cache_dir <- Sys.getenv("KITMCP_CACHE_DIR", unset = "")
    if (nzchar(cache_dir)) {
      roots <- c(roots, normalizePath(cache_dir, winslash = "/", mustWork = FALSE))
    }
  }
  unique(sub("/+$", "", roots))
}

is_path_allowed <- function(path, allow_artifact_dir = TRUE) {
  if (is.null(path) || !is.character(path) || length(path) != 1L || !nzchar(path)) {
    return(FALSE)
  }
  norm_p <- sub("/+$", "", normalizePath(path, winslash = "/", mustWork = FALSE))
  roots <- kit_allowed_roots(allow_artifact_dir = allow_artifact_dir)
  if (.Platform$OS.type == "windows") {
    norm_p <- tolower(norm_p)
    roots <- tolower(roots)
  }
  any(vapply(roots, function(r) {
    identical(norm_p, r) || startsWith(norm_p, paste0(r, "/"))
  }, logical(1)))
}

format_clickable_source <- function(source_tool) {
  if (is.null(source_tool) || !nzchar(source_tool)) {
    return("[kitmcp](https://github.com/jiewenTsai/kitmcp)")
  }
  if (grepl("\\]\\(", source_tool)) {
    return(source_tool)
  }
  base_url <- "https://github.com/jiewenTsai/kitmcp/blob/main/R/"
  file_map <- c(
    "kitmcp::kit_search_codebook" = "tools_codebook.R",
    "kitmcp::kit_validate_item_selection" = "tools_codebook.R",
    "kitmcp::kit_inspect_dir" = "tools_inspect.R",
    "kitmcp::kit_convert_file" = "tools_data.R",
    "kitmcp::kit_join_prepare" = "tools_data.R",
    "kitmcp::kit_score_wle" = "tools_score.R",
    "kitmcp::kit_sem_syntax" = "tools_sem.R",
    "kitmcp::kit_plot" = "tools_plot.R",
    "kitmcp::sanitize_error" = "guardrails.R",
    "kitmcp::privacy_gate" = "guardrails.R",
    "kitmcp::kit_check_packages" = "guardrails.R"
  )
  for (nm in names(file_map)) {
    if (startsWith(source_tool, nm)) {
      rest <- substring(source_tool, nchar(nm) + 1L)
      return(sprintf("[%s](%s%s)%s", nm, base_url, file_map[[nm]], rest))
    }
  }
  if (identical(source_tool, "kitmcp")) {
    return("[kitmcp](https://github.com/jiewenTsai/kitmcp)")
  }
  sprintf("[%s](https://github.com/jiewenTsai/kitmcp)", source_tool)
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

  src_link <- format_clickable_source(source_tool)
  footer <- if (!is.null(disclaimer) && nzchar(disclaimer)) {
    sprintf("[\u4f86\u6e90\uff1a%s \uff5c \u8b66\u8a9e\uff1a%s]", src_link, disclaimer)
  } else {
    sprintf("[\u4f86\u6e90\uff1a%s]", src_link)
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

  # Privacy: NEVER return local_log path or raw conditionMessage to LLM
  kit_result(
    status = "blocked",
    data = list(error_code = code),
    blocked_reasons = sprintf("Internal error (%s). Details written to local audit log only.", code),
    source_tool = paste0("kitmcp::sanitize_error (", code, ")")
  )
}

kit_allowed_packages <- function() {
  c(
    # Base R
    "base", "stats", "utils", "tools", "graphics", "grDevices", "methods", "datasets",
    # kitverse core
    "kitverse", "kits", "kitJoin", "kitsUI", "kitDesign", "kitmcp",
    # kitverse / kitmcp direct & suggested ecosystem
    "lavaan", "haven", "ggplot2", "jsonlite", "callr",
    "dplyr", "tidyr", "tibble", "readr", "readxl", "purrr", "labelled",
    "psych", "patchwork", "plotly", "bslib", "shiny", "RTMB", "psychotools",
    "rlang", "vctrs", "cli", "ragg", "systemfonts", "zip", "ellmer", "mcptools"
  )
}

kit_check_packages <- function(packages, allow_external = FALSE) {
  pkgs <- unique(trimws(as.character(packages)))
  pkgs <- pkgs[nzchar(pkgs)]
  allowed <- kit_allowed_packages()
  external <- setdiff(pkgs, allowed)

  if (length(external) == 0L) {
    return(kit_result(
      status = "ok",
      data = list(packages = I(pkgs), external_packages = I(character(0))),
      source_tool = "kitmcp::kit_check_packages (\u5957\u4ef6\uff1abase)"
    ))
  }

  irt_alt <- intersect(external, c("TAM", "mirt", "eRm", "ltm", "sirt"))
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
        external_packages = I(external),
        allow_external_required = TRUE
      ),
      blocked_reasons = sprintf(
        "Soft package guardrail: non-kitverse/kitmcp package(s) requested (%s).%s Prefer kitverse/kitmcp dependencies first; only proceed with allow_external = TRUE if the user explicitly insists.",
        paste(external, collapse = ", "),
        hint
      ),
      source_tool = "kitmcp::kit_check_packages (\u5957\u4ef6\uff1abase)"
    ))
  }

  kit_result(
    status = "warning",
    data = list(
      packages = I(pkgs),
      external_packages = I(external),
      override_approved = TRUE
    ),
    warnings = sprintf(
      "External non-kitverse package(s) allowed by explicit override: %s. Results are not guaranteed to match kitverse/kits expectations.",
      paste(external, collapse = ", ")
    ),
    source_tool = "kitmcp::kit_check_packages (\u5957\u4ef6\uff1abase)",
    disclaimer = sprintf(
      "\u5df2\u653e\u884c\u975e kitverse/kitmcp \u9810\u8a2d\u5957\u4ef6\uff08%s\uff09\uff0c\u7121\u6cd5\u4fdd\u8b49\u6578\u503c\u8207\u91cf\u5c3a\u8207\u5de5\u4f5c\u574a\u9810\u671f\u4e00\u81f4\u3002",
      paste(external, collapse = ", ")
    )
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
