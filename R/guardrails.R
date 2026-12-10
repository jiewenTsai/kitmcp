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

kit_path_compare_key <- function(path) {
  norm <- sub("/+$", "", kit_clean_path(path))
  if (identical(Sys.info()[["sysname"]], "Darwin")) {
    nfc <- suppressWarnings(tryCatch(iconv(norm, from = "UTF-8-MAC", to = "UTF-8"), error = function(e) NA_character_))
    if (!is.na(nfc) && nzchar(nfc)) norm <- nfc
  }
  if (.Platform$OS.type == "windows") {
    norm <- tolower(norm)
  }
  norm
}

encode_file_uri <- function(path) {
  norm <- sub("^/+", "", kit_clean_path(path))
  parts <- strsplit(norm, "/", fixed = TRUE)[[1L]]
  enc_parts <- vapply(parts, function(seg) {
    if (grepl("^[A-Za-z]:$", seg)) seg else utils::URLencode(enc2utf8(seg), reserved = FALSE)
  }, character(1))
  paste0("file:///", paste(enc_parts, collapse = "/"))
}

kit_allowed_roots <- function(allow_artifact_dir = TRUE) {
  roots <- character(0)
  env_root <- kit_mark_utf8(Sys.getenv("KITMCP_ROOT", unset = ""))
  if (nzchar(env_root)) {
    roots <- c(roots, kit_clean_path(env_root))
  } else {
    roots <- c(roots, kit_clean_path(getwd()))
  }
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
  unique(sub("/+$", "", roots))
}

is_path_allowed <- function(path, allow_artifact_dir = TRUE) {
  if (is.null(path) || !is.character(path) || length(path) != 1L || is.na(path) || !nzchar(path)) {
    return(FALSE)
  }
  norm_p <- kit_path_compare_key(path)
  roots <- vapply(kit_allowed_roots(allow_artifact_dir = allow_artifact_dir), kit_path_compare_key, character(1))
  any(vapply(roots, function(r) {
    identical(norm_p, r) || startsWith(norm_p, paste0(r, "/"))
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
  kv <- tryCatch(as.character(utils::packageVersion("kitmcp")), error = function(e) "dev")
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

  # Privacy: NEVER return local_log path or raw conditionMessage to LLM
  kit_result(
    status = "blocked",
    data = list(error_code = code),
    blocked_reasons = sprintf("Internal error (%s). Details written to local audit log only.", code),
    source_tool = paste0("kitmcp::sanitize_error (", code, ")")
  )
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
