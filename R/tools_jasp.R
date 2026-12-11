# Privacy-preserving JASP (.jasp) SEM archive exporter

kit_parse_jasp_models <- function(models, default_title = "KIT SEM Analysis") {
  if (is.null(models) || length(models) == 0L) {
    return(list())
  }
  # Single syntax string
  if (is.character(models) && length(models) == 1L && is.null(names(models))) {
    return(list(list(name = "Model 1", syntax = models, analysis_title = default_title)))
  }
  # Named character vector: c(M1 = "...", M2 = "...")
  if (is.character(models)) {
    nms <- names(models)
    if (is.null(nms)) nms <- paste("Model", seq_along(models))
    nms[!nzchar(trimws(nms))] <- paste("Model", which(!nzchar(trimws(nms))))
    return(lapply(seq_along(models), function(i) {
      list(name = trimws(nms[i]), syntax = as.character(models[i]), analysis_title = default_title)
    }))
  }
  # Data frame (e.g. from jsonlite simplification)
  if (is.data.frame(models)) {
    out <- vector("list", nrow(models))
    for (i in seq_len(nrow(models))) {
      nm <- if ("name" %in% names(models) && !is.na(models$name[i]) && nzchar(trimws(models$name[i]))) {
        trimws(as.character(models$name[i]))
      } else {
        paste("Model", i)
      }
      syn <- if ("syntax" %in% names(models)) as.character(models$syntax[i]) else ""
      at <- if ("analysis_title" %in% names(models) && !is.na(models$analysis_title[i]) && nzchar(trimws(models$analysis_title[i]))) {
        trimws(as.character(models$analysis_title[i]))
      } else {
        default_title
      }
      out[[i]] <- list(name = nm, syntax = syn, analysis_title = at)
    }
    return(out)
  }
  # List of model specs
  if (is.list(models)) {
    # Single model object list(name=..., syntax=...)
    if (!is.null(models$syntax) && is.character(models$syntax)) {
      models <- list(models)
    }
    out <- vector("list", length(models))
    for (i in seq_along(models)) {
      m <- models[[i]]
      if (is.character(m) && length(m) == 1L) {
        nm <- if (!is.null(names(models)) && nzchar(trimws(names(models)[i]))) trimws(names(models)[i]) else paste("Model", i)
        out[[i]] <- list(name = nm, syntax = m, analysis_title = default_title)
      } else if (is.list(m)) {
        nm <- if (!is.null(m$name) && nzchar(trimws(as.character(m$name)[1L]))) trimws(as.character(m$name)[1L]) else paste("Model", i)
        syn <- if (!is.null(m$syntax)) paste(as.character(unlist(m$syntax)), collapse = "\n") else ""
        at <- if (!is.null(m$analysis_title) && nzchar(trimws(as.character(m$analysis_title)[1L]))) {
          trimws(as.character(m$analysis_title)[1L])
        } else {
          default_title
        }
        out[[i]] <- list(name = nm, syntax = syn, analysis_title = at)
      }
    }
    return(Filter(Negate(is.null), out))
  }
  list()
}

#' Why lavaan syntax must not be run, or NULL when it is safe
#'
#' lavaan evaluates the right-hand side of `:=`, `==`, `<` and `>` (and modifiers) as R code, so a
#' model could run any R function (system(), file writes, Sys.sleep()). Syntax may come from a
#' file or web page the AI read, so only lavaan's own modifiers and plain math are allowed.
#' @noRd
kit_lavaan_syntax_unsafe <- function(syn) {
  lines <- strsplit(paste(as.character(syn), collapse = "\n"), "\n", fixed = TRUE)[[1L]]
  code <- paste(sub("[#!].*$", "", lines), collapse = "\n")
  bad_chars <- c("`", "$", "@", "{", "}", "[", "]", "%", "\\", "::", "<-", "->")
  if (any(vapply(bad_chars, grepl, logical(1), x = code, fixed = TRUE))) {
    return("Model syntax contains characters that lavaan syntax does not use (` $ @ { } [ ] % \\ :: <- ->).")
  }
  if (grepl("\\)\\s*\\(", code)) return("Model syntax calls the result of an expression, which lavaan syntax does not use.")
  calls <- regmatches(code, gregexpr("[A-Za-z.][A-Za-z0-9._]*\\s*\\(", code))[[1L]]
  calls <- unique(sub("\\s*\\($", "", calls))
  ok <- c("c", "start", "label", "equal", "lower", "upper", "efa", "rv", "prior", "fixed",
          "exp", "log", "sqrt", "abs", "pnorm", "qnorm", "plogis", "qlogis", "min", "max")
  bad <- setdiff(calls, ok)
  if (length(bad) > 0L) {
    return(paste0("Model syntax may only use lavaan modifiers and basic math, not: ",
                  paste(bad, collapse = ", "), "()."))
  }
  NULL
}

kit_jasp_extract_vars <- function(syntax, col_names) {
  syn <- paste(as.character(syntax), collapse = "\n")
  if (!nzchar(trimws(syn))) {
    return(list(ok = FALSE, error = "Empty lavaan syntax.", used_vars = character(0), missing_vars = character(0)))
  }

  unsafe <- kit_lavaan_syntax_unsafe(syn)
  if (!is.null(unsafe)) {
    return(list(ok = FALSE, error = unsafe, used_vars = character(0), missing_vars = character(0)))
  }

  if (requireNamespace("lavaan", quietly = TRUE)) {
    pt <- tryCatch(lavaan::lavaanify(syn), error = function(e) e)
    if (inherits(pt, "error")) {
      return(list(ok = FALSE, error = paste("Invalid lavaan syntax:", conditionMessage(pt)), used_vars = character(0), missing_vars = character(0)))
    }
    latents <- unique(pt$lhs[pt$op %in% c("=~", "<~")])
    defined <- unique(pt$lhs[pt$op == ":="])
    # Exclude defined-parameter formulas (:=), constraints (==, <, >), and ordinal thresholds (|)
    pt_eq <- pt[!(pt$op %in% c(":=", "==", "<", ">", "|")), , drop = FALSE]
    cand <- unique(c(pt_eq$lhs, pt_eq$rhs, pt$lhs[pt$op == "|"]))
    cand <- cand[nzchar(cand) & !(cand %in% c("1", latents, defined))]
    # Drop numeric constants or constraint expressions
    cand <- cand[!grepl("^[0-9.eE+-]+$", cand)]
    used <- intersect(col_names, cand)
    missing <- setdiff(cand, col_names)
    return(list(ok = length(missing) == 0L, error = if (length(missing) > 0L) paste("Variables not found in dataset:", paste(missing, collapse = ", ")) else NULL, used_vars = used, missing_vars = missing))
  }

  # Fallback when lavaan is not installed: token match against col_names
  lines_clean <- sub("#.*$", "", strsplit(syn, "\n", fixed = TRUE)[[1L]])
  toks <- unique(unlist(regmatches(paste(lines_clean, collapse = " "), gregexpr("[A-Za-z][A-Za-z0-9_.]*", paste(lines_clean, collapse = " ")))))
  used <- intersect(col_names, toks)
  if (length(used) == 0L) {
    return(list(ok = FALSE, error = "No dataset columns matched in SEM syntax.", used_vars = character(0), missing_vars = character(0)))
  }
  list(ok = TRUE, error = NULL, used_vars = used, missing_vars = character(0))
}

kit_jasp_encode_model <- function(mname, syn_txt, used_vars, col_types) {
  enc_names <- sprintf("JaspColumn_%d_Encoded", seq_along(used_vars) * 3L)
  lines_clean <- sub("#.*$", "", strsplit(syn_txt, "\n", fixed = TRUE)[[1L]])
  enc_syn <- paste(lines_clean, collapse = "\n")
  # Replace longer variable names first to avoid partial prefix collisions
  ord <- order(nchar(used_vars), decreasing = TRUE)
  for (k in ord) {
    enc_syn <- gsub(paste0("\\b", used_vars[k], "\\b"), enc_names[k], enc_syn)
  }
  v_types <- vapply(used_vars, function(v) {
    if (!is.null(col_types[[v]])) col_types[[v]] else "scale"
  }, character(1), USE.NAMES = FALSE)
  list(
    name = list(mname),
    syntax = list(
      columns = as.list(enc_names),
      model = enc_syn,
      modelOriginal = syn_txt,
      optionKey = "value",
      prefixedColumns = list(`data.` = list()),
      types = as.list(v_types),
      value = as.list(used_vars)
    )
  )
}

kit_export_jasp <- function(artifact_id_or_path,
                            models,
                            out_path = NULL,
                            out_dir = NULL,
                            title = "KIT SEM Analysis",
                            estimator = "mlr",
                            missing = "fiml",
                            standardized = TRUE,
                            additional_fit_measures = TRUE,
                            path_plot = FALSE,
                            recode_missing = TRUE) {
  # Check optional SQLite dependencies
  req_pkgs <- c("DBI", "RSQLite")
  miss_pkgs <- req_pkgs[!vapply(req_pkgs, function(p) nzchar(system.file(package = p)), logical(1))]
  if (length(miss_pkgs) > 0L) {
    return(kit_result(
      status = "blocked",
      data = list(
        missing_packages = I(miss_pkgs),
        consent_required = TRUE
      ),
      blocked_reasons = sprintf(
        "kit_export_jasp requires optional whitelisted package(s): %s. Ask user consent and install via kit_install_package(packages = %s, user_confirmed = TRUE).",
        paste(miss_pkgs, collapse = ", "),
        paste(deparse(miss_pkgs), collapse = "")
      ),
      source_tool = "kitmcp::kit_export_jasp (\u5957\u4ef6\uff1aDBI, RSQLite, jsonlite)"
    ))
  }

  # Validate estimator and missing options against JASP jaspSem schema
  est <- tolower(trimws(as.character(estimator)[1L]))
  valid_est <- c("default", "ml", "mlr", "mlm", "wlsmv", "dwls", "gls", "uls")
  if (!(est %in% valid_est)) {
    return(kit_result(
      status = "blocked",
      blocked_reasons = sprintf("Unsupported JASP SEM estimator '%s'. Choose one of: %s.", est, paste(valid_est, collapse = ", ")),
      source_tool = "kitmcp::kit_export_jasp (\u5957\u4ef6\uff1aDBI, RSQLite, jsonlite)"
    ))
  }
  miss_opt <- tolower(trimws(as.character(missing)[1L]))
  if (identical(miss_opt, "ml")) miss_opt <- "fiml"
  if (!(miss_opt %in% c("fiml", "listwise"))) {
    return(kit_result(
      status = "blocked",
      blocked_reasons = sprintf("Unsupported missing-data option '%s'. Choose 'fiml' or 'listwise'.", miss_opt),
      source_tool = "kitmcp::kit_export_jasp (\u5957\u4ef6\uff1aDBI, RSQLite, jsonlite)"
    ))
  }

  # Resolve input data path
  art <- resolve_artifact(artifact_id_or_path)
  in_path <- if (is.list(art)) art$path else NULL
  if (is.null(in_path) || !file.exists(in_path)) {
    return(kit_result(
      status = "blocked",
      blocked_reasons = "Input data file or artifact_id does not exist.",
      source_tool = "kitmcp::kit_export_jasp (\u5957\u4ef6\uff1aDBI, RSQLite, jsonlite)"
    ))
  }
  if (!is_path_allowed(in_path)) {
    return(kit_result(
      status = "blocked",
      blocked_reasons = kit_outside_reason("Input path is outside the allowed workspace directory."),
      source_tool = "kitmcp::kit_export_jasp (\u5957\u4ef6\uff1aDBI, RSQLite, jsonlite)"
    ))
  }

  # Parse models
  parsed_models <- kit_parse_jasp_models(models, default_title = title)
  if (length(parsed_models) == 0L) {
    return(kit_result(
      status = "blocked",
      blocked_reasons = "At least one SEM model (name + lavaan syntax) is required.",
      source_tool = "kitmcp::kit_export_jasp (\u5957\u4ef6\uff1aDBI, RSQLite, jsonlite)"
    ))
  }

  # Load dataset safely (never return raw rows/IDs)
  ext <- tolower(tools::file_ext(in_path))
  dat <- if (ext == "sav") {
    as.data.frame(haven::zap_labels(haven::read_sav(in_path)), stringsAsFactors = FALSE)
  } else if (ext == "csv") {
    kit_read_csv_safe(in_path)
  } else {
    return(kit_result(
      status = "blocked",
      blocked_reasons = sprintf("Unsupported input format '.%s'; use .csv or .sav.", ext),
      source_tool = "kitmcp::kit_export_jasp (\u5957\u4ef6\uff1aDBI, RSQLite, jsonlite)"
    ))
  }

  gate <- check_min_cell_size(nrow(dat), min_n = 10L)
  if (!is.null(gate)) return(gate)

  # Optional KIT missing code recoding
  kit_miss <- c(7777, 8888, 9995, 9996, 9999)
  n_recoded <- 0L
  if (isTRUE(recode_missing)) {
    for (j in seq_along(dat)) {
      if (is.numeric(dat[[j]])) {
        hit <- !is.na(dat[[j]]) & (dat[[j]] %in% kit_miss)
        if (any(hit)) {
          dat[[j]][hit] <- NA_real_
          n_recoded <- n_recoded + sum(hit)
        }
      }
    }
  }

  cols <- names(dat)
  n_rows <- nrow(dat)
  n_cols <- ncol(dat)

  # Determine JASP column types
  col_type_vec <- vapply(seq_len(n_cols), function(j) {
    nm <- cols[j]
    v <- dat[[j]]
    if (is.ordered(v)) "ordinal"
    else if (is.character(v) || is.factor(v) || is.logical(v) || tolower(nm) %in% c("id", "baby_id", "release_id", "visit_id")) "nominal"
    else "scale"
  }, character(1))
  col_types <- stats::setNames(as.list(col_type_vec), cols)

  # Validate all models before touching disk
  validated <- vector("list", length(parsed_models))
  for (i in seq_along(parsed_models)) {
    m <- parsed_models[[i]]
    chk <- kit_jasp_extract_vars(m$syntax, cols)
    if (!isTRUE(chk$ok)) {
      return(kit_result(
        status = "blocked",
        blocked_reasons = sprintf("Model '%s' failed validation: %s", m$name, chk$error),
        source_tool = "kitmcp::kit_export_jasp (\u5957\u4ef6\uff1aDBI, RSQLite, jsonlite)"
      ))
    }
    validated[[i]] <- list(
      name = m$name,
      syntax = m$syntax,
      analysis_title = m$analysis_title,
      used_vars = chk$used_vars
    )
  }

  # Resolve output .jasp path
  if (!is.null(out_dir) && nzchar(out_dir) && !is_path_allowed(out_dir)) {
    return(kit_result(
      status = "blocked",
      blocked_reasons = kit_outside_reason("Output directory is outside the allowed workspace directory."),
      source_tool = "kitmcp::kit_export_jasp (\u5957\u4ef6\uff1aDBI, RSQLite, jsonlite)"
    ))
  }
  target_dir <- if (!is.null(out_dir) && nzchar(out_dir)) out_dir else kit_artifact_dir(NULL)
  if (is.null(out_path) || !nzchar(out_path)) {
    dir.create(target_dir, recursive = TRUE, showWarnings = FALSE)
    out_jasp <- file.path(target_dir, sprintf("kit_sem_%s.jasp", format(Sys.time(), "%Y%m%d_%H%M%S")))
  } else {
    out_jasp <- out_path
    if (!grepl("\\.jasp$", out_jasp, ignore.case = TRUE)) out_jasp <- paste0(out_jasp, ".jasp")
    if (!is_path_allowed(out_jasp)) {
      return(kit_result(
        status = "blocked",
        blocked_reasons = kit_outside_reason("Output .jasp path is outside the allowed workspace directory."),
        source_tool = "kitmcp::kit_export_jasp (\u5957\u4ef6\uff1aDBI, RSQLite, jsonlite)"
      ))
    }
    dir.create(dirname(out_jasp), recursive = TRUE, showWarnings = FALSE)
  }
  out_jasp <- normalizePath(out_jasp, winslash = "/", mustWork = FALSE)

  # Locate bundled golden template
  tmpl_dir <- system.file("extdata", "jasp_template", package = "kitmcp")
  if (!nzchar(tmpl_dir) || !file.exists(file.path(tmpl_dir, "internal.sqlite"))) {
    return(kit_result(
      status = "blocked",
      blocked_reasons = "Bundled JASP template not found in kitmcp installation.",
      source_tool = "kitmcp::kit_export_jasp (\u5957\u4ef6\uff1aDBI, RSQLite, jsonlite)"
    ))
  }

  work_dir <- tempfile("kitmcp_jasp_")
  dir.create(work_dir, recursive = TRUE)
  on.exit(unlink(work_dir, recursive = TRUE, force = TRUE), add = TRUE)

  file.copy(file.path(tmpl_dir, "manifest.json"), file.path(work_dir, "manifest.json"), overwrite = TRUE)
  file.copy(file.path(tmpl_dir, "internal.sqlite"), file.path(work_dir, "internal.sqlite"), overwrite = TRUE)

  # Populate internal.sqlite
  con <- DBI::dbConnect(RSQLite::SQLite(), file.path(work_dir, "internal.sqlite"))
  on.exit(if (DBI::dbIsValid(con)) DBI::dbDisconnect(con), add = TRUE, after = FALSE)
  DBI::dbExecute(con, "DELETE FROM Columns")
  DBI::dbExecute(con, "DELETE FROM Labels")
  DBI::dbExecute(con, "DROP TABLE IF EXISTS DataSet_1")

  col_defs <- c("rowNumber INTEGER PRIMARY KEY", "Filter_1 INTEGER", sprintf("Column_%d INTEGER", seq_len(n_cols)))
  DBI::dbExecute(con, sprintf("CREATE TABLE DataSet_1 (%s)", paste(col_defs, collapse = ", ")))

  col_tbl <- data.frame(
    id = seq_len(n_cols),
    dataSet = 1L,
    name = cols,
    title = cols,
    description = NA_character_,
    columnType = col_type_vec,
    colIdx = seq_len(n_cols) - 1L,
    invalidated = NA_integer_,
    codeType = NA_character_,
    rCode = NA_character_,
    error = NA_character_,
    constructorJson = NA_character_,
    analysisId = NA_integer_,
    revision = 6L,
    emptyValuesJson = NA_character_,
    autoSortByValue = NA_integer_,
    dropLevels = 1L,
    computeFilter = "",
    hasLabels = 1L,
    stringsAsFactors = FALSE
  )
  DBI::dbAppendTable(con, "Columns", col_tbl)

  ds_df <- data.frame(rowNumber = seq_len(n_rows), Filter_1 = 1L)
  lbl_list <- vector("list", n_cols)
  next_lbl_id <- 1L
  for (j in seq_len(n_cols)) {
    v <- dat[[j]]
    if (is.factor(v)) v <- as.character(v)
    if (is.logical(v)) v <- as.integer(v)
    is_chr <- is.character(v)
    u <- sort(unique(v[!is.na(v)]))
    m <- length(u)
    if (m > 0L) {
      orig_json <- if (is_chr) {
        vapply(u, function(val) paste0(as.character(jsonlite::toJSON(val, auto_unbox = TRUE)), "\n"), character(1), USE.NAMES = FALSE)
      } else {
        sprintf("%.15g\n", as.numeric(u))
      }
      lbl_list[[j]] <- data.frame(
        id = seq.int(next_lbl_id, length.out = m),
        columnId = j,
        value = seq_len(m),
        ordering = seq_len(m) - 1L,
        filterAllows = 1L,
        label = "",
        originalValueJson = orig_json,
        description = "",
        userAdded = 0L,
        stringsAsFactors = FALSE
      )
      next_lbl_id <- next_lbl_id + m
      ds_df[[sprintf("Column_%d", j)]] <- match(v, u)
    } else {
      ds_df[[sprintf("Column_%d", j)]] <- NA_integer_
    }
  }
  lbl_nonempty <- Filter(Negate(is.null), lbl_list)
  if (length(lbl_nonempty) > 0L) {
    DBI::dbAppendTable(con, "Labels", do.call(rbind, lbl_nonempty))
  }
  DBI::dbAppendTable(con, "DataSet_1", ds_df)
  DBI::dbDisconnect(con)

  # Group validated models by analysis_title (preserving order)
  base_an <- jsonlite::fromJSON(file.path(tmpl_dir, "sem_analysis_template.json"), simplifyVector = FALSE)
  titles <- unique(vapply(validated, function(m) m$analysis_title, character(1)))
  analyses_list <- lapply(seq_along(titles), function(idx) {
    t_cur <- titles[idx]
    sub_mods <- Filter(function(m) identical(m$analysis_title, t_cur), validated)
    enc_mods <- lapply(sub_mods, function(m) {
      kit_jasp_encode_model(m$name, m$syntax, m$used_vars, col_types)
    })
    an <- base_an
    an$id <- as.integer(idx - 1L)
    an$columns <- as.list(cols)
    an$title <- t_cur
    an$options$estimator <- est
    an$options$naAction <- miss_opt
    an$options$standardizedEstimate <- isTRUE(standardized)
    an$options$standardizedEstimateType <- "all"
    an$options$additionalFitMeasures <- isTRUE(additional_fit_measures)
    an$options$pathPlot <- isTRUE(path_plot)
    an$options$models <- enc_mods
    an
  })

  writeLines(
    enc2utf8(as.character(jsonlite::toJSON(list(analyses = analyses_list), auto_unbox = TRUE, pretty = TRUE))),
    file.path(work_dir, "analyses.json"),
    useBytes = TRUE
  )
  writeLines("<html><body></body></html>", file.path(work_dir, "index.html"), useBytes = TRUE)

  # Pack .jasp ZIP archive
  if (file.exists(out_jasp)) unlink(out_jasp, force = TRUE)
  files_to_zip <- c("manifest.json", "internal.sqlite", "analyses.json", "index.html")
  if (nzchar(system.file(package = "zip"))) {
    zip::zipr(zipfile = out_jasp, files = file.path(work_dir, files_to_zip), mode = "cherry-pick")
  } else {
    old_wd <- setwd(work_dir)
    on.exit(setwd(old_wd), add = TRUE, after = FALSE)
    suppressWarnings(utils::zip(zipfile = out_jasp, files = files_to_zip, flags = "-q"))
  }

  if (!file.exists(out_jasp) || file.info(out_jasp)$size <= 0) {
    return(kit_result(
      status = "blocked",
      blocked_reasons = "Failed to create .jasp ZIP archive.",
      source_tool = "kitmcp::kit_export_jasp (\u5957\u4ef6\uff1aDBI, RSQLite, jsonlite)"
    ))
  }

  summary_df <- data.frame(
    analysis_card = vapply(validated, function(m) m$analysis_title, character(1)),
    model = vapply(validated, function(m) m$name, character(1)),
    n_vars = vapply(validated, function(m) length(m$used_vars), integer(1)),
    estimator = est,
    missing = miss_opt,
    standardized = isTRUE(standardized),
    stringsAsFactors = FALSE
  )

  warns <- c(
    "This .jasp archive stores the validated dataset and JASP SEM model options without pre-cached results; double-click it in JASP to compute all models automatically, then save if desired."
  )
  if (n_recoded > 0L) {
    warns <- c(warns, sprintf("Recoded %d KIT missing-code cell(s) (7777/8888/9995/9996/9999) to NA before exporting.", n_recoded))
  }

  r_code <- sprintf(
    'kitmcp::kit_export_jasp(%s, models = %s, out_path = %s, estimator = "%s", missing = "%s", standardized = %s)',
    deparse(artifact_id_or_path),
    paste0("list(", paste(vapply(validated, function(m) sprintf('list(name = %s, syntax = "...")', deparse(m$name)), character(1)), collapse = ", "), ")"),
    deparse(out_jasp),
    est,
    miss_opt,
    if (isTRUE(standardized)) "TRUE" else "FALSE"
  )

  kit_result(
    status = "ok",
    data = list(
      jasp_path = out_jasp,
      jasp_uri = encode_file_uri(out_jasp),
      file_size_bytes = as.integer(file.info(out_jasp)$size),
      n_rows = as.integer(n_rows),
      n_cols = as.integer(n_cols),
      n_analyses = as.integer(length(analyses_list)),
      n_models = as.integer(length(validated)),
      n_missing_recoded = as.integer(n_recoded),
      summary_table_md = format_md_table(summary_df)
    ),
    warnings = warns,
    reproducible_r_code = r_code,
    source_tool = "kitmcp::kit_export_jasp (\u5957\u4ef6\uff1aDBI, RSQLite, jsonlite)"
  )
}
