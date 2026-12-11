# Token-minimal, privacy-preserving lavaan SEM runner with key-parameter filtering & anomaly alerts

kit_sem_run <- function(artifact_id_or_path,
                        models,
                        estimator = "MLR",
                        missing = "fiml",
                        recode_missing = TRUE,
                        include_loadings = c("summary", "full"),
                        save_full_csv = TRUE,
                        out_dir = NULL) {
  include_loadings <- match.arg(include_loadings)

  if (!requireNamespace("lavaan", quietly = TRUE)) {
    return(kit_result(
      status = "blocked",
      blocked_reasons = "Package 'lavaan' is required for kit_sem_run().",
      source_tool = "kitmcp::kit_sem_run (\u5957\u4ef6\uff1alavaan)"
    ))
  }

  art <- resolve_artifact(artifact_id_or_path)
  in_path <- if (is.list(art)) art$path else NULL
  if (is.null(in_path) || !file.exists(in_path)) {
    return(kit_result(
      status = "blocked",
      blocked_reasons = "Input data file or artifact_id does not exist.",
      source_tool = "kitmcp::kit_sem_run (\u5957\u4ef6\uff1alavaan)"
    ))
  }
  if (!is_path_allowed(in_path)) {
    return(kit_result(
      status = "blocked",
      blocked_reasons = kit_outside_reason("Input path is outside the allowed workspace directory."),
      source_tool = "kitmcp::kit_sem_run (\u5957\u4ef6\uff1alavaan)"
    ))
  }
  if (!is.null(out_dir) && nzchar(out_dir) && !is_path_allowed(out_dir)) {
    return(kit_result(
      status = "blocked",
      blocked_reasons = kit_outside_reason("Output directory is outside the allowed workspace directory."),
      source_tool = "kitmcp::kit_sem_run (\u5957\u4ef6\uff1alavaan)"
    ))
  }

  parsed_models <- kit_parse_jasp_models(models, default_title = "SEM")
  if (length(parsed_models) == 0L) {
    return(kit_result(
      status = "blocked",
      blocked_reasons = "At least one SEM model (name + lavaan syntax) is required.",
      source_tool = "kitmcp::kit_sem_run (\u5957\u4ef6\uff1alavaan)"
    ))
  }

  ext <- tolower(tools::file_ext(in_path))
  dat <- if (ext == "sav") {
    as.data.frame(haven::zap_labels(haven::read_sav(in_path)), stringsAsFactors = FALSE)
  } else if (ext == "csv") {
    kit_read_csv_safe(in_path)
  } else {
    return(kit_result(
      status = "blocked",
      blocked_reasons = sprintf("Unsupported input format '.%s'; use .csv or .sav.", ext),
      source_tool = "kitmcp::kit_sem_run (\u5957\u4ef6\uff1alavaan)"
    ))
  }

  gate <- check_min_cell_size(nrow(dat), min_n = 10L)
  if (!is.null(gate)) return(gate)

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
  est <- toupper(trimws(as.character(estimator)[1L]))
  miss_opt <- tolower(trimws(as.character(missing)[1L]))
  if (identical(miss_opt, "ml")) miss_opt <- "fiml"

  fit_rows <- list()
  key_rows <- list()
  load_rows <- list()
  full_rows <- list()
  warns <- character(0)

  if (n_recoded > 0L) {
    warns <- c(warns, sprintf("Recoded %d KIT missing-code cell(s) (7777/8888/9995/9996/9999) to NA before estimation.", n_recoded))
  }

  pick_fm <- function(fm, scaled_nm, base_nm) {
    if (scaled_nm %in% names(fm) && is.finite(fm[[scaled_nm]])) return(as.numeric(fm[[scaled_nm]]))
    if (base_nm %in% names(fm) && is.finite(fm[[base_nm]])) return(as.numeric(fm[[base_nm]]))
    NA_real_
  }

  for (i in seq_along(parsed_models)) {
    m <- parsed_models[[i]]
    chk <- kit_jasp_extract_vars(m$syntax, cols)
    if (!isTRUE(chk$ok)) {
      return(kit_result(
        status = "blocked",
        blocked_reasons = sprintf("Model '%s' failed validation: %s", m$name, chk$error),
        source_tool = "kitmcp::kit_sem_run (\u5957\u4ef6\uff1alavaan)"
      ))
    }

    lav_warns <- character(0)
    fit <- withCallingHandlers(
      tryCatch(
        lavaan::sem(m$syntax, data = dat, estimator = est, missing = miss_opt, meanstructure = TRUE),
        error = function(e) e
      ),
      warning = function(w) {
        lav_warns <<- c(lav_warns, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )

    if (inherits(fit, "error")) {
      warns <- c(warns, sprintf("[%s] lavaan estimation error: %s", m$name, conditionMessage(fit)))
      fit_rows[[length(fit_rows) + 1L]] <- data.frame(
        model = m$name, converged = FALSE, n = nrow(dat),
        chisq = NA_real_, df = NA_real_, p = NA_real_,
        cfi = NA_real_, tli = NA_real_, rmsea = NA_real_, rmsea_ci = "-", srmr = NA_real_,
        aic = NA_real_, bic = NA_real_, stringsAsFactors = FALSE
      )
      next
    }

    conv <- isTRUE(tryCatch(lavaan::lavInspect(fit, "converged"), error = function(e) FALSE))
    if (!conv) warns <- c(warns, sprintf("[%s] Model did NOT converge.", m$name))
    if (length(lav_warns) > 0L) {
      warns <- c(warns, sprintf("[%s] lavaan warning: %s", m$name, paste(unique(lav_warns), collapse = "; ")))
    }

    n_used <- tryCatch(as.integer(lavaan::lavInspect(fit, "nobs")), error = function(e) nrow(dat))
    fm <- tryCatch(
      lavaan::fitMeasures(fit, c("chisq.scaled", "chisq", "df.scaled", "df", "pvalue.scaled", "pvalue",
                                 "cfi.scaled", "cfi", "tli.scaled", "tli",
                                 "rmsea.scaled", "rmsea",
                                 "rmsea.ci.lower.scaled", "rmsea.ci.lower",
                                 "rmsea.ci.upper.scaled", "rmsea.ci.upper",
                                 "srmr", "aic", "bic")),
      error = function(e) numeric(0)
    )

    r_lo <- pick_fm(fm, "rmsea.ci.lower.scaled", "rmsea.ci.lower")
    r_hi <- pick_fm(fm, "rmsea.ci.upper.scaled", "rmsea.ci.upper")
    rmsea_ci_str <- if (is.finite(r_lo) && is.finite(r_hi)) sprintf("%.3f-%.3f", r_lo, r_hi) else "-"

    fit_rows[[length(fit_rows) + 1L]] <- data.frame(
      model = m$name,
      converged = conv,
      n = as.character(n_used),
      chisq = round(pick_fm(fm, "chisq.scaled", "chisq"), 3),
      df = round(pick_fm(fm, "df.scaled", "df"), 1),
      p = round(pick_fm(fm, "pvalue.scaled", "pvalue"), 3),
      cfi = round(pick_fm(fm, "cfi.scaled", "cfi"), 3),
      tli = round(pick_fm(fm, "tli.scaled", "tli"), 3),
      rmsea = round(pick_fm(fm, "rmsea.scaled", "rmsea"), 3),
      rmsea_ci = rmsea_ci_str,
      srmr = round(pick_fm(fm, "srmr", "srmr"), 3),
      aic = round(pick_fm(fm, "aic", "aic"), 1),
      bic = round(pick_fm(fm, "bic", "bic"), 1),
      stringsAsFactors = FALSE
    )

    pe <- tryCatch(
      as.data.frame(lavaan::parameterEstimates(fit, standardized = TRUE), stringsAsFactors = FALSE),
      error = function(e) NULL
    )
    if (is.null(pe) || nrow(pe) == 0L) next

    pe$model <- m$name
    full_rows[[length(full_rows) + 1L]] <- pe

    # Identify latent variables & anomaly diagnostics (Heywood cases, weak/out-of-bounds loadings)
    latents <- unique(pe$lhs[pe$op == "=~"])
    is_free <- is.finite(pe$se) & pe$se > 0

    neg_var <- pe[pe$op == "~~" & pe$lhs == pe$rhs & is.finite(pe$est) & pe$est < 0, , drop = FALSE]
    if (nrow(neg_var) > 0L) {
      warns <- c(warns, sprintf("[%s] Heywood case (negative variance): %s.",
                                m$name, paste(sprintf("%s=%.3f", neg_var$lhs, neg_var$est), collapse = ", ")))
    }

    ld_df <- pe[pe$op == "=~", , drop = FALSE]
    growth_factors <- character(0)
    if (nrow(ld_df) > 0L) {
      ld_free <- is_free[pe$op == "=~"]
      # Detect growth / LBM basis factors (e.g. s =~ 0*y1 + y2 + y3 + 1*y4, or i =~ 1*y1 + 1*y2 + ...)
      # These have >= 2 fixed loadings (or a fixed 0 loading) and should not trigger low-loading CFA warnings;
      # any free loadings on them (LBM basis weights) are promoted directly into Key Parameters.
      for (fac in unique(ld_df$lhs)) {
        idx_f <- which(ld_df$lhs == fac)
        n_fixed <- sum(!ld_free[idx_f])
        has_zero_fixed <- any(!ld_free[idx_f] & is.finite(ld_df$est[idx_f]) & abs(ld_df$est[idx_f]) < 1e-8)
        if (n_fixed >= 2L || has_zero_fixed) {
          growth_factors <- c(growth_factors, fac)
        }
      }

      meas_mask <- !(ld_df$lhs %in% growth_factors)
      weak_ld <- ld_df[meas_mask & ld_free & is.finite(ld_df$std.all) & abs(ld_df$std.all) < 0.40, , drop = FALSE]
      if (nrow(weak_ld) > 0L) {
        warns <- c(warns, sprintf("[%s] Low standardized loading (< 0.40): %s.",
                                  m$name, paste(sprintf("%s=~%s (%.2f)", weak_ld$lhs, weak_ld$rhs, weak_ld$std.all), collapse = ", ")))
      }
      oob_ld <- ld_df[meas_mask & is.finite(ld_df$std.all) & abs(ld_df$std.all) > 1.0, , drop = FALSE]
      if (nrow(oob_ld) > 0L) {
        warns <- c(warns, sprintf("[%s] Out-of-bounds standardized loading (|std.all| > 1): %s.",
                                  m$name, paste(sprintf("%s=~%s (%.2f)", oob_ld$lhs, oob_ld$rhs, oob_ld$std.all), collapse = ", ")))
      }

      if (include_loadings == "summary") {
        meas_factors <- setdiff(unique(ld_df$lhs), growth_factors)
        for (fac in meas_factors) {
          sub_l <- ld_df[ld_df$lhs == fac, , drop = FALSE]
          vals <- sub_l$std.all[is.finite(sub_l$std.all)]
          load_rows[[length(load_rows) + 1L]] <- data.frame(
            model = m$name,
            factor = fac,
            n_items = as.character(nrow(sub_l)),
            std_min = if (length(vals) > 0L) round(min(vals), 3) else NA_real_,
            std_max = if (length(vals) > 0L) round(max(vals), 3) else NA_real_,
            n_lt_040 = as.character(sum(abs(vals) < 0.40)),
            stringsAsFactors = FALSE
          )
        }
      } else {
        load_rows[[length(load_rows) + 1L]] <- data.frame(
          model = m$name,
          path = paste(ld_df$lhs, "=~", ld_df$rhs),
          est = round(ld_df$est, 3),
          se = round(ld_df$se, 3),
          p = round(ld_df$pvalue, 3),
          std_all = round(ld_df$std.all, 3),
          stringsAsFactors = FALSE
        )
      }
    }

    # Filter ONLY high-signal key parameters (drops observed item intercepts & normal item residuals;
    # promotes free LBM/growth basis loadings so growth shape parameters are never lost)
    keep <- (pe$op == "~") |
      (pe$op == ":=") |
      (pe$op == "=~" & pe$lhs %in% growth_factors & is_free) |
      (pe$op == "~1" & pe$lhs %in% latents & is_free) |
      (pe$op == "~~" & pe$lhs %in% latents & pe$rhs %in% latents & is_free)
    kp <- pe[keep, , drop = FALSE]
    if (nrow(kp) > 0L) {
      key_rows[[length(key_rows) + 1L]] <- data.frame(
        model = m$name,
        param = ifelse(kp$op == "~1", paste0(kp$lhs, " (mean)"), paste(kp$lhs, kp$op, kp$rhs)),
        est = round(kp$est, 3),
        se = round(kp$se, 3),
        p = round(kp$pvalue, 3),
        std_all = round(kp$std.all, 3),
        stringsAsFactors = FALSE
      )
    }
  }

  fit_df <- if (length(fit_rows) > 0L) do.call(rbind, fit_rows) else data.frame()
  key_df <- if (length(key_rows) > 0L) do.call(rbind, key_rows) else data.frame()
  load_df <- if (length(load_rows) > 0L) do.call(rbind, load_rows) else data.frame()
  full_df <- if (length(full_rows) > 0L) {
    all_cols <- unique(unlist(lapply(full_rows, names)))
    aligned <- lapply(full_rows, function(df_i) {
      miss_c <- setdiff(all_cols, names(df_i))
      for (mc in miss_c) df_i[[mc]] <- NA
      df_i[, all_cols, drop = FALSE]
    })
    do.call(rbind, aligned)
  } else {
    data.frame()
  }

  fit_md <- format_md_table(fit_df, digits = 3L)
  key_md <- format_md_table(key_df, digits = 3L)
  load_md <- format_md_table(load_df, digits = 3L)

  sections <- c("### Fit Indices", fit_md)
  if (nzchar(key_md)) sections <- c(sections, "", "### Key Parameters (Regressions, Latent Means & Latent (Co)Variances)", key_md)
  if (nzchar(load_md)) {
    lbl <- if (include_loadings == "summary") "### Factor Loadings Summary (std.all range)" else "### Factor Loadings"
    sections <- c(sections, "", lbl, load_md)
  }
  combined_md <- paste(sections, collapse = "\n")

  full_csv_path <- NULL
  full_aid <- NULL
  if (isTRUE(save_full_csv) && nrow(full_df) > 0L) {
    dest_dir <- kit_artifact_dir(out_dir)
    full_csv_path <- next_artifact_path(dest_dir, "sem_full_params", "csv")
    utils::write.csv(full_df, full_csv_path, row.names = FALSE)
    full_aid <- register_artifact(full_csv_path, kind = "sem_params", meta = list(n_models = nrow(fit_df)))
  }

  r_code <- sprintf(
    'kitmcp::kit_sem_run(%s, models = list(%s), estimator = "%s", missing = "%s", include_loadings = "%s")',
    deparse(artifact_id_or_path),
    paste(vapply(parsed_models, function(m) sprintf('list(name = %s, syntax = "...")', deparse(m$name)), character(1)), collapse = ", "),
    est, miss_opt, include_loadings
  )

  st <- if (any(!fit_df$converged, na.rm = TRUE)) "warning" else if (length(warns) > 0L) "warning" else "ok"

  kit_result(
    status = st,
    data = list(
      n_models = as.integer(nrow(fit_df)),
      n_rows = as.integer(nrow(dat)),
      n_key_params = as.integer(nrow(key_df)),
      n_full_params = as.integer(nrow(full_df)),
      n_omitted_nuisance_params = as.integer(max(0L, nrow(full_df) - nrow(key_df))),
      full_params_artifact_id = full_aid,
      full_params_csv = full_csv_path,
      summary_table_md = combined_md
    ),
    warnings = unique(warns),
    reproducible_r_code = r_code,
    source_tool = "kitmcp::kit_sem_run (\u5957\u4ef6\uff1alavaan)"
  )
}
