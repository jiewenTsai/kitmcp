# Psychometrically guardrailed lavaan / JASP SEM syntax generator
# Supports authoritative binding via score_artifact_id (prevents LLM from guessing error_var)

kit_sem_syntax <- function(model = c("lgm", "lbm", "riclpm"),
                           vars_x = NULL,
                           vars_y = NULL,
                           error_vars_x = NULL,
                           error_vars_y = NULL,
                           rel_x = NULL,
                           rel_y = NULL,
                           si = TRUE,
                           score_artifact_id_x = NULL,
                           score_artifact_id_y = NULL,
                           suffix_x = "",
                           suffix_y = "",
                           out_dir = NULL) {
  model <- match.arg(model)
  if (!is.null(out_dir) && nzchar(out_dir) && !is_path_allowed(out_dir)) {
    return(kit_result(status = "blocked", blocked_reasons = "out_dir is outside the allowed workspace directory (\u8f38\u51fa\u8cc7\u6599\u593e\u8d85\u51fa\u5de5\u4f5c\u5340\u5141\u8a31\u7bc4\u570d).", source_tool = "kitmcp::kit_sem_syntax"))
  }

  warns <- character(0)

  if (!is.null(score_artifact_id_x) && nzchar(score_artifact_id_x)) {
    ax <- resolve_artifact(score_artifact_id_x)
    if (is.null(ax) || is.null(ax$meta$error_var)) {
      return(kit_result(status = "blocked", blocked_reasons = "Invalid score_artifact_id_x (not a valid score_wle artifact).", source_tool = "kitmcp::kit_sem_syntax"))
    }
    if (is.null(vars_x)) {
      vars_x <- paste0(ax$meta$ability_cols, suffix_x)
    } else if (length(vars_x) != length(ax$meta$ability_cols)) {
      return(kit_result(
        status = "blocked",
        blocked_reasons = sprintf("Wave count mismatch: vars_x has length %d, but score_artifact_id_x has %d waves.", length(vars_x), length(ax$meta$ability_cols)),
        source_tool = "kitmcp::kit_sem_syntax"
      ))
    }
    error_vars_x <- ax$meta$error_var
    rel_x <- ax$meta$ability_rel
    if (!is.null(ax$meta$var_wle) && any(error_vars_x >= ax$meta$var_wle, na.rm = TRUE)) {
      warns <- c(warns, "One or more error_var >= var_wle in score_artifact_id_x; SI correction may produce negative residual variance.")
    }
  }

  if (!is.null(score_artifact_id_y) && nzchar(score_artifact_id_y)) {
    ay <- resolve_artifact(score_artifact_id_y)
    if (is.null(ay) || is.null(ay$meta$error_var)) {
      return(kit_result(status = "blocked", blocked_reasons = "Invalid score_artifact_id_y (not a valid score_wle artifact).", source_tool = "kitmcp::kit_sem_syntax"))
    }
    if (is.null(vars_y)) {
      vars_y <- paste0(ay$meta$ability_cols, suffix_y)
    } else if (length(vars_y) != length(ay$meta$ability_cols)) {
      return(kit_result(
        status = "blocked",
        blocked_reasons = sprintf("Wave count mismatch: vars_y has length %d, but score_artifact_id_y has %d waves.", length(vars_y), length(ay$meta$ability_cols)),
        source_tool = "kitmcp::kit_sem_syntax"
      ))
    }
    error_vars_y <- ay$meta$error_var
    rel_y <- ay$meta$ability_rel
    if (!is.null(ay$meta$var_wle) && any(error_vars_y >= ay$meta$var_wle, na.rm = TRUE)) {
      warns <- c(warns, "One or more error_var >= var_wle in score_artifact_id_y; SI correction may produce negative residual variance.")
    }
  }

  k <- length(vars_x)

  if (k < 3L) {
    return(kit_result(
      status = "blocked",
      blocked_reasons = "At least 3 waves are required for LGM/LBM/RI-CLPM.",
      source_tool = "kitmcp::kit_sem_syntax"
    ))
  }
  if (!is.null(rel_x)) {
    if (any(rel_x <= 0, na.rm = TRUE)) {
      return(kit_result(
        status = "blocked",
        blocked_reasons = "Reliability <= 0 detected for X; SI correction would cause Heywood case (\u4fe1\u5ea6 <= 0 \u82e5\u5f37\u5236 SI \u6821\u6b63\u6703\u7522\u751f\u8ca0\u8aa4\u5dee\u8b8a\u7570\u6578 Heywood case\uff0c\u5df2\u81ea\u52d5\u963b\u64cb).",
        source_tool = "kitmcp::kit_sem_syntax"
      ))
    }
    if (any(rel_x < 0.50, na.rm = TRUE)) {
      warns <- c(warns, "Low reliability (< 0.50) detected in X; interpret SI-corrected estimates cautiously.")
    }
  }
  if (!is.null(rel_y)) {
    if (any(rel_y <= 0, na.rm = TRUE)) {
      return(kit_result(
        status = "blocked",
        blocked_reasons = "Reliability <= 0 detected for Y; SI correction would cause Heywood case.",
        source_tool = "kitmcp::kit_sem_syntax"
      ))
    }
    if (any(rel_y < 0.50, na.rm = TRUE)) {
      warns <- c(warns, "Low reliability (< 0.50) detected in Y; interpret SI-corrected estimates cautiously.")
    }
  }

  if (si) {
    if (is.null(error_vars_x) || length(error_vars_x) != k || any(!is.finite(error_vars_x) | error_vars_x < 0)) {
      return(kit_result(
        status = "blocked",
        blocked_reasons = "Valid finite non-negative error_vars_x matching length(vars_x) is required when si = TRUE.",
        source_tool = "kitmcp::kit_sem_syntax"
      ))
    }
    if (is.null(score_artifact_id_x) && is.null(rel_x)) {
      warns <- c(warns, "Manual error_vars_x supplied without score_artifact_id_x or rel_x; verify error_var < Var(WLE) on the exact analysis sample.")
    }
  }

  if (model %in% c("lgm", "lbm")) {
    s_load <- if (model == "lgm") as.character(seq_len(k) - 1L) else c("0", rep("NA", k - 2L), "1")

    if (si) {
      lat <- paste0("F", seq_len(k))
      s_term <- ifelse(s_load == "NA", lat, paste0(s_load, "*", lat))
      lines <- c(
        paste0(lat, " =~ 1*", vars_x),
        paste0(vars_x, " ~~ ", sprintf("%.6f", error_vars_x), "*", vars_x),
        paste0(vars_x, " ~ 0*1"),
        paste0(lat, " ~ 0*1"),
        paste0("i =~ ", paste0("1*", lat, collapse = " + ")),
        paste0("s =~ ", paste(s_term, collapse = " + ")),
        "i ~ 1",
        "s ~ 1",
        "i ~~ i",
        "s ~~ s",
        "i ~~ s"
      )
    } else {
      s_term <- ifelse(s_load == "NA", vars_x, paste0(s_load, "*", vars_x))
      lines <- c(
        paste0("i =~ ", paste0("1*", vars_x, collapse = " + ")),
        paste0("s =~ ", paste(s_term, collapse = " + ")),
        paste0(vars_x, " ~ 0*1"),
        "i ~ 1",
        "s ~ 1",
        "i ~~ i",
        "s ~~ s",
        "i ~~ s"
      )
    }

    syn <- paste(lines, collapse = "\n")
    lav_path <- write_repro_script(syn, out_dir = out_dir, prefix = paste0("kit_sem_", model), ext = "lav")
    lav_uri <- encode_file_uri(lav_path)
    return(kit_result(
      status = if (length(warns) > 0) "warning" else "ok",
      data = list(model = model, si = si, lavaan_syntax = syn, syntax_path = lav_path),
      warnings = warns,
      source_tool = sprintf("[%s](%s) (\u5957\u4ef6\uff1alavaan \u8a9e\u6cd5; model=%s, si=%s)", basename(lav_path), lav_uri, model, as.character(si)),
      disclaimer = "\u4f7f\u7528\u532f\u7e3d\u5206\u6578\u9032 SEM \u5efa\u8b70\u642d\u914d SI \u6821\u6b63\uff1b\u8acb\u4f9d\u5be6\u969b\u6536\u6582\u8207\u9069\u914d\u6307\u6a19\u5224\u8b80\uff0c\u4e0d\u4ee3\u8868\u56e0\u679c\u63a8\u8ad6\u3002"
    ))
  }

  # RI-CLPM
  if (is.null(vars_y) || length(vars_y) != k) {
    return(kit_result(
      status = "blocked",
      blocked_reasons = "RI-CLPM requires vars_y with the same number of waves as vars_x (RI-CLPM \u9700\u8981 vars_y \u8207 vars_x \u6ce2\u6b21\u6578\u76f8\u540c).",
      source_tool = "kitmcp::kit_sem_syntax"
    ))
  }
  if (length(intersect(vars_x, vars_y)) > 0L) {
    return(kit_result(
      status = "blocked",
      blocked_reasons = sprintf("RI-CLPM vars_x and vars_y overlap (%s). Use distinct variable names or suffix_x/suffix_y (RI-CLPM \u7684 X \u8207 Y \u8b8a\u9805\u540d\u7a31\u91cd\u758a\uff0c\u8acb\u52a0\u4e0a suffix_x/suffix_y).", paste(intersect(vars_x, vars_y), collapse = ", ")),
      source_tool = "kitmcp::kit_sem_syntax"
    ))
  }
  if (si && (is.null(error_vars_y) || length(error_vars_y) != k || any(!is.finite(error_vars_y) | error_vars_y < 0))) {
    return(kit_result(
      status = "blocked",
      blocked_reasons = "Valid finite non-negative error_vars_y matching length(vars_y) is required when si = TRUE.",
      source_tool = "kitmcp::kit_sem_syntax"
    ))
  }

  if (si) {
    lx <- paste0("LX", seq_len(k))
    ly <- paste0("LY", seq_len(k))
    meas <- c(
      paste0(lx, " =~ 1*", vars_x),
      paste0(ly, " =~ 1*", vars_y),
      paste0(vars_x, " ~~ ", sprintf("%.6f", error_vars_x), "*", vars_x),
      paste0(vars_y, " ~~ ", sprintf("%.6f", error_vars_y), "*", vars_y)
    )
  } else {
    lx <- vars_x
    ly <- vars_y
    meas <- character(0)
  }

  ar_x <- sapply(2:k, function(t) sprintf("wx%d ~ wx%d + wy%d", t, t - 1L, t - 1L))
  ar_y <- sapply(2:k, function(t) sprintf("wy%d ~ wy%d + wx%d", t, t - 1L, t - 1L))
  cov_w <- sapply(seq_len(k), function(t) sprintf("wx%d ~~ wy%d", t, t))

  lines <- c(
    meas,
    paste0("RIx =~ ", paste0("1*", lx, collapse = " + ")),
    paste0("RIy =~ ", paste0("1*", ly, collapse = " + ")),
    paste0("wx", seq_len(k), " =~ 1*", lx),
    paste0("wy", seq_len(k), " =~ 1*", ly),
    paste0(lx, " ~~ 0*", lx),
    paste0(ly, " ~~ 0*", ly),
    ar_x,
    ar_y,
    cov_w,
    "RIx ~~ RIy",
    "RIx ~~ 0*wx1 + 0*wy1",
    "RIy ~~ 0*wx1 + 0*wy1"
  )

  syn <- paste(lines, collapse = "\n")
  lav_path <- write_repro_script(syn, out_dir = out_dir, prefix = "kit_sem_riclpm", ext = "lav")
  lav_uri <- encode_file_uri(lav_path)
  kit_result(
    status = if (length(warns) > 0) "warning" else "ok",
    data = list(model = "riclpm", si = si, lavaan_syntax = syn, syntax_path = lav_path),
    warnings = warns,
    source_tool = sprintf("[%s](%s) (\u5957\u4ef6\uff1alavaan \u8a9e\u6cd5; model=riclpm, si=%s)", basename(lav_path), lav_uri, as.character(si)),
    disclaimer = "\u4f7f\u7528\u532f\u7e3d\u5206\u6578\u9032 RI-CLPM \u5efa\u8b70\u642d\u914d SI \u6821\u6b63\uff1b\u8acb\u4f9d\u5be6\u969b\u6536\u6582\u8207\u9069\u914d\u6307\u6a19\u5224\u8b80\uff0c\u4e0d\u4ee3\u8868\u56e0\u679c\u63a8\u8ad6\u3002"
  )
}
