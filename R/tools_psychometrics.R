# Psychometric invariance tools backed by kits:
# kit_check_drift (cross-wave item drift via kits::kits_drift)
# kit_check_dif   (group DIF test via kits::kits_dif)

kit_check_drift <- function(artifact_id_or_path,
                            items,
                            wave_col = "wave",
                            ref_wave = NULL,
                            target_wave = NULL,
                            cut = 2,
                            min_n = 30L,
                            dataset_source = "auto",
                            already_reverse_coded = FALSE,
                            out_dir = NULL) {
  ref <- resolve_artifact(artifact_id_or_path)
  if (is.null(ref) || !file.exists(ref$path)) {
    return(kit_result(status = "blocked", blocked_reasons = "Input file or artifact_id not found (\u627e\u4e0d\u5230\u8f38\u5165\u6a94\u6848\u6216 artifact_id).", source_tool = "kitmcp::kit_check_drift"))
  }
  if (!is_path_allowed(ref$path) || (!is.null(out_dir) && nzchar(out_dir) && !is_path_allowed(out_dir))) {
    return(kit_result(status = "blocked", blocked_reasons = kit_outside_reason("Path is outside the allowed workspace directory (\u8def\u5f91\u8d85\u51fa\u5de5\u4f5c\u5340\u5141\u8a31\u7bc4\u570d)."), source_tool = "kitmcp::kit_check_drift"))
  }

  val <- kit_validate_item_selection(
    items,
    dataset_source = dataset_source,
    already_reverse_coded = isTRUE(already_reverse_coded)
  )
  if (val$status == "blocked") return(val)
  warns <- as.character(val$warnings)
  dest_dir <- kit_artifact_dir(out_dir)

  tryCatch({
    res <- callr::r(
      function(src_path, w_col, it_cols, rw, tw, cut_v, min_nv, lib_paths) {
        .libPaths(lib_paths)
        suppressPackageStartupMessages(loadNamespace("kits"))
        ext <- tolower(tools::file_ext(src_path))
        d <- if (ext == "sav") {
          suppressPackageStartupMessages(haven::read_sav(src_path))
        } else {
          tmp_d <- utils::read.csv(src_path, check.names = FALSE, stringsAsFactors = FALSE, fileEncoding = "UTF-8-BOM")
          if (ncol(tmp_d) > 0L) names(tmp_d)[1L] <- sub("^\ufeff", "", names(tmp_d)[1L])
          tmp_d
        }
        miss_c <- setdiff(c(w_col, it_cols), names(d))
        if (length(miss_c) > 0L) {
          return(list(blocked = TRUE, reason = paste("Missing required columns:", paste(miss_c, collapse = ", "))))
        }
        waves_all <- unique(as.character(d[[w_col]]))
        if (length(waves_all) < 2L) {
          return(list(blocked = TRUE, reason = "At least 2 waves are required for item drift checking (\u6f02\u79fb\u6aa2\u5b9a\u81f3\u5c11\u9700\u8981 2 \u500b\u6ce2\u6b21)."))
        }
        if (is.null(rw) || !nzchar(rw)) rw <- waves_all[1L]
        if (is.null(tw) || !nzchar(tw)) tw <- waves_all[length(waves_all)]
        if (!(rw %in% waves_all) || !(tw %in% waves_all) || identical(rw, tw)) {
          return(list(blocked = TRUE, reason = sprintf("Invalid ref_wave ('%s') or target_wave ('%s'). Available: %s", rw, tw, paste(waves_all, collapse = ", "))))
        }

        kit_codes <- c(7777, 8888, 9995, 9996, 9999)
        prep_mat <- function(sub_df) {
          M <- matrix(NA_real_, nrow = nrow(sub_df), ncol = length(it_cols))
          colnames(M) <- it_cols
          for (j in seq_along(it_cols)) {
            v <- suppressWarnings(as.numeric(sub_df[[it_cols[j]]]))
            v[v %in% kit_codes] <- NA_real_
            M[, j] <- v
          }
          M
        }
        M_all <- prep_mat(d)
        for (j in seq_len(ncol(M_all))) {
          cm <- suppressWarnings(min(M_all[, j], na.rm = TRUE))
          if (is.finite(cm) && cm != 0) M_all[, j] <- M_all[, j] - cm
        }
        idx_r <- which(as.character(d[[w_col]]) == rw)
        idx_t <- which(as.character(d[[w_col]]) == tw)
        Xr <- M_all[idx_r, , drop = FALSE]
        Xt <- M_all[idx_t, , drop = FALSE]
        Xr <- Xr[rowSums(!is.na(Xr)) > 0L, , drop = FALSE]
        Xt <- Xt[rowSums(!is.na(Xt)) > 0L, , drop = FALSE]
        if (nrow(Xr) < 10L || nrow(Xt) < 10L) {
          return(list(blocked = TRUE, reason = sprintf("Wave cell size below privacy threshold (10): ref n=%d, target n=%d.", nrow(Xr), nrow(Xt))))
        }
        shared <- it_cols[vapply(it_cols, function(cn) {
          length(unique(Xr[!is.na(Xr[, cn]), cn])) >= 2L && length(unique(Xt[!is.na(Xt[, cn]), cn])) >= 2L
        }, logical(1L))]
        if (length(shared) < 2L) {
          return(list(blocked = TRUE, reason = "Fewer than 2 shared non-constant items between ref_wave and target_wave (\u5169\u6ce2\u5171\u540c\u6709\u6548\u984c\u5c11\u65bc 2 \u984c\uff0c\u7121\u6cd5\u6aa2\u5b9a\u6f02\u79fb)."))
        }
        Xr <- Xr[, shared, drop = FALSE]
        Xt <- Xt[, shared, drop = FALSE]
        rownames(Xr) <- paste0("r_", seq_len(nrow(Xr)))
        rownames(Xt) <- paste0("t_", seq_len(nrow(Xt)))

        ref_fit <- kits::kits_item(Xr, scale = "scale")
        dr <- kits::kits_drift(Xt, ref = ref_fit, cut = cut_v, min_n = min_nv)
        tbl <- as.data.frame(dr$items)
        keep_c <- intersect(c("item_id", "max_abs_resid", "drift", "suggest_fix", "reason"), names(tbl))
        list(
          blocked = FALSE,
          ref_wave = rw,
          target_wave = tw,
          n_ref = nrow(Xr),
          n_target = nrow(Xt),
          n_shared_items = length(shared),
          intercept = as.numeric(dr$intercept),
          slope = as.numeric(dr$slope),
          items = tbl[, keep_c, drop = FALSE]
        )
      },
      args = list(
        src_path = ref$path,
        w_col = wave_col,
        it_cols = as.character(items),
        rw = ref_wave,
        tw = target_wave,
        cut_v = as.numeric(cut),
        min_nv = as.integer(min_n),
        lib_paths = .libPaths()
      ),
      env = kit_callr_env(),
      timeout = 90
    )

    if (isTRUE(res$blocked)) {
      return(kit_result(status = "blocked", blocked_reasons = res$reason, source_tool = "kitmcp::kit_check_drift"))
    }

    drifted <- res$items$item_id[isTRUE_vec(res$items$drift)]
    if (length(drifted) > 0L) {
      warns <- c(warns, sprintf(
        "Item drift detected between %s and %s: %s (\u5075\u6e2c\u5230\u8de8\u6ce2\u6f02\u79fb\u984c\uff0c\u5efa\u8b70\u5728\u7b49\u5316\u6642\u91cb\u653e\u53c3\u6578\u6216\u6aa2\u8996\u984c\u76ee\u610f\u6db5).",
        res$ref_wave, res$target_wave, paste(drifted, collapse = ", ")
      ))
    }

    repro <- c(
      "library(kits)",
      sprintf('df_in <- read.csv(%s, check.names = FALSE, fileEncoding = "UTF-8-BOM")', deparse(ref$path)),
      sprintf("items_vec <- c(%s)", paste(vapply(items, deparse, character(1L)), collapse = ", ")),
      sprintf("Xr <- as.matrix(df_in[df_in[[%s]] == %s, items_vec, drop = FALSE])", deparse(wave_col), deparse(res$ref_wave)),
      sprintf("Xt <- as.matrix(df_in[df_in[[%s]] == %s, items_vec, drop = FALSE])", deparse(wave_col), deparse(res$target_wave)),
      'ref_fit <- kits_item(Xr, scale = "scale")',
      sprintf("drift_res <- kits_drift(Xt, ref = ref_fit, cut = %s, min_n = %d)", format(cut), as.integer(min_n))
    )
    script_path <- write_repro_script(repro, out_dir = dest_dir, prefix = "kit_check_drift", ext = "R")
    script_uri <- encode_file_uri(script_path)

    kit_result(
      status = if (length(warns) > 0L) "warning" else "ok",
      data = list(
        ref_wave = res$ref_wave,
        target_wave = res$target_wave,
        n_ref = res$n_ref,
        n_target = res$n_target,
        n_shared_items = res$n_shared_items,
        n_drifted = length(drifted),
        drifted_items = I(drifted),
        intercept = res$intercept,
        slope = res$slope,
        summary_table_md = format_md_table(res$items),
        items = res$items
      ),
      warnings = warns,
      reproducible_r_code = paste(repro, collapse = "\n"),
      source_tool = sprintf("[%s](%s) (\u5957\u4ef6\uff1akits::kits_drift, haven, callr)", basename(script_path), script_uri),
      disclaimer = "\u8de8\u6ce2\u6f02\u79fb\u6aa2\u5b9a\u50c5\u4f9b\u91cf\u5c3a\u4e0d\u8b8a\u6027\u8a3a\u65b7\u53c3\u8003\uff0c\u4e0d\u542b\u4efb\u4f55\u53d7\u8a66\u8005\u500b\u8cc7\u3002"
    )
  }, error = function(e) {
    sanitize_error(e, code = "ERR_CHECK_DRIFT")
  })
}

kit_check_dif <- function(artifact_id_or_path,
                          items,
                          group_col,
                          wave_col = "wave",
                          wave = NULL,
                          dataset_source = "auto",
                          already_reverse_coded = FALSE,
                          out_dir = NULL) {
  ref <- resolve_artifact(artifact_id_or_path)
  if (is.null(ref) || !file.exists(ref$path)) {
    return(kit_result(status = "blocked", blocked_reasons = "Input file or artifact_id not found (\u627e\u4e0d\u5230\u8f38\u5165\u6a94\u6848\u6216 artifact_id).", source_tool = "kitmcp::kit_check_dif"))
  }
  if (!is_path_allowed(ref$path) || (!is.null(out_dir) && nzchar(out_dir) && !is_path_allowed(out_dir))) {
    return(kit_result(status = "blocked", blocked_reasons = kit_outside_reason("Path is outside the allowed workspace directory (\u8def\u5f91\u8d85\u51fa\u5de5\u4f5c\u5340\u5141\u8a31\u7bc4\u570d)."), source_tool = "kitmcp::kit_check_dif"))
  }

  val <- kit_validate_item_selection(
    items,
    dataset_source = dataset_source,
    already_reverse_coded = isTRUE(already_reverse_coded)
  )
  if (val$status == "blocked") return(val)
  warns <- as.character(val$warnings)
  dest_dir <- kit_artifact_dir(out_dir)

  tryCatch({
    res <- callr::r(
      function(src_path, g_col, w_col, w_val, it_cols, lib_paths) {
        .libPaths(lib_paths)
        suppressPackageStartupMessages(loadNamespace("kits"))
        ext <- tolower(tools::file_ext(src_path))
        d <- if (ext == "sav") {
          suppressPackageStartupMessages(haven::read_sav(src_path))
        } else {
          tmp_d <- utils::read.csv(src_path, check.names = FALSE, stringsAsFactors = FALSE, fileEncoding = "UTF-8-BOM")
          if (ncol(tmp_d) > 0L) names(tmp_d)[1L] <- sub("^\ufeff", "", names(tmp_d)[1L])
          tmp_d
        }
        miss_c <- setdiff(c(g_col, it_cols), names(d))
        if (length(miss_c) > 0L) {
          return(list(blocked = TRUE, reason = paste("Missing required columns:", paste(miss_c, collapse = ", "))))
        }
        if (!is.null(w_val) && nzchar(w_val) && (w_col %in% names(d))) {
          d <- d[as.character(d[[w_col]]) == as.character(w_val), , drop = FALSE]
        }
        grp <- as.character(d[[g_col]])
        valid_g <- !is.na(grp) & nzchar(trimws(grp))
        d <- d[valid_g, , drop = FALSE]
        grp <- grp[valid_g]

        tb_g <- table(grp)
        if (length(tb_g) < 2L) {
          return(list(blocked = TRUE, reason = "Group column must have at least 2 non-empty groups for DIF testing (\u5206\u7d44\u6b04\u4f4d\u81f3\u5c11\u9700\u8981 2 \u7d44)."))
        }
        if (any(tb_g < 10L)) {
          return(list(blocked = TRUE, reason = sprintf("Group cell size below minimum privacy threshold (10): %s", paste(sprintf("%s=%d", names(tb_g), as.integer(tb_g)), collapse = ", "))))
        }

        kit_codes <- c(7777, 8888, 9995, 9996, 9999)
        X <- matrix(NA_real_, nrow = nrow(d), ncol = length(it_cols))
        colnames(X) <- it_cols
        for (j in seq_along(it_cols)) {
          v <- suppressWarnings(as.numeric(d[[it_cols[j]]]))
          v[v %in% kit_codes] <- NA_real_
          cm <- suppressWarnings(min(v, na.rm = TRUE))
          if (is.finite(cm) && cm != 0) v <- v - cm
          X[, j] <- v
        }
        keep <- rowSums(!is.na(X)) > 0L
        X <- X[keep, , drop = FALSE]
        grp <- grp[keep]
        rownames(X) <- paste0("p_", seq_len(nrow(X)))
        names(grp) <- rownames(X)

        it_fit <- kits::kits_item(X, scale = "scale")
        dif_res <- kits::kits_dif(X, group = grp, item = it_fit)
        tbl <- as.data.frame(dif_res$items)
        if (all(c("dif", "se") %in% names(tbl))) {
          tbl$z <- ifelse(is.finite(tbl$se) & tbl$se > 0, tbl$dif / tbl$se, NA_real_)
          tbl$flag <- is.finite(tbl$z) & abs(tbl$z) >= 2.0
        }
        list(
          blocked = FALSE,
          group_sizes = as.list(as.integer(table(grp))),
          group_names = names(table(grp)),
          items = tbl
        )
      },
      args = list(
        src_path = ref$path,
        g_col = group_col,
        w_col = wave_col,
        w_val = wave,
        it_cols = as.character(items),
        lib_paths = .libPaths()
      ),
      env = kit_callr_env(),
      timeout = 90
    )

    if (isTRUE(res$blocked)) {
      return(kit_result(status = "blocked", blocked_reasons = res$reason, source_tool = "kitmcp::kit_check_dif"))
    }

    flagged <- if ("flag" %in% names(res$items)) res$items$item_id[isTRUE_vec(res$items$flag)] else character(0)
    if (length(flagged) > 0L) {
      warns <- c(warns, sprintf(
        "Potential DIF detected (|z| >= 2.0) in item(s): %s (\u5075\u6e2c\u5230\u6f5b\u5728\u7fa4\u7d44 DIF \u984c\uff0c\u5efa\u8b70\u9032\u4e00\u6b65\u6aa2\u8996\u8de8\u7fa4\u7d44\u7b49\u503c\u6027).",
        paste(flagged, collapse = ", ")
      ))
    }

    repro <- c(
      "library(kits)",
      sprintf('df_in <- read.csv(%s, check.names = FALSE, fileEncoding = "UTF-8-BOM")', deparse(ref$path)),
      sprintf("items_vec <- c(%s)", paste(vapply(items, deparse, character(1L)), collapse = ", ")),
      "X <- as.matrix(df_in[, items_vec, drop = FALSE]); rownames(X) <- paste0('p_', seq_len(nrow(X)))",
      sprintf("grp <- setNames(as.character(df_in[[%s]]), rownames(X))", deparse(group_col)),
      'it_fit <- kits_item(X, scale = "scale")',
      "dif_res <- kits_dif(X, group = grp, item = it_fit)"
    )
    script_path <- write_repro_script(repro, out_dir = dest_dir, prefix = "kit_check_dif", ext = "R")
    script_uri <- encode_file_uri(script_path)

    gs <- stats::setNames(res$group_sizes, res$group_names)
    kit_result(
      status = if (length(warns) > 0L) "warning" else "ok",
      data = list(
        group_col = group_col,
        group_sizes = gs,
        n_flagged = length(flagged),
        flagged_items = I(flagged),
        summary_table_md = format_md_table(res$items),
        items = res$items
      ),
      warnings = warns,
      reproducible_r_code = paste(repro, collapse = "\n"),
      source_tool = sprintf("[%s](%s) (\u5957\u4ef6\uff1akits::kits_dif, haven, callr)", basename(script_path), script_uri),
      disclaimer = "DIF \u6aa2\u5b9a\u50c5\u542b\u6bcf\u7d44 n >= 10 \u5f59\u7e3d\u7d50\u679c\uff0c\u4e0d\u542b\u53d7\u8a66\u8005\u500b\u8cc7\u3002"
    )
  }, error = function(e) {
    sanitize_error(e, code = "ERR_CHECK_DIF")
  })
}
