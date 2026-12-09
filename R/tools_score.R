# Pure kits-engine scoring tool: kit_score_wle (NO Shiny/kitsUI dependency!)
# Uses kits::kits_item(), kits::kits_subj(), and summary(item, data = Xw, type = "reliability")

kit_score_wle <- function(artifact_id_or_path,
                          id_col = "id",
                          wave_col = "wave",
                          items,
                          dataset_source = "auto",
                          already_reverse_coded = FALSE,
                          ceiling_warn = 0.05,
                          ceiling_crit = 0.15,
                          floor_warn = 0.05,
                          floor_crit = 0.15,
                          out_dir = NULL) {
  ref <- resolve_artifact(artifact_id_or_path)
  if (is.null(ref) || !file.exists(ref$path)) {
    return(kit_result(status = "blocked", blocked_reasons = "Input file or artifact_id not found (\u627e\u4e0d\u5230\u8f38\u5165\u6a94\u6848\u6216 artifact_id).", source_tool = "kitmcp::kit_score_wle"))
  }
  if (!is_path_allowed(ref$path) || (!is.null(out_dir) && nzchar(out_dir) && !is_path_allowed(out_dir))) {
    return(kit_result(status = "blocked", blocked_reasons = "Path is outside the allowed workspace directory (\u8def\u5f91\u8d85\u51fa\u5de5\u4f5c\u5340\u5141\u8a31\u7bc4\u570d).", source_tool = "kitmcp::kit_score_wle"))
  }

  val <- kit_validate_item_selection(
    items,
    dataset_source = dataset_source,
    already_reverse_coded = isTRUE(already_reverse_coded)
  )
  if (val$status == "blocked") {
    return(val)
  }
  warns <- as.character(val$warnings)

  dest_dir <- kit_artifact_dir(out_dir)
  wle_wide_path <- next_artifact_path(dest_dir, "kit_wle_wide", "csv")
  agg_plot_path <- next_artifact_path(dest_dir, "kit_wle_agg", "rds")

  tryCatch({
    res <- callr::r(
      function(src_path, id_c, wave_c, it_cols, dst_wide, dst_agg, lib_paths) {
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

        missing_cols <- setdiff(c(id_c, wave_c, it_cols), names(d))
        if (length(missing_cols) > 0L) {
          return(list(blocked = TRUE, reason = paste("Missing required columns:", paste(missing_cols, collapse = ", "))))
        }

        clean <- data.frame(
          id = as.character(d[[id_c]]),
          wave = as.character(d[[wave_c]]),
          stringsAsFactors = FALSE
        )
        if (length(unique(clean$id)) < 10L) {
          return(list(blocked = TRUE, reason = sprintf("Cell size n = %d is below minimum privacy threshold (10).", length(unique(clean$id)))))
        }
        if (anyDuplicated(paste0(clean$id, "||", clean$wave)) > 0L) {
          return(list(blocked = TRUE, reason = "Duplicate (id, wave) rows detected. Resolve duplicate records with kit_join_prepare before scoring (\u5075\u6e2c\u5230\u91cd\u8907\u7684 id + wave \u5217\uff0c\u8acb\u5148\u6e05\u7406\u91cd\u8907\u500b\u6848\u518d\u8a08\u5206)."))
        }

        kit_codes <- c(7777, 8888, 9995, 9996, 9999)
        const_items <- character(0)
        for (it in it_cols) {
          v <- suppressWarnings(as.numeric(d[[it]]))
          v[v %in% kit_codes] <- NA_real_
          u <- unique(v[!is.na(v)])
          if (length(u) < 2L) const_items <- c(const_items, it)
          clean[[it]] <- v
        }

        if (length(const_items) > 0L) {
          return(list(
            blocked = TRUE,
            reason = sprintf("Degenerate / constant item(s) with < 2 observed categories: %s", paste(const_items, collapse = ", "))
          ))
        }

        # Order waves naturally: support M3..M144, 3M..144M, 小1..小6 (78..138m), 國1..國3 (150..174m)
        waves <- unique(clean$wave)
        wave_rank <- function(wv) {
          vapply(wv, function(w) {
            wl <- tolower(trimws(w))
            if (grepl("\u570b[1-3]", w)) {
              g <- suppressWarnings(as.numeric(sub(".*\u570b([1-3]).*", "\\1", w)))
              return(144 + g * 12)
            }
            if (grepl("\u5c0f[1-6]", w)) {
              g <- suppressWarnings(as.numeric(sub(".*\u5c0f([1-6]).*", "\\1", w)))
              return(72 + g * 12)
            }
            m <- regmatches(wl, regexec("([0-9]+(\\.[0-9]+)?)", wl))[[1L]]
            if (length(m) >= 2L) suppressWarnings(as.numeric(m[2L])) else NA_real_
          }, numeric(1L))
        }
        w_num <- wave_rank(waves)
        if (!any(is.na(w_num)) && length(unique(w_num)) == length(waves)) {
          waves <- waves[order(w_num)]
        }
        nw <- length(waves)

        # Order-independent BFS wave connectivity check
        if (nw > 1L) {
          active_by_wave <- lapply(waves, function(w) {
            sub <- clean[clean$wave == w, it_cols, drop = FALSE]
            it_cols[vapply(sub, function(x) length(unique(x[!is.na(x)])) >= 2L, logical(1))]
          })
          adj <- matrix(FALSE, nw, nw)
          for (i in seq_len(nw)) {
            for (j in seq_len(nw)) {
              if (i != j && length(intersect(active_by_wave[[i]], active_by_wave[[j]])) > 0L) {
                adj[i, j] <- TRUE
              }
            }
          }
          visited <- rep(FALSE, nw)
          queue <- 1L
          visited[1L] <- TRUE
          while (length(queue) > 0L) {
            cur <- queue[1L]
            queue <- queue[-1L]
            nbrs <- which(adj[cur, ] & !visited)
            if (length(nbrs) > 0L) {
              visited[nbrs] <- TRUE
              queue <- c(queue, nbrs)
            }
          }
          if (!all(visited)) {
            return(list(blocked = TRUE, reason = "Disconnected multi-wave design: waves do not form a single connected anchor graph (\u8de8\u6ce2\u6b21\u7f3a\u4e4f\u5171\u540c\u9328\u984c\uff0c\u7121\u6cd5\u653e\u5728\u540c\u4e00\u91cf\u5c3a\u4e0a\uff1b\u8acb\u78ba\u8a8d\u5404\u6ce2\u6709\u91cd\u758a\u984c\u6216\u6539\u9010\u6ce2\u8a08\u5206)."))
          }
        }

        # Shift item responses to 0-based per item (matching kitsUI simple mode)
        X <- as.matrix(clean[, it_cols, drop = FALSE])
        for (j in seq_len(ncol(X))) {
          col_min <- suppressWarnings(min(X[, j], na.rm = TRUE))
          if (is.finite(col_min) && col_min != 0) {
            X[, j] <- X[, j] - col_min
          }
        }

        # Keep rows with at least 1 non-NA item
        has_any <- rowSums(!is.na(X)) > 0L
        X <- X[has_any, , drop = FALSE]
        clean <- clean[has_any, , drop = FALSE]
        visit_ids <- paste0(clean$id, "||", clean$wave)
        rownames(X) <- visit_ids

        # Pure kits calibration & scoring
        item_obj <- kits::kits_item(X, scale = "scale")
        subj_df <- as.data.frame(kits::kits_subj(X, item_obj))
        subj_df$id <- clean$id
        subj_df$wave <- clean$wave
        subj_df$time <- match(clean$wave, waves)

        # Build wide WLE + Sum table (id, ability_t1.., ability_se_t1.., sum_t1..)
        all_ids <- unique(clean$id)
        wide_df <- data.frame(id = all_ids, stringsAsFactors = FALSE)
        for (t_idx in seq_len(nw)) {
          w_nm <- waves[t_idx]
          idx_w <- which(clean$wave == w_nm)
          Xw_act <- X[idx_w, , drop = FALSE]
          Xw_act <- Xw_act[, colSums(!is.na(Xw_act)) > 0L, drop = FALSE]
          raw_sum_w <- if (ncol(Xw_act) > 0L) rowSums(Xw_act, na.rm = FALSE) else rep(NA_real_, nrow(Xw_act))
          sub_s <- subj_df[subj_df$time == t_idx, , drop = FALSE]
          m_idx <- match(all_ids, sub_s$id)
          wide_df[[sprintf("ability_t%d", t_idx)]] <- sub_s$theta[m_idx]
          wide_df[[sprintf("ability_se_t%d", t_idx)]] <- sub_s$se[m_idx]
          wide_df[[sprintf("sum_t%d", t_idx)]] <- raw_sum_w[m_idx]
        }

        if (nrow(wide_df) < 10L) {
          return(list(blocked = TRUE, reason = sprintf("Scored sample n = %d is below minimum privacy threshold (10).", nrow(wide_df))))
        }
        utils::write.csv(wide_df, dst_wide, row.names = FALSE, fileEncoding = "UTF-8")

        # Per-wave reliability & error_var via kits::summary(item_obj, data = Xw, type = "reliability")
        rel_rows <- lapply(seq_len(nw), function(t_idx) {
          w_nm <- waves[t_idx]
          idx <- which(clean$wave == w_nm)
          Xw <- X[idx, , drop = FALSE]
          Xw <- Xw[, colSums(!is.na(Xw)) > 0L, drop = FALSE]
          s <- subj_df[idx, , drop = FALSE]

          m <- tryCatch(suppressMessages(summary(item_obj, data = Xw, type = "reliability")$reliability),
                        error = function(e) NULL)
          vw <- if (nrow(s) >= 2L) stats::var(s$theta, na.rm = TRUE) else NA_real_
          sep <- if (length(s$theta) >= 3L && isTRUE(vw > 0)) 1 - mean(s$se^2, na.rm = TRUE) / vw else NA_real_
          raw_sum_w <- if (ncol(Xw) > 0L) rowSums(Xw, na.rm = FALSE) else rep(NA_real_, nrow(Xw))
          v_sum <- if (sum(!is.na(raw_sum_w)) >= 2L) stats::var(raw_sum_w, na.rm = TRUE) else NA_real_
          om <- if (is.null(m) || is.null(m$omega)) NA_real_ else as.numeric(m$omega)
          if (!is.finite(om) && ncol(Xw) >= 3L) {
            X_cc <- Xw[stats::complete.cases(Xw), , drop = FALSE]
            if (nrow(X_cc) >= 10L) {
              om <- tryCatch({
                S <- stats::cov(X_cc)
                sds <- sqrt(diag(S))
                if (all(is.finite(sds) & sds > 0)) {
                  fa <- stats::factanal(covmat = stats::cov2cor(S), factors = 1L)
                  lam <- as.numeric(fa$loadings[, 1L]) * sds
                  psi <- as.numeric(fa$uniquenesses) * diag(S)
                  num <- sum(lam)^2
                  num / (num + sum(psi))
                } else {
                  NA_real_
                }
              }, error = function(e) NA_real_)
            }
          }
          ev_om <- if (is.finite(om) && is.finite(v_sum)) (1 - om) * v_sum else NA_real_

          data.frame(
            time = t_idx,
            wave = w_nm,
            n_items = ncol(Xw),
            n = nrow(s),
            floor = mean(s$raw == 0, na.rm = TRUE),
            ceiling = mean(s$raw == s$raw_max, na.rm = TRUE),
            alpha = if (is.null(m) || is.null(m$alpha)) NA_real_ else as.numeric(m$alpha),
            omega = om,
            var_sum = v_sum,
            error_var_omega = ev_om,
            separation = sep,
            ability_rel = if (is.null(m) || is.null(m$bechger)) NA_real_ else as.numeric(m$bechger),
            var_wle = vw,
            error_var = if (is.null(m) || is.null(m$error_var)) NA_real_ else as.numeric(m$error_var),
            mean_theta = mean(s$theta, na.rm = TRUE),
            se_mean_theta = stats::sd(s$theta, na.rm = TRUE) / sqrt(sum(!is.na(s$theta))),
            stringsAsFactors = FALSE
          )
        })
        rel_df <- do.call(rbind, rel_rows)
        if (any(rel_df$n < 10L, na.rm = TRUE)) {
          small_w <- rel_df$wave[rel_df$n < 10L]
          return(list(blocked = TRUE, reason = sprintf("Per-wave cell size below minimum privacy threshold (10) in wave(s): %s", paste(small_w, collapse = ", "))))
        }
        fit_df <- as.data.frame(item_obj$itemfit)

        # Save privacy-safe aggregate data for kit_plot (ONLY binned histogram n >= 10, item_fit, reliability; NO IDs)
        all_th <- subj_df$theta[is.finite(subj_df$theta)]
        lo_b <- if (length(all_th) > 0L) floor(min(all_th) * 2) / 2 - 0.5 else -5
        hi_b <- if (length(all_th) > 0L) ceiling(max(all_th) * 2) / 2 + 0.5 else 5
        breaks <- seq(lo_b, hi_b, by = 0.5)
        bin_rows <- lapply(seq_len(nw), function(t_idx) {
          w_nm <- waves[t_idx]
          th <- subj_df$theta[subj_df$wave == w_nm]
          th <- th[is.finite(th)]
          h <- graphics::hist(th, breaks = breaks, plot = FALSE)
          keep_b <- h$counts >= 10L
          data.frame(
            time = t_idx,
            wave = w_nm,
            mid = h$mids[keep_b],
            count = h$counts[keep_b],
            stringsAsFactors = FALSE
          )
        })
        # Save privacy-safe aggregate data + anonymized item_obj (zero participant IDs/rows) for kit_plot
        safe_item_obj <- item_obj
        if (!is.null(safe_item_obj$design)) safe_item_obj$design <- NULL
        saveRDS(list(
          reliability = rel_df,
          item_fit = fit_df,
          bins = do.call(rbind, bin_rows),
          item_obj = safe_item_obj
        ), dst_agg)

        list(
          blocked = FALSE,
          n_persons = nrow(wide_df),
          waves = as.character(rel_df$wave),
          ability_cols = grep("^ability_t[0-9]+$", names(wide_df), value = TRUE),
          sum_cols = grep("^sum_t[0-9]+$", names(wide_df), value = TRUE),
          reliability = rel_df[, c("time", "wave", "n_items", "n", "floor", "ceiling", "ability_rel", "var_wle", "error_var", "omega", "var_sum", "error_var_omega")],
          item_fit = fit_df[, intersect(c("item_id", "infit", "outfit", "flag"), names(fit_df)), drop = FALSE]
        )
      },
      args = list(
        src_path = ref$path,
        id_c = id_col,
        wave_c = wave_col,
        it_cols = as.character(items),
        dst_wide = wle_wide_path,
        dst_agg = agg_plot_path,
        lib_paths = .libPaths()
      ),
      timeout = 120
    )

    if (isTRUE(res$blocked)) {
      if (file.exists(wle_wide_path)) unlink(wle_wide_path)
      if (file.exists(agg_plot_path)) unlink(agg_plot_path)
      return(kit_result(status = "blocked", blocked_reasons = res$reason, source_tool = "kitmcp::kit_score_wle"))
    }

    rel_df <- res$reliability
    flags <- list(ceiling = character(0), floor = character(0), low_rel = character(0), item_fit = character(0))

    idx_cc <- which(rel_df$ceiling > ceiling_crit)
    idx_cw <- which(rel_df$ceiling > ceiling_warn)
    if (length(idx_cc) > 0L) {
      msg <- sprintf("CRITICAL ceiling effect (> %.0f%%) in wave(s): %s", ceiling_crit * 100, paste(rel_df$wave[idx_cc], collapse = ", "))
      flags$ceiling <- c(flags$ceiling, msg)
      warns <- c(warns, msg)
    } else if (length(idx_cw) > 0L) {
      msg <- sprintf("WARNING ceiling effect (> %.0f%%) in wave(s): %s", ceiling_warn * 100, paste(rel_df$wave[idx_cw], collapse = ", "))
      flags$ceiling <- c(flags$ceiling, msg)
      warns <- c(warns, msg)
    }

    idx_fc <- which(rel_df$floor > floor_crit)
    idx_fw <- which(rel_df$floor > floor_warn)
    if (length(idx_fc) > 0L) {
      msg <- sprintf("CRITICAL floor effect (> %.0f%%) in wave(s): %s", floor_crit * 100, paste(rel_df$wave[idx_fc], collapse = ", "))
      flags$floor <- c(flags$floor, msg)
      warns <- c(warns, msg)
    } else if (length(idx_fw) > 0L) {
      msg <- sprintf("WARNING floor effect (> %.0f%%) in wave(s): %s", floor_warn * 100, paste(rel_df$wave[idx_fw], collapse = ", "))
      flags$floor <- c(flags$floor, msg)
      warns <- c(warns, msg)
    }

    idx_lr <- which(rel_df$ability_rel < 0.50)
    if (length(idx_lr) > 0L) {
      msg <- sprintf("CRITICAL low Bechger reliability (< 0.50) in wave(s): %s", paste(rel_df$wave[idx_lr], collapse = ", "))
      flags$low_rel <- c(flags$low_rel, msg)
      warns <- c(warns, msg)
    }

    if ("infit" %in% names(res$item_fit)) {
      idx_inf <- which(res$item_fit$infit > 1.3 | res$item_fit$infit < 0.7)
      if (length(idx_inf) > 0L) {
        bf <- res$item_fit[idx_inf, , drop = FALSE]
        msg <- sprintf("Item infit outside [0.7, 1.3]: %s", paste(sprintf("%s (infit=%.2f)", bf$item_id, bf$infit), collapse = ", "))
        flags$item_fit <- c(flags$item_fit, msg)
        warns <- c(warns, msg)
      }
    }
    if ("outfit" %in% names(res$item_fit)) {
      idx_out <- which(res$item_fit$outfit > 1.3 | res$item_fit$outfit < 0.7)
      if (length(idx_out) > 0L) {
        bf <- res$item_fit[idx_out, , drop = FALSE]
        msg <- sprintf("Item outfit outside [0.7, 1.3]: %s", paste(sprintf("%s (outfit=%.2f)", bf$item_id, bf$outfit), collapse = ", "))
        flags$item_fit <- c(flags$item_fit, msg)
        warns <- c(warns, msg)
      }
    }

    aid <- register_artifact(
      wle_wide_path,
      kind = "score_wle",
      meta = list(
        n_persons = res$n_persons,
        waves = res$waves,
        ability_cols = res$ability_cols,
        sum_cols = res$sum_cols,
        error_var = as.numeric(rel_df$error_var),
        ability_rel = as.numeric(rel_df$ability_rel),
        var_wle = as.numeric(rel_df$var_wle),
        omega = as.numeric(rel_df$omega),
        var_sum = as.numeric(rel_df$var_sum),
        error_var_omega = as.numeric(rel_df$error_var_omega),
        agg_plot_path = agg_plot_path
      )
    )

    items_r <- paste(vapply(items, deparse, character(1L)), collapse = ", ")
    read_expr <- if (tolower(tools::file_ext(ref$path)) == "sav") {
      sprintf("df_in <- as.data.frame(haven::read_sav(%s))", deparse(ref$path))
    } else {
      sprintf('df_in <- read.csv(%s, check.names = FALSE, fileEncoding = "UTF-8-BOM")', deparse(ref$path))
    }
    repro <- c(
      "library(kits)",
      read_expr,
      sprintf("items_vec <- c(%s)", items_r),
      "kit_codes <- c(7777, 8888, 9995, 9996, 9999)",
      "X <- as.matrix(df_in[, items_vec, drop = FALSE])",
      "X[X %in% kit_codes] <- NA_real_",
      "for (j in seq_len(ncol(X))) { m <- min(X[, j], na.rm = TRUE); if (is.finite(m) && m != 0) X[, j] <- X[, j] - m }",
      "has_any <- rowSums(!is.na(X)) > 0L",
      "X <- X[has_any, , drop = FALSE]; df_in <- df_in[has_any, , drop = FALSE]",
      'item_obj <- kits_item(X, scale = "scale")',
      "subj_df <- as.data.frame(kits_subj(X, item_obj))",
      sprintf("waves_u <- unique(as.character(df_in[[%s]]))", deparse(wave_col)),
      "rel_check <- do.call(rbind, lapply(seq_along(waves_u), function(i) {",
      sprintf("  idx <- which(as.character(df_in[[%s]]) == waves_u[i])", deparse(wave_col)),
      "  Xw <- X[idx, , drop = FALSE]; Xw <- Xw[, colSums(!is.na(Xw)) > 0, drop = FALSE]",
      '  r <- summary(item_obj, data = Xw, type = "reliability")$reliability',
      "  data.frame(time = i, wave = waves_u[i], ability_rel = r$bechger, error_var = r$error_var)",
      "}))"
    )
    append_repro_log(repro, out_dir = dest_dir)
    script_path <- write_repro_script(repro, out_dir = dest_dir, prefix = "kit_score_wle", ext = "R")
    script_uri <- encode_file_uri(script_path)
    kit_result(
      status = if (length(warns) > 0L) "warning" else "ok",
      data = list(
        score_artifact_id = aid,
        n_persons = res$n_persons,
        waves = I(res$waves),
        ability_cols = I(res$ability_cols),
        sum_cols = I(res$sum_cols),
        si_presets = list(
          wle_bechger = list(
            vars = I(res$ability_cols),
            reliability = I(as.numeric(rel_df$ability_rel)),
            error_var = I(as.numeric(rel_df$error_var))
          ),
          sum_omega = list(
            vars = I(res$sum_cols),
            reliability = I(as.numeric(rel_df$omega)),
            error_var = I(as.numeric(rel_df$error_var_omega))
          )
        ),
        reliability = rel_df,
        summary_table_md = format_md_table(rel_df[, intersect(c("wave", "n", "n_items", "ability_rel", "error_var", "omega", "error_var_omega", "floor", "ceiling"), names(rel_df)), drop = FALSE]),
        psychometric_flags = flags
      ),
      warnings = warns,
      reproducible_r_code = paste(repro, collapse = "\n"),
      source_tool = sprintf("[%s](%s) (\u5957\u4ef6\uff1akits, haven, callr)", basename(script_path), script_uri),
      disclaimer = "\u50c5\u4f9b\u7814\u7a76\u5206\u6790\u53c3\u8003\uff0c\u6975\u7aef\u5206\u6578\u3001\u5929\u82b1\u677f\u8207\u8de8\u6ce2\u6f02\u79fb\u8acb\u4f9d\u6e2c\u9a57\u8cc7\u8a0a\u5224\u8b80\uff1b\u53d7\u9650\u8cc7\u6599\u8acb\u7559\u672c\u6a5f\u52ff\u4e0a\u50b3\u96f2\u7aef\u3002"
    )
  }, error = function(e) {
    if (file.exists(wle_wide_path)) unlink(wle_wide_path)
    if (file.exists(agg_plot_path)) unlink(agg_plot_path)
    sanitize_error(e, code = "ERR_SCORE_WLE")
  })
}
