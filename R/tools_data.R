# Sprint 2 Data Tools: kit_convert_file & kit_join_prepare
# Fixes: true UTF-8 BOM preservation, pre-write min cell size gate, min_valid check, NA/empty ID block, no duplicate wave col

kit_convert_file <- function(in_path,
                             out_format = c("csv", "sav"),
                             recode_missing = TRUE,
                             min_valid = NULL,
                             max_valid = NULL,
                             out_dir = NULL) {
  out_format <- match.arg(out_format)
  ref <- resolve_artifact(in_path)
  if (is.null(ref) || !file.exists(ref$path)) {
    return(kit_result(
      status = "blocked",
      blocked_reasons = "Input file or artifact_id not found.",
      source_tool = "kitmcp::kit_convert_file"
    ))
  }
  if (!is_path_allowed(ref$path) || (!is.null(out_dir) && nzchar(out_dir) && !is_path_allowed(out_dir))) {
    return(kit_result(
      status = "blocked",
      blocked_reasons = kit_outside_reason("Path is outside the allowed workspace directory."),
      source_tool = "kitmcp::kit_convert_file"
    ))
  }

  dest_dir <- kit_artifact_dir(out_dir)
  base_nm <- tools::file_path_sans_ext(basename(ref$path))
  out_path <- next_artifact_path(dest_dir, paste0(base_nm, "_clean"), out_format)

  tryCatch({
    res <- callr::r(
      function(src_path, dst_path, fmt, do_recode, min_v, max_v, lib_paths) {
        .libPaths(lib_paths)
        ext <- tolower(tools::file_ext(src_path))
        d <- if (ext == "sav") {
          suppressPackageStartupMessages(haven::read_sav(src_path))
        } else {
          tmp_d <- utils::read.csv(src_path, check.names = FALSE, stringsAsFactors = FALSE, fileEncoding = "UTF-8-BOM")
          if (ncol(tmp_d) > 0L) names(tmp_d)[1L] <- sub("^\ufeff", "", names(tmp_d)[1L])
          tmp_d
        }
        if (requireNamespace("kitDesign", quietly = TRUE) && exists("kit_fix_utf8_df", envir = asNamespace("kitDesign"), inherits = FALSE)) {
          d <- tryCatch(kitDesign::kit_fix_utf8_df(d), error = function(e) d)
        }

        if (nrow(d) < 10L) {
          return(list(blocked = TRUE, reason = sprintf("Cell size n = %d is below minimum privacy threshold (10).", nrow(d))))
        }

        kit_codes <- c(7777, 8888, 9995, 9996, 9999)
        audit <- setNames(integer(length(kit_codes)), as.character(kit_codes))
        out_of_range <- character(0)

        for (cn in names(d)) {
          if (tolower(cn) %in% c("id", "baby_id", "release_id", "wave", "age_months", "int_months")) next
          v <- d[[cn]]
          if (is.numeric(v) || inherits(v, "haven_labelled")) {
            vn <- suppressWarnings(as.numeric(v))
            if (do_recode) {
              for (kc in kit_codes) {
                hit <- !is.na(vn) & (vn == kc)
                if (any(hit)) {
                  audit[as.character(kc)] <- audit[as.character(kc)] + sum(hit)
                  vn[hit] <- NA_real_
                }
              }
            }
            if (!is.null(max_v) && any(!is.na(vn) & vn > max_v)) {
              out_of_range <- c(out_of_range, cn)
            }
            if (!is.null(min_v) && any(!is.na(vn) & vn < min_v)) {
              out_of_range <- c(out_of_range, cn)
            }
            d[[cn]] <- vn
          }
        }

        if (length(out_of_range) > 0) {
          return(list(
            blocked = TRUE,
            reason = sprintf("Out-of-range values detected in: %s", paste(unique(out_of_range), collapse = ", ")),
            out_of_range = unique(out_of_range),
            audit = as.list(audit)
          ))
        }

        if (fmt == "sav") {
          if (requireNamespace("kitDesign", quietly = TRUE) && exists("kit_sav_safe_names", envir = asNamespace("kitDesign"), inherits = FALSE)) {
            names(d) <- tryCatch(kitDesign::kit_sav_safe_names(names(d)), error = function(e) names(d))
          }
          suppressPackageStartupMessages(haven::write_sav(d, dst_path))
        } else {
          # Write UTF-8 BOM + CSV bytes on the SAME binary connection (never truncated!)
          con <- file(dst_path, open = "wb")
          on.exit(close(con), add = TRUE)
          writeBin(as.raw(c(0xef, 0xbb, 0xbf)), con)
          utils::write.table(d, file = con, sep = ",", row.names = FALSE, col.names = TRUE, qmethod = "double")
        }

        list(blocked = FALSE, n_rows = nrow(d), n_cols = ncol(d), audit = as.list(audit))
      },
      args = list(
        src_path = kit_clean_path(ref$path),
        dst_path = kit_clean_path(out_path),
        fmt = out_format,
        do_recode = isTRUE(recode_missing),
        min_v = min_valid,
        max_v = max_valid,
        lib_paths = .libPaths()
      ),
      env = kit_callr_env(),
      timeout = 60
    )

    if (isTRUE(res$blocked)) {
      if (file.exists(out_path)) unlink(out_path)
      return(kit_result(
        status = "blocked",
        data = list(residual_out_of_range_vars = I(res$out_of_range), missing_code_audit = res$audit),
        blocked_reasons = res$reason,
        source_tool = "kitmcp::kit_convert_file"
      ))
    }

    aid <- register_artifact(out_path, kind = "file", meta = list(n_rows = res$n_rows, n_cols = res$n_cols))
    repro <- if (out_format == "sav") {
      sprintf("d_conv <- haven::read_sav(%s)", deparse(out_path))
    } else {
      sprintf('d_conv <- read.csv(%s, check.names = FALSE, fileEncoding = "UTF-8-BOM")', deparse(out_path))
    }
    append_repro_log(repro, out_dir = dest_dir)
    script_path <- write_repro_script(repro, out_dir = dest_dir, prefix = "kit_convert", ext = "R")
    script_uri <- encode_file_uri(script_path)
    audit_df <- data.frame(
      missing_code = names(res$audit),
      recoded_cells = as.integer(unlist(res$audit)),
      stringsAsFactors = FALSE
    )
    kit_result(
      status = "ok",
      data = list(
        output_artifact_id = aid,
        n_rows = res$n_rows,
        n_cols = res$n_cols,
        missing_code_audit = res$audit,
        summary_table_md = format_md_table(audit_df)
      ),
      reproducible_r_code = repro,
      source_tool = sprintf("[%s](%s) (\u5957\u4ef6\uff1ahaven, callr, utils)", basename(script_path), script_uri)
    )
  }, error = function(e) {
    if (file.exists(out_path)) unlink(out_path)
    sanitize_error(e, code = "ERR_CONVERT_FILE")
  })
}

kit_join_prepare <- function(files,
                             waves,
                             id_col = "id",
                             keep_cols = NULL,
                             mode = c("wide", "long"),
                             join_type = c("full", "left"),
                             recode_missing = TRUE,
                             out_dir = NULL) {
  mode <- match.arg(mode)
  join_type <- match.arg(join_type)

  if (length(files) != length(waves) || length(files) < 2L) {
    return(kit_result(
      status = "blocked",
      blocked_reasons = "Provide at least 2 files with matching wave names (\u8acb\u81f3\u5c11\u63d0\u4f9b 2 \u500b\u6a94\u6848\u8207\u5c0d\u61c9\u7684\u6ce2\u6b21\u540d\u7a31).",
      source_tool = "kitmcp::kit_join_prepare"
    ))
  }
  if (anyDuplicated(as.character(waves)) > 0L) {
    return(kit_result(
      status = "blocked",
      blocked_reasons = sprintf("Duplicate wave names detected: %s. Each file must have a unique wave name (\u6ce2\u6b21\u540d\u7a31\u4e0d\u53ef\u91cd\u8907).", paste(unique(waves[duplicated(waves)]), collapse = ", ")),
      source_tool = "kitmcp::kit_join_prepare"
    ))
  }

  resolved_paths <- vapply(files, function(f) {
    r <- resolve_artifact(f)
    if (is.null(r)) "" else r$path
  }, character(1))

  if (any(!nzchar(resolved_paths)) || any(!file.exists(resolved_paths))) {
    return(kit_result(
      status = "blocked",
      blocked_reasons = "One or more input files or artifact_ids do not exist.",
      source_tool = "kitmcp::kit_join_prepare"
    ))
  }
  if (!all(vapply(resolved_paths, is_path_allowed, logical(1))) ||
      (!is.null(out_dir) && nzchar(out_dir) && !is_path_allowed(out_dir))) {
    return(kit_result(
      status = "blocked",
      blocked_reasons = kit_outside_reason("One or more paths are outside the allowed workspace directory."),
      source_tool = "kitmcp::kit_join_prepare"
    ))
  }

  dest_dir <- kit_artifact_dir(out_dir)
  out_path <- next_artifact_path(dest_dir, paste0("kit_joined_", mode), "csv")

  tryCatch({
    res <- callr::r(
      function(paths, w_nms, id_c, keep_c, m_mode, j_type, do_recode, dst_path, lib_paths) {
        .libPaths(lib_paths)
        kit_codes <- c(7777, 8888, 9995, 9996, 9999)
        dfs <- list()
        n_before <- setNames(integer(length(paths)), w_nms)
        dup_waves <- character(0)

        for (i in seq_along(paths)) {
          ext <- tolower(tools::file_ext(paths[i]))
          d <- if (ext == "sav") {
            suppressPackageStartupMessages(haven::read_sav(paths[i]))
          } else {
            tmp_d <- utils::read.csv(paths[i], check.names = FALSE, stringsAsFactors = FALSE, fileEncoding = "UTF-8-BOM")
            if (ncol(tmp_d) > 0L) names(tmp_d)[1L] <- sub("^\ufeff", "", names(tmp_d)[1L])
            tmp_d
          }
          if (!(id_c %in% names(d))) {
            return(list(blocked = TRUE, reason = sprintf("ID column '%s' missing in wave '%s'.", id_c, w_nms[i])))
          }
          d[[id_c]] <- as.character(d[[id_c]])
          if (any(is.na(d[[id_c]]) | !nzchar(trimws(d[[id_c]])))) {
            return(list(blocked = TRUE, reason = sprintf("Missing or empty ID values detected in wave '%s'.", w_nms[i])))
          }
          if (anyDuplicated(d[[id_c]]) > 0L) {
            dup_waves <- c(dup_waves, w_nms[i])
          }
          n_before[w_nms[i]] <- nrow(d)

          if (!is.null(keep_c)) {
            cols_use <- intersect(unique(c(id_c, keep_c)), names(d))
            d <- d[, cols_use, drop = FALSE]
          }
          if (do_recode) {
            for (cn in setdiff(names(d), id_c)) {
              if (is.numeric(d[[cn]]) || inherits(d[[cn]], "haven_labelled")) {
                vn <- suppressWarnings(as.numeric(d[[cn]]))
                vn[vn %in% kit_codes] <- NA_real_
                d[[cn]] <- vn
              }
            }
          }
          dfs[[w_nms[i]]] <- d
        }

        if (length(dup_waves) > 0L) {
          return(list(
            blocked = TRUE,
            reason = sprintf("Duplicate IDs detected in wave(s): %s. Resolve duplicates before joining.", paste(dup_waves, collapse = ", "))
          ))
        }

        if (m_mode == "long") {
          all_cols <- unique(setdiff(unlist(lapply(dfs, names)), "wave"))
          aligned <- lapply(seq_along(dfs), function(i) {
            d <- dfs[[i]]
            d[["wave"]] <- NULL
            for (mc in setdiff(all_cols, names(d))) d[[mc]] <- NA
            d <- d[, all_cols, drop = FALSE]
            d[["wave"]] <- w_nms[i]
            d
          })
          out_df <- do.call(rbind, aligned)
          rest <- setdiff(names(out_df), c(id_c, "wave"))
          out_df <- out_df[, c(id_c, "wave", rest), drop = FALSE]
          n_unique <- length(unique(out_df[[id_c]]))
        } else {
          suffixed <- lapply(seq_along(dfs), function(i) {
            d <- dfs[[i]]
            nms <- names(d)
            non_id <- nms != id_c
            names(d)[non_id] <- paste0(nms[non_id], "_", w_nms[i])
            d
          })
          all_x <- TRUE
          all_y <- (j_type == "full")
          out_df <- Reduce(function(a, b) merge(a, b, by = id_c, all.x = all_x, all.y = all_y), suffixed)
          n_unique <- nrow(out_df)
        }

        # Privacy gate BEFORE writing to disk
        if (n_unique < 10L) {
          return(list(blocked = TRUE, reason = sprintf("Cell size n = %d is below minimum privacy threshold (10).", n_unique)))
        }

        utils::write.csv(out_df, dst_path, row.names = FALSE, fileEncoding = "UTF-8")
        list(
          blocked = FALSE,
          n_rows_out = nrow(out_df),
          n_cols_out = ncol(out_df),
          n_unique_ids = n_unique,
          n_before_by_wave = as.list(n_before),
          columns = names(out_df)
        )
      },
      args = list(
        paths = vapply(unname(resolved_paths), kit_clean_path, character(1)),
        w_nms = as.character(waves),
        id_c = id_col,
        keep_c = keep_cols,
        m_mode = mode,
        j_type = join_type,
        do_recode = isTRUE(recode_missing),
        dst_path = kit_clean_path(out_path),
        lib_paths = .libPaths()
      ),
      env = kit_callr_env(),
      timeout = 90
    )

    if (isTRUE(res$blocked)) {
      if (file.exists(out_path)) unlink(out_path)
      return(kit_result(
        status = "blocked",
        blocked_reasons = res$reason,
        source_tool = "kitmcp::kit_join_prepare"
      ))
    }

    aid <- register_artifact(out_path, kind = paste0("join_", mode), meta = list(
      mode = mode,
      join_type = if (mode == "wide") join_type else NA_character_,
      n_rows = res$n_rows_out,
      n_unique_ids = res$n_unique_ids,
      columns = res$columns
    ))

    repro <- sprintf('d_join_%s <- read.csv(%s, check.names = FALSE, fileEncoding = "UTF-8-BOM")', mode, deparse(out_path))
    append_repro_log(repro, out_dir = dest_dir)
    script_path <- write_repro_script(repro, out_dir = dest_dir, prefix = paste0("kit_join_", mode), ext = "R")
    script_uri <- encode_file_uri(script_path)
    cp <- summarize_columns_preview(res$columns, max_preview = 40L)
    join_tbl <- data.frame(
      wave = names(res$n_before_by_wave),
      n_before = as.integer(unlist(res$n_before_by_wave)),
      stringsAsFactors = FALSE
    )
    kit_result(
      status = "ok",
      data = list(
        output_artifact_id = aid,
        mode = mode,
        join_type = if (mode == "wide") join_type else NULL,
        n_rows_out = res$n_rows_out,
        n_cols_out = res$n_cols_out,
        n_unique_ids = res$n_unique_ids,
        n_before_by_wave = res$n_before_by_wave,
        duplicate_key_check = "passed",
        summary_table_md = format_md_table(join_tbl),
        columns = cp$columns,
        columns_truncated = cp$columns_truncated,
        column_prefix_summary = cp$column_prefix_summary
      ),
      reproducible_r_code = repro,
      source_tool = sprintf("[%s](%s) (\u5957\u4ef6\uff1ahaven, callr, utils)", basename(script_path), script_uri)
    )
  }, error = function(e) {
    if (file.exists(out_path)) unlink(out_path)
    sanitize_error(e, code = "ERR_JOIN_PREPARE")
  })
}
