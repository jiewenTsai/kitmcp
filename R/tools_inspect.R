# Safe local directory inspection using callr subprocess isolation
# Per-file tryCatch + 50MB size guard (reads schema only for large files)
# NEVER returns participant IDs or raw response rows

kit_inspect_dir <- function(path,
                            max_full_read_mb = 50,
                            deep_scan = FALSE,
                            max_cols_preview = 30L) {
  path <- kit_clean_path(path)
  if (!is_path_allowed(path)) {
    return(kit_result(
      status = "blocked",
      blocked_reasons = kit_outside_reason("Target directory is outside the allowed workspace directory (\u76ee\u6a19\u8cc7\u6599\u593e\u8d85\u51fa\u5de5\u4f5c\u5340\u5141\u8a31\u7bc4\u570d)."),
      source_tool = "kitmcp::kit_inspect_dir"
    ))
  }
  if (!dir.exists(path)) {
    return(kit_result(
      status = "blocked",
      blocked_reasons = "Target directory does not exist (\u76ee\u6a19\u8cc7\u6599\u593e\u4e0d\u5b58\u5728).",
      source_tool = "kitmcp::kit_inspect_dir"
    ))
  }

  max_cols_preview <- max(10L, min(as.integer(max_cols_preview), 200L))

  tryCatch({
    res <- callr::r(
      function(target_dir, max_mb, do_deep, max_cprev, lib_paths) {
        .libPaths(lib_paths)
        if (!grepl("utf-?8", tryCatch(Sys.getlocale("LC_CTYPE"), error = function(e) ""), ignore.case = TRUE)) {
          locs <- if (.Platform$OS.type == "windows") c("Chinese (Traditional)_Taiwan.utf8", "English_United States.utf8", ".UTF-8") else c("en_US.UTF-8", "C.UTF-8", "zh_TW.UTF-8", "UTF-8")
          for (loc in locs) {
            r_loc <- suppressWarnings(tryCatch(Sys.setlocale("LC_CTYPE", loc), error = function(e) ""))
            if (nzchar(r_loc) && grepl("utf-?8", r_loc, ignore.case = TRUE)) break
          }
        }
        target_dir <- enc2utf8(target_dir)
        fs <- list.files(target_dir, pattern = "\\.(sav|csv)$", full.names = TRUE, ignore.case = TRUE)
        if (length(fs) == 0L) {
          return(list(files = list(), families = character(0), file_errors = character(0)))
        }

        missing_codes <- c(7777, 8888, 9995, 9996, 9999)
        file_errors <- character(0)

        read_csv_bom <- function(fp, nrows = -1L) {
          d <- utils::read.csv(fp, nrows = nrows, check.names = FALSE, stringsAsFactors = FALSE, fileEncoding = "UTF-8-BOM")
          if (ncol(d) > 0L) names(d)[1L] <- sub("^\ufeff", "", names(d)[1L])
          d
        }

        col_prev <- function(cols) {
          if (length(cols) <= max_cprev) {
            return(list(columns = I(cols), columns_truncated = FALSE, column_prefix_summary = NULL))
          }
          pref <- sub("[0-9_].*$", "", cols)
          pref[!nzchar(pref)] <- "(other)"
          tb <- sort(table(pref), decreasing = TRUE)
          top_tb <- utils::head(tb, 12L)
          list(
            columns = I(cols[seq_len(max_cprev)]),
            columns_truncated = TRUE,
            column_prefix_summary = paste(sprintf("%s*:%d", names(top_tb), as.integer(top_tb)), collapse = ", ")
          )
        }

        detect_family <- function(cols) {
          if (any(grepl("^language[0-9]", cols))) {
            "data3_caregiver"
          } else if (any(grepl("^lan[ABC]|^soc[ABC]", cols))) {
            "data1_parent"
          } else if (any(grepl("^a[0-9]{2}$|^b[0-9]{2}$", cols))) {
            "sim_workshop"
          } else {
            "other"
          }
        }

        info_list <- lapply(fs, function(f) {
          tryCatch({
            ext <- tolower(tools::file_ext(f))
            size_mb <- file.info(f)$size / (1024^2)
            large_file <- !is.na(size_mb) && size_mb > max_mb
            fast_sample <- !isTRUE(do_deep) && !is.na(size_mb) && size_mb > 2

            if (large_file) {
              d <- if (ext == "sav") suppressPackageStartupMessages(haven::read_sav(f, n_max = 0)) else read_csv_bom(f, nrows = 0)
              cp <- col_prev(names(d))
              return(c(list(
                file = basename(f),
                ext = ext,
                size_mb = round(size_mb, 2),
                schema_only = TRUE,
                sampled_scan = FALSE,
                dataset_family = detect_family(names(d)),
                n_rows = NA_integer_,
                n_cols = ncol(d),
                kit_missing_code_cells = NA_integer_
              ), cp))
            }

            d <- if (ext == "sav") {
              if (fast_sample) suppressPackageStartupMessages(haven::read_sav(f, n_max = 200)) else suppressPackageStartupMessages(haven::read_sav(f))
            } else {
              if (fast_sample) read_csv_bom(f, nrows = 200) else read_csv_bom(f)
            }

            cols <- names(d)
            miss_count <- 0L
            for (cn in cols) {
              v <- d[[cn]]
              if (is.numeric(v) || inherits(v, "haven_labelled")) {
                vn <- suppressWarnings(as.numeric(v))
                miss_count <- miss_count + sum(vn %in% missing_codes, na.rm = TRUE)
              }
            }

            cp <- col_prev(cols)
            c(list(
              file = basename(f),
              ext = ext,
              size_mb = round(size_mb, 2),
              schema_only = FALSE,
              sampled_scan = fast_sample,
              dataset_family = detect_family(cols),
              n_rows = if (fast_sample) NA_integer_ else nrow(d),
              n_cols = ncol(d),
              kit_missing_code_cells = as.integer(miss_count)
            ), cp)
          }, error = function(e) {
            file_errors <<- c(file_errors, basename(f))
            list(file = basename(f), readable = FALSE)
          })
        })

        fams <- unique(unlist(lapply(info_list, function(x) x$dataset_family)))
        list(files = info_list, families = fams, file_errors = file_errors)
      },
      args = list(
        target_dir = kit_clean_path(path),
        max_mb = max_full_read_mb,
        do_deep = isTRUE(deep_scan),
        max_cprev = max_cols_preview,
        lib_paths = .libPaths()
      ),
      env = kit_callr_env(),
      timeout = 45
    )

    warns <- character(0)
    if (all(c("data1_parent", "data3_caregiver") %in% res$families)) {
      warns <- c(warns, "Mixed dataset families detected (data1_parent + data3_caregiver). Do not merge data3 language01-08 with data1 child development items (\u5075\u6e2c\u5230 data1 \u8207 data3 \u6df7\u653e\uff0c\u8acb\u52ff\u5c07 data3 language01-08 \u8207 data1 \u5152\u7ae5\u8a9e\u8a00\u767c\u5c55\u984c\u6df7\u7b97).")
    }
    if (length(res$file_errors) > 0L) {
      warns <- c(warns, sprintf("Unreadable file(s) skipped: %s", paste(res$file_errors, collapse = ", ")))
    }

    tbl_df <- if (length(res$files) > 0L) {
      do.call(rbind, lapply(res$files, function(x) {
        data.frame(
          file = if (is.null(x$file)) "" else as.character(x$file),
          family = if (is.null(x$dataset_family)) "unreadable" else as.character(x$dataset_family),
          size_mb = if (is.null(x$size_mb)) NA_real_ else as.numeric(x$size_mb),
          n_rows = if (is.null(x$n_rows)) NA_integer_ else as.integer(x$n_rows),
          n_cols = if (is.null(x$n_cols)) NA_integer_ else as.integer(x$n_cols),
          missing_code_cells = if (is.null(x$kit_missing_code_cells)) NA_integer_ else as.integer(x$kit_missing_code_cells),
          stringsAsFactors = FALSE
        )
      }))
    } else {
      data.frame()
    }

    dir_uri <- encode_file_uri(path)
    kit_result(
      status = if (length(warns) > 0L) "warning" else "ok",
      data = list(
        n_files = length(res$files),
        summary_table_md = format_md_table(tbl_df),
        files = res$files
      ),
      warnings = warns,
      source_tool = sprintf("[%s](%s) (\u5957\u4ef6\uff1ahaven, callr)", basename(normalizePath(path, winslash = "/", mustWork = FALSE)), dir_uri)
    )
  }, error = function(e) {
    sanitize_error(e, code = "ERR_INSPECT_DIR")
  })
}
