# Safe local directory inspection using callr subprocess isolation
# Per-file tryCatch + 50MB size guard (reads schema only for large files)
# NEVER returns participant IDs or raw response rows

kit_inspect_dir <- function(path, max_full_read_mb = 50) {
  if (!is_path_allowed(path)) {
    return(kit_result(
      status = "blocked",
      blocked_reasons = "Target directory is outside the allowed workspace directory.",
      source_tool = "kitmcp::kit_inspect_dir"
    ))
  }
  if (!dir.exists(path)) {
    return(kit_result(
      status = "blocked",
      blocked_reasons = "Target directory does not exist.",
      source_tool = "kitmcp::kit_inspect_dir"
    ))
  }

  tryCatch({
    res <- callr::r(
      function(target_dir, max_mb, lib_paths) {
        .libPaths(lib_paths)
        fs <- list.files(target_dir, pattern = "\\.(sav|csv)$", full.names = TRUE, ignore.case = TRUE)
        if (length(fs) == 0) {
          return(list(files = list(), families = character(0), file_errors = character(0)))
        }

        missing_codes <- c(7777, 8888, 9995, 9996, 9999)
        file_errors <- character(0)

        info_list <- lapply(fs, function(f) {
          tryCatch({
            ext <- tolower(tools::file_ext(f))
            size_mb <- file.info(f)$size / (1024^2)
            large_file <- !is.na(size_mb) && size_mb > max_mb

            if (large_file && ext == "sav") {
              d <- suppressPackageStartupMessages(haven::read_sav(f, n_max = 0))
              return(list(
                file = basename(f),
                ext = ext,
                size_mb = round(size_mb, 2),
                schema_only = TRUE,
                dataset_family = if (any(grepl("^language[0-9]", names(d)))) "data3_caregiver" else if (any(grepl("^lan[ABC]|^soc[ABC]", names(d)))) "data1_parent" else "other",
                n_rows = NA_integer_,
                n_cols = ncol(d),
                columns = I(names(d)),
                kit_missing_code_cells = NA_integer_
              ))
            }
            if (large_file && ext == "csv") {
              d <- utils::read.csv(f, nrows = 0, check.names = FALSE, stringsAsFactors = FALSE)
              return(list(
                file = basename(f),
                ext = ext,
                size_mb = round(size_mb, 2),
                schema_only = TRUE,
                dataset_family = if (any(grepl("^language[0-9]", names(d)))) "data3_caregiver" else if (any(grepl("^lan[ABC]|^soc[ABC]", names(d)))) "data1_parent" else "other",
                n_rows = NA_integer_,
                n_cols = ncol(d),
                columns = I(names(d)),
                kit_missing_code_cells = NA_integer_
              ))
            }

            d <- if (ext == "sav") {
              suppressPackageStartupMessages(haven::read_sav(f))
            } else {
              utils::read.csv(f, check.names = FALSE, stringsAsFactors = FALSE)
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

            fam <- if (any(grepl("^language[0-9]", cols))) {
              "data3_caregiver"
            } else if (any(grepl("^lan[ABC]|^soc[ABC]", cols))) {
              "data1_parent"
            } else if (any(grepl("^a[0-9]{2}$|^b[0-9]{2}$", cols))) {
              "sim_workshop"
            } else {
              "other"
            }

            list(
              file = basename(f),
              ext = ext,
              size_mb = round(size_mb, 2),
              schema_only = FALSE,
              dataset_family = fam,
              n_rows = nrow(d),
              n_cols = ncol(d),
              columns = I(cols),
              kit_missing_code_cells = as.integer(miss_count)
            )
          }, error = function(e) {
            file_errors <<- c(file_errors, basename(f))
            list(file = basename(f), readable = FALSE)
          })
        })

        fams <- unique(unlist(lapply(info_list, function(x) x$dataset_family)))
        list(files = info_list, families = fams, file_errors = file_errors)
      },
      args = list(target_dir = normalizePath(path, winslash = "/"), max_mb = max_full_read_mb, lib_paths = .libPaths()),
      timeout = 45
    )

    warns <- character(0)
    if (all(c("data1_parent", "data3_caregiver") %in% res$families)) {
      warns <- c(warns, "Mixed dataset families detected (data1_parent + data3_caregiver). Do not merge data3 language01-08 with data1 child development items.")
    }
    if (length(res$file_errors) > 0L) {
      warns <- c(warns, sprintf("Unreadable file(s) skipped: %s", paste(res$file_errors, collapse = ", ")))
    }

    dir_uri <- encode_file_uri(path)
    kit_result(
      status = if (length(warns) > 0) "warning" else "ok",
      data = list(n_files = length(res$files), files = res$files),
      warnings = warns,
      source_tool = sprintf("[%s](%s) (\u5957\u4ef6\uff1ahaven, callr)", basename(normalizePath(path, winslash = "/", mustWork = FALSE)), dir_uri)
    )
  }, error = function(e) {
    sanitize_error(e, code = "ERR_INSPECT_DIR")
  })
}
