# Opaque Handle (artifact_id) local registry and reproducible R log

.kitmcp_env <- new.env(parent = emptyenv())
.kitmcp_env$artifacts <- list()
.kitmcp_env$counter <- 0L

artifact_index_path <- function() {
  if (identical(Sys.getenv("KITMCP_PERSIST_ARTIFACTS"), "1")) {
    d <- tools::R_user_dir("kitmcp", "cache")
    dir.create(d, showWarnings = FALSE, recursive = TRUE)
    return(file.path(d, "artifacts_index.rds"))
  }
  file.path(kit_artifact_dir(NULL), "artifacts_index.rds")
}

load_artifact_index <- function() {
  idx <- artifact_index_path()
  if (file.exists(idx)) {
    saved <- tryCatch(readRDS(idx), error = function(e) NULL)
    if (is.list(saved) && is.list(saved$artifacts)) {
      .kitmcp_env$artifacts <- utils::modifyList(saved$artifacts, .kitmcp_env$artifacts)
      if (is.numeric(saved$counter) && saved$counter > .kitmcp_env$counter) {
        .kitmcp_env$counter <- as.integer(saved$counter)
      }
    }
  }
}

save_artifact_index <- function() {
  idx <- artifact_index_path()
  try(saveRDS(list(artifacts = .kitmcp_env$artifacts, counter = .kitmcp_env$counter), idx), silent = TRUE)
}

kit_artifact_dir <- function(out_dir = NULL) {
  d <- if (!is.null(out_dir) && nzchar(out_dir)) out_dir else file.path(tempdir(), "kitmcp_artifacts")
  dir.create(d, showWarnings = FALSE, recursive = TRUE)
  normalizePath(d, winslash = "/", mustWork = FALSE)
}

next_artifact_path <- function(dest_dir, prefix, ext = "csv") {
  load_artifact_index()
  .kitmcp_env$counter <- .kitmcp_env$counter + 1L
  save_artifact_index()
  file.path(dest_dir, sprintf("%s_%04d.%s", prefix, .kitmcp_env$counter, ext))
}

register_artifact <- function(path, kind, meta = list()) {
  load_artifact_index()
  .kitmcp_env$counter <- .kitmcp_env$counter + 1L
  aid <- sprintf("art_%s_%04d", kind, .kitmcp_env$counter)
  .kitmcp_env$artifacts[[aid]] <- list(
    artifact_id = aid,
    path = normalizePath(path, winslash = "/", mustWork = FALSE),
    kind = kind,
    meta = meta,
    created_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  )
  save_artifact_index()
  aid
}

resolve_artifact <- function(id_or_path) {
  if (is.null(id_or_path) || !nzchar(id_or_path)) return(NULL)
  load_artifact_index()
  if (!is.null(.kitmcp_env$artifacts[[id_or_path]])) {
    return(.kitmcp_env$artifacts[[id_or_path]])
  }
  if (file.exists(id_or_path)) {
    return(list(
      artifact_id = NULL,
      path = normalizePath(id_or_path, winslash = "/", mustWork = FALSE),
      kind = "external_file",
      meta = list()
    ))
  }
  NULL
}

append_repro_log <- function(code_lines, out_dir = NULL) {
  d <- kit_artifact_dir(out_dir)
  log_path <- file.path(d, "kit_repro_log.R")
  header <- sprintf("# --- [%s] ---", format(Sys.time(), "%Y-%m-%d %H:%M:%S"))
  cat(paste(c(header, code_lines, ""), collapse = "\n"), "\n", file = log_path, append = TRUE)
  log_path
}

write_repro_script <- function(code_lines, out_dir = NULL, prefix = "kit_script", ext = "R") {
  d <- kit_artifact_dir(out_dir)
  p <- next_artifact_path(d, prefix, ext)
  writeLines(enc2utf8(code_lines), p, useBytes = TRUE)
  normalizePath(p, winslash = "/", mustWork = FALSE)
}
