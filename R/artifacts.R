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
  # Take in what another server saved meanwhile, so its entries and counter are not lost
  load_artifact_index()
  # Write a temporary file and rename it: two servers (Claude Desktop and Claude Code at once) must
  # never read a half-written index
  tmp <- paste0(idx, ".", Sys.getpid(), ".tmp")
  ok <- tryCatch({
    saveRDS(list(artifacts = .kitmcp_env$artifacts, counter = .kitmcp_env$counter), tmp)
    isTRUE(file.rename(tmp, idx)) || isTRUE(file.copy(tmp, idx, overwrite = TRUE))
  }, error = function(e) FALSE)
  if (file.exists(tmp)) unlink(tmp)
  invisible(ok)
}

kit_artifact_dir <- function(out_dir = NULL) {
  # Without out_dir: KITMCP_OUTPUT_DIR (set by kit_mcp_serve() to a folder that outlives the
  # server), else this R session's temporary folder
  default_dir <- Sys.getenv("KITMCP_OUTPUT_DIR", unset = "")
  if (!nzchar(default_dir)) default_dir <- file.path(tempdir(), "kitmcp_artifacts")
  d <- if (!is.null(out_dir) && nzchar(out_dir)) kit_clean_path(out_dir) else default_dir
  dir.create(d, showWarnings = FALSE, recursive = TRUE)
  kit_clean_path(d)
}

next_artifact_path <- function(dest_dir, prefix, ext = "csv") {
  load_artifact_index()
  .kitmcp_env$counter <- .kitmcp_env$counter + 1L
  save_artifact_index()
  # Two servers (Claude Desktop and Claude Code) can reach the same number at the same moment:
  # the process id in the name keeps their files apart
  tag <- sprintf("%x", Sys.getpid())
  p <- file.path(dest_dir, sprintf("%s_%04d_%s.%s", prefix, .kitmcp_env$counter, tag, ext))
  while (file.exists(p)) {
    .kitmcp_env$counter <- .kitmcp_env$counter + 1L
    p <- file.path(dest_dir, sprintf("%s_%04d_%s.%s", prefix, .kitmcp_env$counter, tag, ext))
  }
  save_artifact_index()
  p
}

register_artifact <- function(path, kind, meta = list()) {
  load_artifact_index()
  .kitmcp_env$counter <- .kitmcp_env$counter + 1L
  # A tail from the process id and the clock: two servers sharing the index can reach the same
  # counter. Not sample(): that would move the user's random number stream.
  tail <- (Sys.getpid() * 7919 + floor(as.numeric(Sys.time()) * 1000)) %% 65536
  aid <- sprintf("art_%s_%04d_%04x", kind, .kitmcp_env$counter, as.integer(tail))
  while (!is.null(.kitmcp_env$artifacts[[aid]])) {
    tail <- (tail + 1) %% 65536
    aid <- sprintf("art_%s_%04d_%04x", kind, .kitmcp_env$counter, as.integer(tail))
  }
  .kitmcp_env$artifacts[[aid]] <- list(
    artifact_id = aid,
    path = kit_clean_path(path),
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
  hit <- .kitmcp_env$artifacts[[id_or_path]]
  if (!is.null(hit)) {
    if (!is.null(hit$path) && file.exists(hit$path)) return(hit)
    # The file is gone (older version kept outputs in a temporary folder, or it was deleted):
    # forget the id so it cannot point at anything else later
    .kitmcp_env$artifacts[[id_or_path]] <- NULL
    save_artifact_index()
    return(NULL)
  }
  p <- kit_clean_path(id_or_path)
  if (file.exists(p)) {
    return(list(
      artifact_id = NULL,
      path = p,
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
  kit_clean_path(p)
}

# Where outputs go when a tool gets no out_dir, for the MCP server: <workspace>/kitmcp_outputs, so
# students see and keep them (a temporary folder vanished whenever the AI app restarted the
# server). Falls back to the user data folder when the workspace is not writable.
kit_default_output_dir <- function() {
  cands <- c(
    file.path(kit_workspace_roots()[1L], "kitmcp_outputs"),
    file.path(tools::R_user_dir("kitmcp", "data"), "outputs")
  )
  for (d in cands) {
    ok <- tryCatch({
      dir.create(d, recursive = TRUE, showWarnings = FALSE)
      dir.exists(d) && file.access(d, 2L) == 0L
    }, error = function(e) FALSE)
    if (isTRUE(ok)) return(kit_clean_path(d))
  }
  ""
}
