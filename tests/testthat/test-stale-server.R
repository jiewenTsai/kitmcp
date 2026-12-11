library(testthat)
library(kitmcp)

# After an update, AI tools keep the kitmcp servers they started. Those run the old code, but
# packageVersion() reads the new DESCRIPTION on disk, so the provenance footer showed the new
# version while the old path checks were still in force (2026-12-12, Windows).

test_that("the running version is the namespace in memory", {
  expect_identical(kitmcp:::kit_running_version(), as.character(getNamespaceVersion("kitmcp")))
})

test_that("the installed version is read from the folder the namespace came from", {
  f <- file.path(getNamespaceInfo("kitmcp", "path"), "DESCRIPTION")
  skip_if_not(file.exists(f))
  expect_identical(kitmcp:::kit_installed_version(), unname(read.dcf(f, fields = "Version")[1L, 1L]))
})

test_that("a newer installed version gives one warning naming both versions", {
  w <- kitmcp:::kit_stale_server_warning(running = "0.6.6", installed = "0.6.12")
  expect_length(w, 1L)
  expect_match(w, "v0.6.6", fixed = TRUE)
  expect_match(w, "v0.6.12", fixed = TRUE)
  expect_match(w, "quit the AI tool completely", fixed = TRUE)
})

test_that("no warning when versions agree, the disk cannot be read, or the disk is older", {
  expect_length(kitmcp:::kit_stale_server_warning("0.6.12", "0.6.12"), 0L)
  expect_length(kitmcp:::kit_stale_server_warning("0.6.12", NA_character_), 0L)
  expect_length(kitmcp:::kit_stale_server_warning("0.6.12", "0.6.6"), 0L)
  expect_length(kitmcp:::kit_stale_server_warning("dev", "0.6.12"), 0L)
})

test_that("kit_result() footer shows the running version and warns when the disk is newer", {
  run <- kitmcp:::kit_running_version()
  local_mocked_bindings(kit_installed_version = function() "999.0.0", .package = "kitmcp")
  res <- kitmcp:::kit_result(status = "blocked", blocked_reasons = "x", warnings = "earlier",
                             source_tool = "kitmcp::kit_inspect_dir")
  expect_match(res$provenance_footer, paste0("kitmcp v", run, "\uff5c"), fixed = TRUE)
  expect_false(grepl("999.0.0", res$provenance_footer, fixed = TRUE))
  expect_equal(res$status, "blocked")
  expect_length(res$warnings, 2L)
  expect_identical(as.character(res$warnings)[1L], "earlier")
  expect_match(as.character(res$warnings)[2L], "v999.0.0", fixed = TRUE)
})

test_that("kit_result() adds nothing when the server is up to date", {
  local_mocked_bindings(kit_installed_version = function() kit_running_version(), .package = "kitmcp")
  res <- kitmcp:::kit_result(status = "ok")
  expect_length(res$warnings, 0L)
})

test_that("a server whose package was updated under it warns on the next tool call", {
  skip_on_cran()
  skip_if_not_installed("processx")
  # A private copy of the installed package, so its DESCRIPTION can be changed while it runs
  src <- getNamespaceInfo("kitmcp", "path")
  skip_if_not(file.exists(file.path(src, "Meta", "package.rds")), "kitmcp is not an installed package here")
  lib <- tempfile("kitlib")
  dir.create(lib)
  on.exit(unlink(lib, recursive = TRUE), add = TRUE)
  file.copy(src, lib, recursive = TRUE)
  desc <- file.path(lib, "kitmcp", "DESCRIPTION")

  rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  libs <- paste(sprintf("'%s'", normalizePath(c(lib, .libPaths()), winslash = "/", mustWork = FALSE)), collapse = ", ")
  p <- processx::process$new(rscript, c("--vanilla", "--slave", "-e",
                                        sprintf(".libPaths(c(%s)); kitmcp::kit_mcp_serve('builtin')", libs)),
                             stdin = "|", stdout = "|", stderr = NULL)
  on.exit(p$kill(), add = TRUE, after = FALSE)
  ask <- function(line) {
    p$write_input(paste0(line, "\n"))
    deadline <- Sys.time() + 30
    while (Sys.time() < deadline) {
      p$poll_io(1000)
      out <- p$read_output_lines()
      if (length(out) > 0L) return(jsonlite::fromJSON(out[1L], simplifyVector = FALSE))
    }
    stop("no answer from the server")
  }
  call <- '{"jsonrpc":"2.0","id":%d,"method":"tools/call","params":{"name":"kit_inspect_dir","arguments":{"path":"/no/such/folder/x"}}}'

  init <- ask('{"jsonrpc":"2.0","id":1,"method":"initialize","params":{}}')
  old <- init$result$serverInfo$version
  before <- jsonlite::fromJSON(ask(sprintf(call, 2L))$result$content[[1L]]$text)
  expect_length(before$warnings, 0L)

  # "Update" the package on disk while the server keeps running
  d <- read.dcf(desc)
  d[1L, "Version"] <- "999.0.0"
  write.dcf(d, desc)

  after <- jsonlite::fromJSON(ask(sprintf(call, 3L))$result$content[[1L]]$text)
  expect_match(after$provenance_footer, paste0("kitmcp v", old, "\uff5c"), fixed = TRUE)
  expect_true(any(grepl(paste0("v", old, " but v999.0.0 is installed"), after$warnings, fixed = TRUE)))
})
