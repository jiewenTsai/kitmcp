library(testthat)
library(jsonlite)
library(kitmcp)

test_that("Engineering Kill Test 1: stdio JSON-RPC survives dirty .Rprofile in < 3s", {
  dirty_prof <- tempfile(fileext = ".R")
  writeLines('cat("DIRTY_STDOUT_POLLUTION\\n")', dirty_prof)
  on.exit(unlink(dirty_prof), add = TRUE)

  rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  lib_str <- paste(sprintf("'%s'", normalizePath(.libPaths(), winslash = "/", mustWork = FALSE)), collapse = ", ")
  expr <- sprintf(".libPaths(c(%s)); kitmcp::kit_mcp_serve('builtin')", lib_str)

  reqs <- c(
    '{"jsonrpc":"2.0","id":1,"method":"initialize","params":{}}',
    '{"jsonrpc":"2.0","id":2,"method":"tools/list","params":{}}',
    '{"jsonrpc":"2.0","id":3,"method":"tools/call","params":{"name":"kit_search_codebook","arguments":{"query":"language"}}}'
  )

  t0 <- Sys.time()
  old_prof <- Sys.getenv("R_PROFILE_USER", unset = NA)
  Sys.setenv(R_PROFILE_USER = dirty_prof)
  on.exit({
    if (is.na(old_prof)) Sys.unsetenv("R_PROFILE_USER") else Sys.setenv(R_PROFILE_USER = old_prof)
  }, add = TRUE)

  tmp_out <- tempfile(fileext = ".jsonl")
  on.exit(unlink(tmp_out), add = TRUE)
  system2(rscript, args = c("--vanilla", "--slave", "-e", shQuote(expr)), input = reqs, stdout = tmp_out, stderr = FALSE)
  out_lines <- readLines(tmp_out, warn = FALSE, encoding = "UTF-8")
  elapsed <- as.numeric(difftime(Sys.time(), t0, units = "secs"))

  expect_lt(elapsed, 3.0)
  expect_false(any(grepl("DIRTY_STDOUT_POLLUTION", out_lines)))
  expect_equal(length(out_lines), 3L)

  r1 <- fromJSON(out_lines[1])
  r2 <- fromJSON(out_lines[2])
  r3 <- fromJSON(out_lines[3])
  expect_equal(r1$result$serverInfo$name, "kitmcp")
  expect_true(grepl("provenance_footer", r1$result$instructions, fixed = TRUE))
  expect_equal(nrow(r2$result$tools), 10L)
  payload3 <- fromJSON(r3$result$content$text[1])
  expect_equal(payload3$status, "ok")
  expect_true(payload3$data$n_matched >= 8L)
  expect_true(grepl("MUST COPY VERBATIM AS LAST LINE", r3$result$content$text[2], fixed = TRUE))
})

test_that("Engineering Kill Test 2: Privacy firewall leaks 0 IDs on synthetic or demo_real directory", {
  tmp <- tempfile("kitmcp_insp_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  syn <- make_synthetic_long(n_id = 30L, waves = "T1", n_items = 4L, id_prefix = "PRIVACY_TEST_ID_")
  write.csv(syn, file.path(tmp, "syn_t1.csv"), row.names = FALSE)
  res_syn <- kit_inspect_dir(tmp)
  expect_equal(res_syn$status, "ok")
  expect_equal(res_syn$data$n_files, 1L)
  json_syn <- as.character(toJSON(res_syn, auto_unbox = TRUE))
  expect_false(grepl("PRIVACY_TEST_ID_0001", json_syn, fixed = TRUE))

  root <- find_workshop_root()
  if (!is.null(root) && dir.exists(file.path(root, "data/demo_real")) && requireNamespace("haven", quietly = TRUE)) {
    old_root <- Sys.getenv("KITMCP_ROOT", unset = NA)
    Sys.setenv(KITMCP_ROOT = root)
    on.exit(if (is.na(old_root)) Sys.unsetenv("KITMCP_ROOT") else Sys.setenv(KITMCP_ROOT = old_root), add = TRUE)
    demo_dir <- file.path(root, "data/demo_real")
    res <- kit_inspect_dir(demo_dir)
    expect_equal(res$status, "ok")
    expect_true(res$data$n_files >= 5L)

    json_out <- as.character(toJSON(res, auto_unbox = TRUE))
    d24 <- haven::read_sav(file.path(demo_dir, "demo24.sav"), n_max = 20)
    real_ids <- as.character(d24$baby_id)
    leaked <- vapply(real_ids, function(id) grepl(id, json_out, fixed = TRUE), logical(1))
    expect_false(any(leaked))
  }
})

test_that("Science Kill Test 1: Construct pollution and trap items are 100% blocked", {
  r_soc <- kit_validate_item_selection(c("socB13", "socB14", "socB04"))
  expect_equal(r_soc$status, "blocked")
  expect_null(r_soc$data$artifact_id)

  r_d3 <- kit_validate_item_selection(c("lanC01", "lanC02", "language01"))
  expect_equal(r_d3$status, "blocked")
  expect_null(r_d3$data$artifact_id)

  r_cross <- kit_validate_item_selection(c("lanC01", "socB13"))
  expect_equal(r_cross$status, "blocked")
  expect_null(r_cross$data$artifact_id)

  r_ok <- kit_validate_item_selection(c("socB13", "socB14", "socB15", "socB16"))
  expect_true(r_ok$status %in% c("ok", "warning"))
})

test_that("Science Kill Test 3: SI syntax guardrail blocks rel <= 0 and runs cleanly in lavaan::sem()", {
  r_bad <- kit_sem_syntax("lbm", paste0("ability_t", 1:4, "_a"), error_vars_x = rep(0.2, 4), rel_x = c(0.8, 0.7, 0.0, 0.6), si = TRUE)
  expect_equal(r_bad$status, "blocked")

  skip_if_not_installed("lavaan")
  root <- find_workshop_root()
  skip_if(is.null(root) || !file.exists(file.path(root, "data/sim_merged_ready.csv")),
          "Workshop sim_merged_ready.csv not available in standalone check")

  dat <- read.csv(file.path(root, "data/sim_merged_ready.csv"))
  ev_a <- c(0.1591, 0.1355, 0.1702, 0.2043)
  ev_b <- c(0.1274, 0.1236, 0.1286, 0.1398)

  r_lbm <- kit_sem_syntax("lbm", paste0("ability_t", 1:4, "_a"), error_vars_x = ev_a, rel_x = c(0.86, 0.89, 0.87, 0.85), si = TRUE)
  expect_equal(r_lbm$status, "ok")
  fit_lbm <- suppressPackageStartupMessages(lavaan::sem(r_lbm$data$lavaan_syntax, data = dat, estimator = "MLR", missing = "ml"))
  fm_lbm <- lavaan::fitMeasures(fit_lbm, c("df", "cfi.scaled"))
  expect_equal(as.numeric(fm_lbm["df"]), 3)
  expect_equal(round(as.numeric(fm_lbm["cfi.scaled"]), 3), 0.986)

  r_ri <- kit_sem_syntax("riclpm", paste0("ability_t", 1:4, "_a"), paste0("ability_t", 1:4, "_b"), ev_a, ev_b, si = TRUE)
  expect_equal(r_ri$status, "warning")
  fit_ri <- suppressPackageStartupMessages(lavaan::sem(r_ri$data$lavaan_syntax, data = dat, estimator = "MLR", missing = "ml"))
  fm_ri <- lavaan::fitMeasures(fit_ri, c("df", "cfi.scaled"))
  expect_equal(as.numeric(fm_ri["df"]), 9)
  expect_equal(round(as.numeric(fm_ri["cfi.scaled"]), 3), 0.999)
})
