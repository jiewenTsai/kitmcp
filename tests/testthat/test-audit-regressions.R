library(testthat)
library(jsonlite)

root <- "C:/Users/User/Documents/ClaudePlayWin/lab20261207-kit-workshop"
.libPaths(c(file.path(root, "rlib"), .libPaths()))
for (f in list.files(file.path(root, "kitmcp/R"), pattern = "[.]R$", full.names = TRUE)) {
  source(f)
}

test_that("Audit Fix 1: kit_convert_file truly preserves UTF-8 BOM (EF BB BF) and blocks negative codes", {
  tmp <- tempfile("kitmcp_bom_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  r_ok <- kit_convert_file(file.path(root, "data/sim_t1.csv"), out_format = "csv", min_valid = 1, max_valid = 5, out_dir = tmp)
  expect_equal(r_ok$status, "ok")
  ref <- resolve_artifact(r_ok$data$output_artifact_id)
  raw3 <- readBin(ref$path, what = "raw", n = 3L)
  expect_equal(raw3, as.raw(c(0xef, 0xbb, 0xbf)))

  # Negative missing code (-9) blocked when min_valid = 1
  d_neg <- read.csv(file.path(root, "data/sim_t1.csv"))
  d_neg$a01[1] <- -9L
  f_neg <- file.path(tmp, "neg.csv")
  write.csv(d_neg, f_neg, row.names = FALSE)
  r_neg <- kit_convert_file(f_neg, out_format = "csv", min_valid = 1, max_valid = 5, out_dir = tmp)
  expect_equal(r_neg$status, "blocked")
})

test_that("Audit Fix 2: Pre-write n < 10 gate leaves 0 files on disk and sanitize_error hides local_log", {
  tmp <- tempfile("kitmcp_min_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  d_small <- data.frame(id = paste0("S", 1:5), a01 = 1:5)
  f_small <- file.path(tmp, "small.csv")
  write.csv(d_small, f_small, row.names = FALSE)

  out_sub <- file.path(tmp, "out")
  dir.create(out_sub)
  r_sm <- kit_convert_file(f_small, out_dir = out_sub)
  expect_equal(r_sm$status, "blocked")
  expect_equal(length(list.files(out_sub, pattern = "[.]csv$")), 0L)

  san <- sanitize_error(simpleError("secret_id=XYZ"), code = "ERR_PRIV", log_dir = tmp)
  expect_null(san$data$local_log)
})

test_that("Audit Fix 3: BFS wave connectivity succeeds even when row order is T1, T3, T2", {
  tmp <- tempfile("kitmcp_bfs_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  set.seed(42)
  # T1 has a01-a04, T2 has a03-a06 (links T1 & T3), T3 has a05-a08; rows ordered T1, T3, T2
  d1 <- data.frame(id = sprintf("P%03d", 1:60), wave = "T1",
                   a01 = sample(1:3, 60, TRUE), a02 = sample(1:3, 60, TRUE),
                   a03 = sample(1:3, 60, TRUE), a04 = sample(1:3, 60, TRUE),
                   a05 = NA_integer_, a06 = NA_integer_, a07 = NA_integer_, a08 = NA_integer_)
  d3 <- data.frame(id = sprintf("P%03d", 1:60), wave = "T3",
                   a01 = NA_integer_, a02 = NA_integer_, a03 = NA_integer_, a04 = NA_integer_,
                   a05 = sample(1:3, 60, TRUE), a06 = sample(1:3, 60, TRUE),
                   a07 = sample(1:3, 60, TRUE), a08 = sample(1:3, 60, TRUE))
  d2 <- data.frame(id = sprintf("P%03d", 1:60), wave = "T2",
                   a01 = NA_integer_, a02 = NA_integer_,
                   a03 = sample(1:3, 60, TRUE), a04 = sample(1:3, 60, TRUE),
                   a05 = sample(1:3, 60, TRUE), a06 = sample(1:3, 60, TRUE),
                   a07 = NA_integer_, a08 = NA_integer_)
  f_bfs <- file.path(tmp, "bfs_order.csv")
  write.csv(rbind(d1, d3, d2), f_bfs, row.names = FALSE)

  r_bfs <- kit_score_wle(f_bfs, items = sprintf("a%02d", 1:8), out_dir = tmp)
  expect_true(r_bfs$status %in% c("ok", "warning"))
})

test_that("Audit Fix 4: kit_sem_syntax blocks NA/Inf error_var without crashing, and emo_au + emo_reg is blocked", {
  r_na <- kit_sem_syntax("lbm", paste0("ability_t", 1:4, "_a"), error_vars_x = c(0.1, NA, 0.2, 0.2), si = TRUE)
  expect_equal(r_na$status, "blocked")

  r_sub <- kit_validate_item_selection(c("socB10", "socB11", "socB13", "socB14"))
  expect_equal(r_sub$status, "blocked")
})

test_that("Audit Fix 5: Standalone reproducible_r_code from kit_score_wle runs in clean R and matches error_var < 1e-8", {
  tmp <- tempfile("kitmcp_repro_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  a_items <- sprintf("a%02d", 1:15)
  sa <- kit_score_wle(file.path(root, "data/sim_a_long.csv"), id_col = "id", wave_col = "wave", items = a_items, out_dir = tmp)
  expect_equal(sa$status, "ok")

  repro_file <- normalizePath(file.path(tmp, "run_repro.R"), winslash = "/", mustWork = FALSE)
  ev_out_file <- normalizePath(file.path(tmp, "repro_ev.csv"), winslash = "/", mustWork = FALSE)
  writeLines(c(
    sprintf('.libPaths(c("%s/rlib", .libPaths()))', root),
    sa$reproducible_r_code,
    sprintf('write.csv(rel_check[order(rel_check$time), ], "%s", row.names = FALSE)', ev_out_file)
  ), repro_file)

  rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  rc <- system2(rscript, args = c("--vanilla", shQuote(repro_file)), stdout = TRUE, stderr = TRUE)
  expect_true(file.exists(ev_out_file))
  repro_rel <- read.csv(ev_out_file)
  max_diff <- max(abs(repro_rel$error_var - sa$data$reliability$error_var))
  expect_lt(max_diff, 1e-8)
})
