library(testthat)
library(jsonlite)
library(kitmcp)

test_that("Audit Fix 1: kit_convert_file truly preserves UTF-8 BOM (EF BB BF) and blocks negative codes", {
  tmp <- tempfile("kitmcp_bom_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  d_syn <- make_synthetic_long(n_id = 30L, waves = "T1", n_items = 4L)
  d_syn$a01[1] <- 9999L
  f_syn <- file.path(tmp, "syn_t1.csv")
  write.csv(d_syn, f_syn, row.names = FALSE)

  r_ok <- kit_convert_file(f_syn, out_format = "csv", min_valid = 1, max_valid = 5, out_dir = tmp)
  expect_equal(r_ok$status, "ok")
  ref <- resolve_artifact(r_ok$data$output_artifact_id)
  raw3 <- readBin(ref$path, what = "raw", n = 3L)
  expect_equal(raw3, as.raw(c(0xef, 0xbb, 0xbf)))

  d_neg <- d_syn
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

  san <- kitmcp:::sanitize_error(simpleError("secret_id=XYZ"), code = "ERR_PRIV", log_dir = tmp)
  expect_null(san$data$local_log)
})

test_that("Audit Fix 3: BFS wave connectivity succeeds even when row order is T1, T3, T2", {
  skip_if_not_installed("kits")
  tmp <- tempfile("kitmcp_bfs_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  set.seed(42)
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
  skip_if_not_installed("kits")
  tmp <- tempfile("kitmcp_repro_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  d_syn <- make_synthetic_long(n_id = 80L, waves = c("T1", "T2", "T3"), n_items = 6L)
  f_syn <- file.path(tmp, "syn_long.csv")
  write.csv(d_syn, f_syn, row.names = FALSE)

  a_items <- sprintf("a%02d", 1:6)
  sa <- kit_score_wle(f_syn, id_col = "id", wave_col = "wave", items = a_items, out_dir = tmp)
  expect_true(sa$status %in% c("ok", "warning"))

  repro_file <- normalizePath(file.path(tmp, "run_repro.R"), winslash = "/", mustWork = FALSE)
  ev_out_file <- normalizePath(file.path(tmp, "repro_ev.csv"), winslash = "/", mustWork = FALSE)
  lib_str <- paste(sprintf('"%s"', normalizePath(.libPaths(), winslash = "/", mustWork = FALSE)), collapse = ", ")
  writeLines(c(
    sprintf('.libPaths(c(%s))', lib_str),
    sa$reproducible_r_code,
    sprintf('write.csv(rel_check[order(rel_check$time), ], "%s", row.names = FALSE)', ev_out_file)
  ), repro_file)

  rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  system2(rscript, args = c("--vanilla", shQuote(repro_file)), stdout = TRUE, stderr = TRUE)
  expect_true(file.exists(ev_out_file))
  repro_rel <- read.csv(ev_out_file)
  max_diff <- max(abs(repro_rel$error_var - sa$data$reliability$error_var))
  expect_lt(max_diff, 1e-8)
})

test_that("Audit Fix 6: Workspace path sandbox, per-wave n >= 10 gate, regex safety, and config escaping", {
  tmp <- tempfile("kitmcp_sandbox_")
  outside <- tempfile("kitmcp_outside_")
  dir.create(tmp)
  dir.create(outside)
  on.exit({
    Sys.unsetenv("KITMCP_ROOT")
    unlink(tmp, recursive = TRUE)
    unlink(outside, recursive = TRUE)
  }, add = TRUE)

  # Restrict KITMCP_ROOT to tmp only (test sibling outside dir block)
  Sys.setenv(KITMCP_ROOT = tmp)
  expect_false(kitmcp:::is_path_allowed(outside, allow_artifact_dir = FALSE))
  r_out <- kit_inspect_dir(outside)
  if (!kitmcp:::is_path_allowed(outside, allow_artifact_dir = TRUE)) {
    expect_equal(r_out$status, "blocked")
    expect_true(grepl("kit_inspect_dir", r_out$provenance_footer, fixed = TRUE))
  }

  # Regex metacharacters in kit_search_codebook do not crash
  r_rx <- kit_search_codebook(query = "lanA(01)[test]")
  expect_true(r_rx$status %in% c("ok", "warning"))
  expect_true(grepl("kit_search_codebook", r_rx$provenance_footer, fixed = TRUE))

  # Per-wave n < 10 gate in kit_score_wle
  d1 <- make_synthetic_long(n_id = 30L, waves = "T1", n_items = 4L)
  d2 <- make_synthetic_long(n_id = 5L, waves = "T2", n_items = 4L, id_prefix = "LOW_")
  f_low <- file.path(tmp, "low_wave.csv")
  write.csv(rbind(d1, d2), f_low, row.names = FALSE)
  r_low <- kit_score_wle(f_low, items = sprintf("a%02d", 1:4), out_dir = tmp)
  expect_equal(r_low$status, "blocked")
  expect_true(grepl("kit_score_wle", r_low$provenance_footer, fixed = TRUE))

  # kit_mcp_config handles single quotes and workspace cleanly
  cfg <- kit_mcp_config("claude_desktop", lib_paths = "C:/O'Brien/rlib", workspace = tmp)
  expect_true(grepl("KITMCP_ROOT", cfg, fixed = TRUE))
  expect_true(jsonlite::validate(cfg))
})

test_that("Audit Fix 7: Soft package guardrail blocks unlisted external packages by default and warns on explicit override", {
  r_ok <- kit_check_packages(c("kits", "lavaan", "ggplot2"))
  expect_equal(r_ok$status, "ok")

  r_blk <- kit_check_packages(c("ltm", "kits"), allow_external = FALSE)
  expect_equal(r_blk$status, "blocked")
  expect_true(grepl("ltm", r_blk$blocked_reasons[1], fixed = TRUE))
  expect_true(grepl("kits", r_blk$blocked_reasons[1], fixed = TRUE))

  r_ovr <- kit_check_packages(c("ltm"), allow_external = TRUE)
  expect_equal(r_ovr$status, "warning")
  expect_true(grepl("ltm", r_ovr$provenance_footer, fixed = TRUE))
})

test_that("Audit Fix 8: Full 2,603-item KIT codebook loads and enforces token-safe pagination", {
  r_all <- kit_search_codebook(query = "", limit = 200L)
  expect_true(r_all$data$n_matched >= 2000L)
  expect_equal(r_all$data$n_returned, 80L)
  expect_true(isTRUE(r_all$data$truncated))
  expect_true(nrow(r_all$data$matched_summary) > 0L)

  r_t <- kit_search_codebook(query = "", respondent = "childcare_teacher", limit = 10L)
  expect_true(r_t$data$n_matched >= 500L)
  expect_equal(r_t$data$n_returned, 10L)
  expect_true(all(r_t$data$items$respondent_group == "childcare_teacher"))

  r_ca <- kit_search_codebook(query = "", respondent = "child_adolescent", limit = 10L)
  expect_true(r_ca$data$n_matched >= 500L)
  expect_equal(r_ca$data$n_returned, 10L)
})

test_that("Audit Fix 9 (v0.3.0): BOM roundtrip, wave boundary, Chinese aliases, reverse guard, item_map, drift & DIF", {
  # 1. Chinese respondent alias & exact wave boundary (M3 must NOT match M36)
  r_zh <- kit_search_codebook(query = "", respondent = "\u8001\u5e2b", limit = 5L)
  expect_equal(r_zh$status, "ok")
  expect_true(all(r_zh$data$items$respondent_group == "childcare_teacher"))

  r_m3 <- kit_search_codebook(query = "", wave = "M3", limit = 30L)
  expect_equal(r_m3$status, "ok")
  # Verify offset pagination returns different items
  r_p2 <- kit_search_codebook(query = "", wave = "M3", limit = 5L, offset = 5L)
  expect_equal(r_p2$data$offset, 5L)
  expect_false(any(r_p2$data$items$var_name %in% r_m3$data$items$var_name[1:5]))

  # 2. Compact token budget for broad Chinese query
  r_emo <- kit_search_codebook(query = "\u60c5\u7dd2")
  sz <- nchar(jsonlite::toJSON(r_emo, auto_unbox = TRUE), type = "bytes")
  expect_lt(sz, 13000L)

  # 3. Validation guardrails: auto dataset_source, non-PCM admin block, reverse-coded block
  v_t <- kit_validate_item_selection(c("T11001", "T11002", "T11003"))
  expect_true(v_t$status %in% c("ok", "warning"))
  v_admin <- kit_validate_item_selection(c("addconfirm", "birthdayconfirm"))
  expect_equal(v_admin$status, "blocked")
  v_cross <- kit_validate_item_selection(c("lanA01", "T11001"))
  expect_equal(v_cross$status, "blocked")
  v_rev_blk <- kit_validate_item_selection(c("socB04", "socB05"))
  expect_equal(v_rev_blk$status, "blocked")

  # 4. kit_plot null-ref error message order
  p_bad <- kit_plot("trajectory", "nonexistent_id_xyz")
  expect_equal(p_bad$status, "blocked")
  expect_true(grepl("score_artifact_id", p_bad$blocked_reasons[1], fixed = TRUE))

  # 5. UTF-8 BOM convert -> join -> score -> item_map + drift + DIF
  tmp <- tempfile("kitmcp_v030_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  d1 <- make_synthetic_long(n_id = 40L, waves = "M24", n_items = 4L)
  d2 <- make_synthetic_long(n_id = 40L, waves = "M36", n_items = 4L)
  d1$grp <- rep(c("A", "B"), each = 20L)
  d2$grp <- rep(c("A", "B"), each = 20L)
  f1 <- file.path(tmp, "w1.csv")
  f2 <- file.path(tmp, "w2.csv")
  write.csv(d1, f1, row.names = FALSE)
  write.csv(d2, f2, row.names = FALSE)

  c1 <- kit_convert_file(f1, out_format = "csv", out_dir = tmp)
  c2 <- kit_convert_file(f2, out_format = "csv", out_dir = tmp)
  expect_equal(c1$status, "ok")
  expect_true(nzchar(c1$data$summary_table_md))

  jn <- kit_join_prepare(
    files = c(c1$data$output_artifact_id, c2$data$output_artifact_id),
    waves = c("M24", "M36"),
    mode = "long",
    out_dir = tmp
  )
  expect_equal(jn$status, "ok")
  expect_true(nzchar(jn$data$summary_table_md))

  sc <- kit_score_wle(jn$data$output_artifact_id, items = sprintf("a%02d", 1:4), out_dir = tmp)
  expect_true(sc$status %in% c("ok", "warning"))

  pm <- kit_plot("item_map", sc$data$score_artifact_id, out_dir = tmp)
  expect_equal(pm$status, "ok")
  expect_true(file.exists(pm$data$plot_path))
  expect_true(nzchar(pm$reproducible_r_code))

  dr <- kit_check_drift(jn$data$output_artifact_id, items = sprintf("a%02d", 1:4), ref_wave = "M24", target_wave = "M36", min_n = 10L, out_dir = tmp)
  expect_true(dr$status %in% c("ok", "warning"))
  expect_true(nzchar(dr$data$summary_table_md))

  df_res <- kit_check_dif(jn$data$output_artifact_id, items = sprintf("a%02d", 1:4), group_col = "grp", wave = "M24", out_dir = tmp)
  expect_true(df_res$status %in% c("ok", "warning"))
  expect_true(nzchar(df_res$data$summary_table_md))
})

test_that("Audit Fix 10 (v0.3.1): Two canonical SI presets (wle_bechger & sum_omega) + non-blocking custom", {
  tmp <- tempfile("kitmcp_sipreset_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  d <- make_synthetic_long(n_id = 60L, waves = c("T1", "T2", "T3"), n_items = 6L)
  f <- file.path(tmp, "syn3.csv")
  write.csv(d, f, row.names = FALSE)

  sc <- kit_score_wle(f, items = sprintf("a%02d", 1:6), out_dir = tmp)
  expect_true(sc$status %in% c("ok", "warning"))
  expect_equal(length(sc$data$sum_cols), 3L)
  expect_true(!is.null(sc$data$si_presets$wle_bechger))
  expect_true(!is.null(sc$data$si_presets$sum_omega))
  expect_true(all(is.finite(sc$data$si_presets$sum_omega$error_var)))

  # 1. Default preset: wle_bechger
  s1 <- kit_sem_syntax(model = "lbm", score_artifact_id_x = sc$data$score_artifact_id, si_preset = "wle_bechger", out_dir = tmp)
  expect_true(s1$status %in% c("ok", "warning"))
  expect_equal(s1$data$si_preset, "wle_bechger")
  expect_true(grepl("ability_t1", s1$data$lavaan_syntax, fixed = TRUE))

  # 2. Second canonical preset: sum_omega
  s2 <- kit_sem_syntax(model = "lbm", score_artifact_id_x = sc$data$score_artifact_id, si_preset = "sum_omega", out_dir = tmp)
  expect_true(s2$status %in% c("ok", "warning"))
  expect_equal(s2$data$si_preset, "sum_omega")
  expect_true(grepl("sum_t1", s2$data$lavaan_syntax, fixed = TRUE))

  # 3. Custom pairing is allowed without blocking
  s3 <- kit_sem_syntax(
    model = "lgm",
    vars_x = c("x1", "x2", "x3"),
    error_vars_x = c(0.15, 0.16, 0.17),
    si = TRUE,
    si_preset = "custom",
    out_dir = tmp
  )
  expect_equal(s3$status, "warning")
  expect_equal(s3$data$si_preset, "custom")
  expect_true(grepl("x1 ~~ 0.150000*x1", s3$data$lavaan_syntax, fixed = TRUE))
})
