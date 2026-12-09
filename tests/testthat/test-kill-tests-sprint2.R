library(testthat)
library(jsonlite)
library(kitmcp)

test_that("Science Kill Test 2: Degenerate CML, disconnected waves, and real item_fit flags", {
  skip_if_not_installed("kits")
  tmp <- tempfile("kitmcp_t2_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  d_const <- data.frame(id = sprintf("P%03d", 1:50), wave = "T1", a01 = 1L, a02 = sample(1:4, 50, TRUE), a03 = sample(1:4, 50, TRUE))
  f_const <- file.path(tmp, "const.csv")
  write.csv(d_const, f_const, row.names = FALSE)
  r_const <- kit_score_wle(f_const, items = c("a01", "a02", "a03"), out_dir = tmp)
  expect_equal(r_const$status, "blocked")
  expect_null(r_const$data$score_artifact_id)

  d_disc <- rbind(
    data.frame(id = sprintf("P%03d", 1:50), wave = "T1", a01 = sample(1:4, 50, TRUE), a02 = sample(1:4, 50, TRUE), a03 = NA_integer_, a04 = NA_integer_),
    data.frame(id = sprintf("P%03d", 1:50), wave = "T2", a01 = NA_integer_, a02 = NA_integer_, a03 = sample(1:4, 50, TRUE), a04 = sample(1:4, 50, TRUE))
  )
  f_disc <- file.path(tmp, "disc.csv")
  write.csv(d_disc, f_disc, row.names = FALSE)
  r_disc <- kit_score_wle(f_disc, items = c("a01", "a02", "a03", "a04"), out_dir = tmp)
  expect_equal(r_disc$status, "blocked")
  expect_null(r_disc$data$score_artifact_id)

  root <- find_workshop_root()
  if (!is.null(root) && file.exists(file.path(root, "data/demo_real/demo2460.sav")) && requireNamespace("haven", quietly = TRUE)) {
    old_root <- Sys.getenv("KITMCP_ROOT", unset = NA)
    Sys.setenv(KITMCP_ROOT = root)
    on.exit(if (is.na(old_root)) Sys.unsetenv("KITMCP_ROOT") else Sys.setenv(KITMCP_ROOT = old_root), add = TRUE)
    emo_items <- c("socA08", "socA09", "socA10", "socB06", "socB10", "socB11", "socB12", "socC11", "socC12", "socC13", "socC18")
    r_emo <- kit_score_wle(file.path(root, "data/demo_real/demo2460.sav"), id_col = "baby_id", wave_col = "wave", items = emo_items, out_dir = tmp)
    expect_equal(r_emo$status, "warning")
    expect_true(length(r_emo$data$psychometric_flags$item_fit) > 0L)
    expect_true(any(grepl("socA10|socB06", r_emo$data$psychometric_flags$item_fit)))
  }
})

test_that("Science Kill Test 4: End-to-end join -> score_wle -> sem_syntax works cleanly", {
  skip_if_not_installed("kits")
  skip_if_not_installed("lavaan")
  tmp <- tempfile("kitmcp_e2e_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  # Standalone synthetic 4-wave dataset
  w_files <- character(4)
  for (w in 1:4) {
    da <- make_synthetic_long(n_id = 120L, waves = paste0("T", w), n_items = 5L, prefix = "a", seed = 100 + w)
    db <- make_synthetic_long(n_id = 120L, waves = paste0("T", w), n_items = 5L, prefix = "b", seed = 200 + w)
    d_w <- cbind(da[, c("id", sprintf("a%02d", 1:5))], db[, sprintf("b%02d", 1:5)])
    if (w == 1L) d_w$a01[1] <- 9999L
    w_files[w] <- file.path(tmp, sprintf("syn_t%d.csv", w))
    write.csv(d_w, w_files[w], row.names = FALSE)
  }

  r_unclean <- kit_convert_file(w_files[1], out_format = "csv", recode_missing = FALSE, max_valid = 5, out_dir = tmp)
  expect_equal(r_unclean$status, "blocked")
  r_clean <- kit_convert_file(w_files[1], out_format = "csv", recode_missing = TRUE, max_valid = 5, out_dir = tmp)
  expect_equal(r_clean$status, "ok")
  expect_true(sum(unlist(r_clean$data$missing_code_audit)) > 0L)

  d_dup <- read.csv(w_files[1])
  d_dup <- rbind(d_dup, d_dup[1, ])
  f_dup <- file.path(tmp, "dup_t1.csv")
  write.csv(d_dup, f_dup, row.names = FALSE)
  r_dup <- kit_join_prepare(c(f_dup, w_files[2]), waves = c("T1", "T2"), mode = "wide", out_dir = tmp)
  expect_equal(r_dup$status, "blocked")
  expect_null(r_dup$data$output_artifact_id)

  a_items <- sprintf("a%02d", 1:5)
  b_items <- sprintf("b%02d", 1:5)
  ja <- kit_join_prepare(w_files, waves = c("T1", "T2", "T3", "T4"), id_col = "id", keep_cols = a_items, mode = "long", out_dir = tmp)
  jb <- kit_join_prepare(w_files, waves = c("T1", "T2", "T3", "T4"), id_col = "id", keep_cols = b_items, mode = "long", out_dir = tmp)
  expect_equal(ja$status, "ok")
  expect_equal(jb$status, "ok")

  sa <- kit_score_wle(ja$data$output_artifact_id, id_col = "id", wave_col = "wave", items = a_items, out_dir = tmp)
  sb <- kit_score_wle(jb$data$output_artifact_id, id_col = "id", wave_col = "wave", items = b_items, out_dir = tmp)
  expect_true(sa$status %in% c("ok", "warning"))
  expect_true(sb$status %in% c("ok", "warning"))

  j_wide <- kit_join_prepare(
    files = c(sa$data$score_artifact_id, sb$data$score_artifact_id),
    waves = c("a", "b"),
    id_col = "id",
    mode = "wide",
    join_type = "full",
    out_dir = tmp
  )
  expect_equal(j_wide$status, "ok")
  expect_equal(j_wide$data$n_unique_ids, 120L)

  syn_ri <- kit_sem_syntax(
    model = "riclpm",
    score_artifact_id_x = sa$data$score_artifact_id,
    score_artifact_id_y = sb$data$score_artifact_id,
    suffix_x = "_a",
    suffix_y = "_b",
    si = TRUE
  )
  expect_true(syn_ri$status %in% c("ok", "warning"))

  wide_ref <- resolve_artifact(j_wide$data$output_artifact_id)
  dat_wide <- read.csv(wide_ref$path)
  fit_ri <- suppressPackageStartupMessages(lavaan::sem(syn_ri$data$lavaan_syntax, data = dat_wide, estimator = "MLR", missing = "ml"))
  expect_true(lavaan::lavInspect(fit_ri, "converged"))
  expect_true(file.exists(file.path(tmp, "kit_repro_log.R")))
})

test_that("Engineering Kill Test 2+: Heavy tools leak 0 IDs and sanitize errors", {
  skip_if_not_installed("kits")
  tmp <- tempfile("kitmcp_priv_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  d_syn <- make_synthetic_long(n_id = 40L, waves = c("T1", "T2"), n_items = 5L, id_prefix = "SECRET_SYN_ID_")
  f_syn <- file.path(tmp, "priv_syn.csv")
  write.csv(d_syn, f_syn, row.names = FALSE)
  r_syn <- kit_score_wle(f_syn, id_col = "id", wave_col = "wave", items = sprintf("a%02d", 1:5), out_dir = tmp)
  expect_true(r_syn$status %in% c("ok", "warning"))
  json_syn <- as.character(toJSON(r_syn, auto_unbox = TRUE))
  expect_false(grepl("kit_wle_wide_", json_syn, fixed = TRUE))
  expect_false(grepl("SECRET_SYN_ID_0001", json_syn, fixed = TRUE))

  san <- kitmcp:::sanitize_error(simpleError("Join failed on baby_id=SECRET_ID_99887766"), code = "ERR_TEST", log_dir = tmp)
  expect_equal(san$status, "blocked")
  expect_false(grepl("SECRET_ID_99887766", as.character(toJSON(san, auto_unbox = TRUE)), fixed = TRUE))

  root <- find_workshop_root()
  if (!is.null(root) && file.exists(file.path(root, "data/demo_real/demo2460.sav")) && requireNamespace("haven", quietly = TRUE)) {
    old_root <- Sys.getenv("KITMCP_ROOT", unset = NA)
    Sys.setenv(KITMCP_ROOT = root)
    on.exit(if (is.na(old_root)) Sys.unsetenv("KITMCP_ROOT") else Sys.setenv(KITMCP_ROOT = old_root), add = TRUE)
    lan_items <- c(sprintf("lanA%02d", 1:6), sprintf("lanB%02d", 1:9), sprintf("lanC%02d", 1:9))
    r_lan <- kit_score_wle(file.path(root, "data/demo_real/demo2460.sav"), id_col = "baby_id", wave_col = "wave", items = lan_items, out_dir = tmp)
    expect_true(r_lan$status %in% c("ok", "warning"))
    json_out <- as.character(toJSON(r_lan, auto_unbox = TRUE))
    d24 <- haven::read_sav(file.path(root, "data/demo_real/demo24.sav"), n_max = 20)
    real_ids <- as.character(d24$baby_id)
    leaked <- vapply(real_ids, function(id) grepl(id, json_out, fixed = TRUE), logical(1))
    expect_false(any(leaked))
  }
})

test_that("Pure kits consistency (< 1e-8 vs kitsUI) and privacy-safe kit_plot PNG generation", {
  skip_if_not_installed("kits")
  skip_if_not_installed("ggplot2")
  tmp <- tempfile("kitmcp_kits_vs_ui_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  d_syn <- make_synthetic_long(n_id = 80L, waves = c("T1", "T2", "T3"), n_items = 6L)
  f_syn <- file.path(tmp, "syn_plot.csv")
  write.csv(d_syn, f_syn, row.names = FALSE)
  a_items <- sprintf("a%02d", 1:6)

  sa <- kit_score_wle(f_syn, id_col = "id", wave_col = "wave", items = a_items, out_dir = tmp)
  expect_true(sa$status %in% c("ok", "warning"))

  if (requireNamespace("kitsUI", quietly = TRUE)) {
    res_ui <- kitsUI:::kitsui_simple_run(kitsUI:::kitsui_simple_prepare(d_syn, id = "id", wave = "wave", items = a_items))
    rel_ui <- as.data.frame(res_ui$reliability)
    rel_ui <- rel_ui[order(rel_ui$time), ]
    rel_mcp <- sa$data$reliability[order(sa$data$reliability$time), ]

    expect_lt(max(abs(rel_mcp$ability_rel - rel_ui$ability_rel)), 1e-8)
    expect_lt(max(abs(rel_mcp$error_var - rel_ui$error_var)), 1e-8)
    expect_lt(max(abs(rel_mcp$floor - rel_ui$floor)), 1e-8)
    expect_lt(max(abs(rel_mcp$ceiling - rel_ui$ceiling)), 1e-8)
  }

  p1 <- kit_plot("trajectory", sa$data$score_artifact_id, out_dir = tmp)
  p2 <- kit_plot("ability_dist", sa$data$score_artifact_id, out_dir = tmp)
  p3 <- kit_plot("item_fit", sa$data$score_artifact_id, out_dir = tmp)
  expect_equal(p1$status, "ok")
  expect_equal(p2$status, "ok")
  expect_equal(p3$status, "ok")
  expect_true(file.exists(p1$data$plot_path))
  expect_true(file.exists(p2$data$plot_path))
  expect_true(file.exists(p3$data$plot_path))
  expect_true(grepl("kit_plot_trajectory", p1$provenance_footer, fixed = TRUE))
  expect_true(grepl("\\.R\\]\\(file:///", p1$provenance_footer))
  expect_true(grepl("\\.png\\]\\(file:///", p1$provenance_footer))
  expect_false(grepl("github.com", p1$provenance_footer, fixed = TRUE))
})
