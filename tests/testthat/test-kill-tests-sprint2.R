library(testthat)
library(jsonlite)

root <- "C:/Users/User/Documents/ClaudePlayWin/lab20261207-kit-workshop"
.libPaths(c(file.path(root, "rlib"), .libPaths()))
for (f in list.files(file.path(root, "kitmcp/R"), pattern = "[.]R$", full.names = TRUE)) {
  source(f)
}

test_that("Science Kill Test 2: Degenerate CML, disconnected waves, and real item_fit flags", {
  tmp <- tempfile("kitmcp_t2_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  # (a) Constant item (< 2 categories) -> blocked
  d_const <- data.frame(id = sprintf("P%03d", 1:50), wave = "T1", a01 = 1L, a02 = sample(1:4, 50, TRUE), a03 = sample(1:4, 50, TRUE))
  f_const <- file.path(tmp, "const.csv")
  write.csv(d_const, f_const, row.names = FALSE)
  r_const <- kit_score_wle(f_const, items = c("a01", "a02", "a03"), out_dir = tmp)
  expect_equal(r_const$status, "blocked")
  expect_null(r_const$data$score_artifact_id)

  # (b) Disconnected multi-wave design (0 shared anchors) -> blocked
  d_disc <- rbind(
    data.frame(id = sprintf("P%03d", 1:50), wave = "T1", a01 = sample(1:4, 50, TRUE), a02 = sample(1:4, 50, TRUE), a03 = NA_integer_, a04 = NA_integer_),
    data.frame(id = sprintf("P%03d", 1:50), wave = "T2", a01 = NA_integer_, a02 = NA_integer_, a03 = sample(1:4, 50, TRUE), a04 = sample(1:4, 50, TRUE))
  )
  f_disc <- file.path(tmp, "disc.csv")
  write.csv(d_disc, f_disc, row.names = FALSE)
  r_disc <- kit_score_wle(f_disc, items = c("a01", "a02", "a03", "a04"), out_dir = tmp)
  expect_equal(r_disc$status, "blocked")
  expect_null(r_disc$data$score_artifact_id)

  # (c) Real demo2460 emotion 11 items triggers item_fit warning (socA10, socB06 underfit)
  emo_items <- c("socA08", "socA09", "socA10", "socB06", "socB10", "socB11", "socB12", "socC11", "socC12", "socC13", "socC18")
  r_emo <- kit_score_wle(file.path(root, "data/demo_real/demo2460.sav"), id_col = "baby_id", wave_col = "wave", items = emo_items, out_dir = tmp)
  expect_equal(r_emo$status, "warning")
  expect_true(length(r_emo$data$psychometric_flags$item_fit) > 0L)
  expect_true(any(grepl("socA10|socB06", r_emo$data$psychometric_flags$item_fit)))
})

test_that("Science Kill Test 4: End-to-end sim_t1..4 -> join -> score_wle -> sem_syntax matches answer card", {
  tmp <- tempfile("kitmcp_e2e_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  sim_files <- file.path(root, "data", sprintf("sim_t%d.csv", 1:4))

  # (a) kit_convert_file blocks residual 7777/9999 when recode_missing = FALSE & max_valid = 5
  r_unclean <- kit_convert_file(sim_files[1], out_format = "csv", recode_missing = FALSE, max_valid = 5, out_dir = tmp)
  expect_equal(r_unclean$status, "blocked")
  r_clean <- kit_convert_file(sim_files[1], out_format = "csv", recode_missing = TRUE, max_valid = 5, out_dir = tmp)
  expect_equal(r_clean$status, "ok")
  expect_true(sum(unlist(r_clean$data$missing_code_audit)) > 0L)

  # (b) kit_join_prepare blocks duplicate IDs
  d_dup <- read.csv(sim_files[1])
  d_dup <- rbind(d_dup, d_dup[1, ])
  f_dup <- file.path(tmp, "dup_t1.csv")
  write.csv(d_dup, f_dup, row.names = FALSE)
  r_dup <- kit_join_prepare(c(f_dup, sim_files[2]), waves = c("T1", "T2"), mode = "wide", out_dir = tmp)
  expect_equal(r_dup$status, "blocked")
  expect_null(r_dup$data$output_artifact_id)

  # (c) Clean long stacks for A and B -> kitsUI WLE -> wide join -> RI-CLPM SI via score_artifact_id
  a_items <- sprintf("a%02d", 1:15)
  b_items <- sprintf("b%02d", 1:12)

  ja <- kit_join_prepare(sim_files, waves = c("T1", "T2", "T3", "T4"), id_col = "id", keep_cols = a_items, mode = "long", out_dir = tmp)
  jb <- kit_join_prepare(sim_files, waves = c("T1", "T2", "T3", "T4"), id_col = "id", keep_cols = b_items, mode = "long", out_dir = tmp)
  expect_equal(ja$status, "ok")
  expect_equal(jb$status, "ok")

  sa <- kit_score_wle(ja$data$output_artifact_id, id_col = "id", wave_col = "wave", items = a_items, out_dir = tmp)
  sb <- kit_score_wle(jb$data$output_artifact_id, id_col = "id", wave_col = "wave", items = b_items, out_dir = tmp)
  expect_equal(sa$status, "ok")
  expect_equal(sb$status, "ok")

  j_wide <- kit_join_prepare(
    files = c(sa$data$score_artifact_id, sb$data$score_artifact_id),
    waves = c("a", "b"),
    id_col = "id",
    mode = "wide",
    join_type = "full",
    out_dir = tmp
  )
  expect_equal(j_wide$status, "ok")
  expect_equal(j_wide$data$n_unique_ids, 1000L)

  syn_ri <- kit_sem_syntax(
    model = "riclpm",
    score_artifact_id_x = sa$data$score_artifact_id,
    score_artifact_id_y = sb$data$score_artifact_id,
    suffix_x = "_a",
    suffix_y = "_b",
    si = TRUE
  )
  expect_equal(syn_ri$status, "ok")

  wide_ref <- resolve_artifact(j_wide$data$output_artifact_id)
  dat_wide <- read.csv(wide_ref$path)
  fit_ri <- suppressPackageStartupMessages(lavaan::sem(syn_ri$data$lavaan_syntax, data = dat_wide, estimator = "MLR", missing = "ml"))
  fm <- lavaan::fitMeasures(fit_ri, c("df", "cfi.scaled"))
  expect_equal(as.numeric(fm["df"]), 9)
  expect_equal(round(as.numeric(fm["cfi.scaled"]), 3), 0.999)

  # Repro log exists
  expect_true(file.exists(file.path(tmp, "kit_repro_log.R")))
})

test_that("Engineering Kill Test 2+: Heavy tools leak 0 baby_ids and sanitize errors", {
  tmp <- tempfile("kitmcp_priv_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  lan_items <- c(sprintf("lanA%02d", 1:6), sprintf("lanB%02d", 1:9), sprintf("lanC%02d", 1:9))
  r_lan <- kit_score_wle(file.path(root, "data/demo_real/demo2460.sav"), id_col = "baby_id", wave_col = "wave", items = lan_items, out_dir = tmp)
  expect_true(r_lan$status %in% c("ok", "warning"))

  json_out <- as.character(toJSON(r_lan, auto_unbox = TRUE))
  # Verify no physical file path leaked in data (only opaque score_artifact_id)
  expect_false(grepl("kit_wle_wide_", json_out, fixed = TRUE))

  # Verify 0 real baby_ids leaked
  d24 <- haven::read_sav(file.path(root, "data/demo_real/demo24.sav"), n_max = 20)
  real_ids <- as.character(d24$baby_id)
  leaked <- vapply(real_ids, function(id) grepl(id, json_out, fixed = TRUE), logical(1))
  expect_false(any(leaked))

  # Verify Error Sanitizer hides sensitive IDs inside R error messages
  fake_err <- simpleError("Join failed on baby_id=SECRET_ID_99887766")
  san <- sanitize_error(fake_err, code = "ERR_TEST", log_dir = tmp)
  expect_equal(san$status, "blocked")
  expect_false(grepl("SECRET_ID_99887766", as.character(toJSON(san, auto_unbox = TRUE)), fixed = TRUE))
})

test_that("Pure kits consistency (< 1e-8 vs kitsUI) and privacy-safe kit_plot PNG generation", {
  tmp <- tempfile("kitmcp_kits_vs_ui_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  d <- read.csv(file.path(root, "data/sim_a_long.csv"))
  a_items <- sprintf("a%02d", 1:15)

  # Run pure kits via kit_score_wle
  sa <- kit_score_wle(file.path(root, "data/sim_a_long.csv"), id_col = "id", wave_col = "wave", items = a_items, out_dir = tmp)
  expect_equal(sa$status, "ok")

  # Compare against kitsUI baseline (only in test!)
  res_ui <- kitsUI:::kitsui_simple_run(kitsUI:::kitsui_simple_prepare(d, id = "id", wave = "wave", items = a_items))
  rel_ui <- as.data.frame(res_ui$reliability)
  rel_ui <- rel_ui[order(rel_ui$time), ]
  rel_mcp <- sa$data$reliability[order(sa$data$reliability$time), ]

  expect_lt(max(abs(rel_mcp$ability_rel - rel_ui$ability_rel)), 1e-8)
  expect_lt(max(abs(rel_mcp$error_var - rel_ui$error_var)), 1e-8)
  expect_lt(max(abs(rel_mcp$floor - rel_ui$floor)), 1e-8)
  expect_lt(max(abs(rel_mcp$ceiling - rel_ui$ceiling)), 1e-8)

  # Test privacy-safe aggregate plots
  for (pk in c("trajectory", "ability_dist", "item_fit")) {
    gp <- kit_plot(pk, score_artifact_id = sa$data$score_artifact_id, out_dir = tmp)
    expect_equal(gp$status, "ok")
    expect_true(file.exists(gp$data$plot_path))
    expect_gt(file.info(gp$data$plot_path)$size, 5000)
  }
})
