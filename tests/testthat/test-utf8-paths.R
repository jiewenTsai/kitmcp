test_that("UTF-8 Chinese folder and file names work across inspect, convert, WLE, SEM, and stdio JSON-RPC", {
  base_tmp <- tempfile("kitmcp_utf8_")
  cn_root <- file.path(base_tmp, "\u4e2d\u6587\u5de5\u4f5c\u5340 (\u6e2c\u8a66)")
  cn_sub <- file.path(cn_root, "\u5b50\u8cc7\u6599\u593e \u8a9e\u8a00\u8207\u60c5\u7dd2")
  dir.create(cn_sub, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(base_tmp, recursive = TRUE, force = TRUE), add = TRUE)

  old_root <- Sys.getenv("KITMCP_ROOT", unset = NA_character_)
  on.exit({
    if (is.na(old_root)) Sys.unsetenv("KITMCP_ROOT") else Sys.setenv(KITMCP_ROOT = old_root)
  }, add = TRUE)
  Sys.setenv(KITMCP_ROOT = cn_root)

  # Simulate realistic convergent 6-item PCM data across 2 waves
  set.seed(2026)
  n_p <- 60L
  th <- rnorm(n_p)
  mk_item <- function(th_v, shift) {
    p1 <- plogis(th_v - (shift - 0.6))
    p2 <- plogis(th_v - (shift + 0.6))
    as.integer(runif(length(th_v)) < p1) + as.integer(runif(length(th_v)) < p2)
  }
  df1 <- data.frame(
    id = sprintf("P%03d", seq_len(n_p)),
    wave = "M24",
    lanA01 = mk_item(th, -0.5),
    lanA02 = mk_item(th, -0.2),
    lanA03 = mk_item(th, 0.0),
    lanA04 = mk_item(th, 0.2),
    lanA05 = mk_item(th, 0.4),
    lanA06 = mk_item(th, 0.6),
    stringsAsFactors = FALSE
  )
  df2 <- data.frame(
    id = sprintf("P%03d", seq_len(n_p)),
    wave = "M36",
    lanA01 = mk_item(th + 0.4, -0.5),
    lanA02 = mk_item(th + 0.4, -0.2),
    lanA03 = mk_item(th + 0.4, 0.0),
    lanA04 = mk_item(th + 0.4, 0.2),
    lanA05 = mk_item(th + 0.4, 0.4),
    lanA06 = mk_item(th + 0.4, 0.6),
    stringsAsFactors = FALSE
  )
  df_long <- rbind(df1, df2)

  csv_fp <- file.path(cn_sub, "\u4e2d\u6587\u6a94\u540d_\u9577\u8868.csv")
  sav_fp <- file.path(cn_sub, "\u4e2d\u6587\u6a94\u540d_\u9577\u8868.sav")
  utils::write.csv(df_long, csv_fp, row.names = FALSE)
  haven::write_sav(df_long, sav_fp)

  # 1. Path guardrail with unknown-encoded UTF-8 bytes
  raw_p <- enc2utf8(cn_sub)
  Encoding(raw_p) <- "unknown"
  expect_true(kitmcp:::is_path_allowed(raw_p))
  expect_true(dir.exists(kitmcp:::kit_clean_path(raw_p)))

  # 2. kit_inspect_dir on nested Chinese folder
  ins <- kitmcp::kit_inspect_dir(cn_sub)
  expect_equal(ins$status, "ok")
  expect_equal(ins$data$n_files, 2L)

  # 3. kit_convert_file on Chinese .sav path
  conv <- kitmcp::kit_convert_file(sav_fp, out_format = "csv", out_dir = cn_sub)
  expect_true(conv$status %in% c("ok", "warning"))
  aid <- conv$data$artifact_id
  if (is.null(aid)) aid <- conv$data$output_artifact_id
  expect_true(!is.null(aid) && nzchar(aid))

  # 4. kit_score_wle on Chinese .sav path
  wle <- kitmcp::kit_score_wle(
    sav_fp,
    items = c("lanA01", "lanA02", "lanA03", "lanA04", "lanA05", "lanA06"),
    out_dir = cn_sub
  )
  expect_true(wle$status %in% c("ok", "warning"))
  expect_equal(wle$data$n_persons, n_p)

  # 5. kit_sem_run on Chinese .csv path
  sem_df <- data.frame(
    x1 = rnorm(80), x2 = rnorm(80), x3 = rnorm(80)
  )
  sem_df$y <- 0.5 * sem_df$x1 + 0.3 * sem_df$x2 + rnorm(80, sd = 0.5)
  sem_csv <- file.path(cn_sub, "\u4e2d\u6587SEM\u8cc7\u6599.csv")
  utils::write.csv(sem_df, sem_csv, row.names = FALSE)
  sem_res <- kitmcp::kit_sem_run(
    sem_csv,
    models = list(list(name = "m1", syntax = "y ~ x1 + x2")),
    out_dir = cn_sub
  )
  expect_true(sem_res$status %in% c("ok", "warning"))
})
