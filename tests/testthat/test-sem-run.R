library(testthat)
library(kitmcp)

test_that("kit_sem_run fits CFA/SEM/LGM with token-minimal key-parameter filtering, rmsea_ci, and saves full CSV", {
  skip_if_not_installed("lavaan")

  tmp <- tempfile("kitmcp_semrun_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  old_root <- Sys.getenv("KITMCP_ROOT", unset = NA_character_)
  on.exit({
    if (is.na(old_root)) Sys.unsetenv("KITMCP_ROOT") else Sys.setenv(KITMCP_ROOT = old_root)
  }, add = TRUE)
  Sys.setenv(KITMCP_ROOT = tmp)

  set.seed(2026)
  N <- 400L
  f1 <- rnorm(N)
  f2 <- 0.5 * f1 + rnorm(N, 0, sqrt(0.75))
  f3 <- 0.4 * f1 + 0.4 * f2 + rnorm(N, 0, sqrt(0.5))
  d <- data.frame(id = sprintf("S%04d", seq_len(N)), stringsAsFactors = FALSE)
  for (k in 1:6)  d[[sprintf("x%02d", k)]] <- round(0.7 * f1 + rnorm(N, 0, 0.7), 3)
  for (k in 7:12) d[[sprintf("x%02d", k)]] <- round(0.7 * f2 + rnorm(N, 0, 0.7), 3)
  for (k in 13:18) d[[sprintf("x%02d", k)]] <- round(0.7 * f3 + rnorm(N, 0, 0.7), 3)
  icpt <- rnorm(N, 0, 1)
  slp <- 0.3 * icpt + rnorm(N, 0.5, 0.5)
  for (w in 1:4) d[[sprintf("y_t%d", w)]] <- round(icpt + (w - 1) * slp + rnorm(N, 0, 0.5), 3)

  csv_path <- file.path(tmp, "sem_bench.csv")
  write.csv(d, csv_path, row.names = FALSE)

  syn_cfa <- paste(
    "F1 =~ x01 + x02 + x03 + x04 + x05 + x06",
    "F2 =~ x07 + x08 + x09 + x10 + x11 + x12",
    "F3 =~ x13 + x14 + x15 + x16 + x17 + x18",
    sep = "\n"
  )
  syn_sem <- paste(syn_cfa, "F2 ~ F1", "F3 ~ F1 + F2", sep = "\n")
  syn_lgm <- "i =~ 1*y_t1 + 1*y_t2 + 1*y_t3 + 1*y_t4\ns =~ 0*y_t1 + 1*y_t2 + 2*y_t3 + 3*y_t4\ni ~ 1\ns ~ 1\ny_t1 ~ 0*1\ny_t2 ~ 0*1\ny_t3 ~ 0*1\ny_t4 ~ 0*1"

  res <- kit_sem_run(
    artifact_id_or_path = csv_path,
    models = list(
      list(name = "01_CFA", syntax = syn_cfa),
      list(name = "02_SEM", syntax = syn_sem),
      list(name = "03_LGM", syntax = syn_lgm)
    ),
    estimator = "MLR",
    missing = "fiml",
    out_dir = tmp
  )

  expect_true(res$status %in% c("ok", "warning"))
  expect_equal(res$data$n_models, 3L)
  expect_true(res$data$n_omitted_nuisance_params > 100L)
  expect_true(file.exists(res$data$full_params_csv))
  expect_true(grepl("rmsea_ci", res$data$summary_table_md, fixed = TRUE))
  expect_true(grepl("i (mean)", res$data$summary_table_md, fixed = TRUE))
  expect_true(grepl("s (mean)", res$data$summary_table_md, fixed = TRUE))
  expect_true(grepl("Factor Loadings Summary", res$data$summary_table_md, fixed = TRUE))
  expect_true(grepl("kit_sem_run", res$provenance_footer, fixed = TRUE))

  # Token budget check: full MCP JSON payload for 3 models stays compact (< 1,200 tokens)
  payload_bytes <- nchar(as.character(jsonlite::toJSON(res, auto_unbox = TRUE)), type = "bytes")
  est_tokens <- ceiling(payload_bytes / 4)
  expect_lt(est_tokens, 1200)
})

test_that("kit_sem_run preserves mediation indirect effects, LBM free basis loadings, and RI-CLPM cross-lagged paths", {
  skip_if_not_installed("lavaan")

  tmp <- tempfile("kitmcp_sem_diverse_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  old_root <- Sys.getenv("KITMCP_ROOT", unset = NA_character_)
  on.exit({
    if (is.na(old_root)) Sys.unsetenv("KITMCP_ROOT") else Sys.setenv(KITMCP_ROOT = old_root)
  }, add = TRUE)
  Sys.setenv(KITMCP_ROOT = tmp)

  set.seed(123)
  N <- 400L
  X <- rnorm(N)
  M <- 0.5 * X + rnorm(N, 0, 0.8)
  Y <- 0.4 * M + 0.2 * X + rnorm(N, 0, 0.8)

  # 4-wave LBM + RI-CLPM synthetic data
  ri_a <- rnorm(N, 0, 0.8); ri_b <- 0.4 * ri_a + rnorm(N, 0, 0.7)
  wa <- matrix(0, N, 4); wb <- matrix(0, N, 4)
  wa[, 1] <- rnorm(N, 0, 0.6); wb[, 1] <- 0.3 * wa[, 1] + rnorm(N, 0, 0.6)
  for (t in 2:4) {
    wa[, t] <- 0.4 * wa[, t - 1] + 0.2 * wb[, t - 1] + rnorm(N, 0, 0.5)
    wb[, t] <- 0.4 * wb[, t - 1] + 0.25 * wa[, t - 1] + rnorm(N, 0, 0.5)
  }
  ic <- rnorm(N, 0, 0.9); sl <- 0.2 * ic + rnorm(N, 0.8, 0.4)
  lbm_w <- c(0, 0.35, 0.75, 1.0)
  d <- data.frame(
    id = sprintf("ID%03d", seq_len(N)),
    X = X, M = M, Y = Y,
    a1 = ri_a + wa[, 1] + rnorm(N, 0, 0.3),
    a2 = ri_a + wa[, 2] + rnorm(N, 0, 0.3),
    a3 = ri_a + wa[, 3] + rnorm(N, 0, 0.3),
    a4 = ri_a + wa[, 4] + rnorm(N, 0, 0.3),
    b1 = ri_b + wb[, 1] + rnorm(N, 0, 0.3),
    b2 = ri_b + wb[, 2] + rnorm(N, 0, 0.3),
    b3 = ri_b + wb[, 3] + rnorm(N, 0, 0.3),
    b4 = ri_b + wb[, 4] + rnorm(N, 0, 0.3),
    g1 = ic + lbm_w[1] * sl + rnorm(N, 0, 0.4),
    g2 = ic + lbm_w[2] * sl + rnorm(N, 0, 0.4),
    g3 = ic + lbm_w[3] * sl + rnorm(N, 0, 0.4),
    g4 = ic + lbm_w[4] * sl + rnorm(N, 0, 0.4),
    stringsAsFactors = FALSE
  )
  csv_path <- file.path(tmp, "diverse.csv")
  write.csv(d, csv_path, row.names = FALSE)

  # 1. Very simple observed-only mediation model compared alongside an unlabeled model
  # (regression test: labeled vs unlabeled lavaan parameterEstimates differ in 'label' column)
  syn_med <- "M ~ a*X\nY ~ b*M + c*X\nind := a*b\ntotal := c + a*b"
  syn_unlab <- "M ~ X\nY ~ M + X"
  r_med <- kit_sem_run(
    csv_path,
    list(list(name = "Mediation", syntax = syn_med), list(name = "Unlabeled", syntax = syn_unlab)),
    out_dir = tmp
  )
  expect_equal(r_med$status, "ok")
  expect_equal(r_med$data$n_models, 2L)
  expect_true(grepl("ind := a*b", r_med$data$summary_table_md, fixed = TRUE))
  expect_true(grepl("total:=c+a*b", gsub(" ", "", r_med$data$summary_table_md), fixed = TRUE))

  # 2. LBM with SI error correction (free basis loadings s =~ g2, s =~ g3 MUST appear!)
  syn_lbm <- paste(
    "i =~ 1*g1 + 1*g2 + 1*g3 + 1*g4",
    "s =~ 0*g1 + g2 + g3 + 1*g4",
    "i ~ 1", "s ~ 1",
    "g1 ~ 0*1", "g2 ~ 0*1", "g3 ~ 0*1", "g4 ~ 0*1",
    "g1 ~~ 0.12*g1", "g2 ~~ 0.12*g2", "g3 ~~ 0.12*g3", "g4 ~~ 0.12*g4",
    sep = "\n"
  )
  r_lbm <- kit_sem_run(csv_path, list(list(name = "LBM_SI", syntax = syn_lbm)), out_dir = tmp)
  expect_true(r_lbm$status %in% c("ok", "warning"))
  expect_true(grepl("s =~ g2", r_lbm$data$summary_table_md, fixed = TRUE))
  expect_true(grepl("s =~ g3", r_lbm$data$summary_table_md, fixed = TRUE))
  expect_false(any(grepl("Low standardized loading", r_lbm$warnings, fixed = TRUE)))

  # 3. Complex 4-wave RI-CLPM
  syn_ri <- paste(
    "RI_a =~ 1*a1 + 1*a2 + 1*a3 + 1*a4",
    "RI_b =~ 1*b1 + 1*b2 + 1*b3 + 1*b4",
    "wa1 =~ 1*a1; wa2 =~ 1*a2; wa3 =~ 1*a3; wa4 =~ 1*a4",
    "wb1 =~ 1*b1; wb2 =~ 1*b2; wb3 =~ 1*b3; wb4 =~ 1*b4",
    "a1 ~~ 0*a1; a2 ~~ 0*a2; a3 ~~ 0*a3; a4 ~~ 0*a4",
    "b1 ~~ 0*b1; b2 ~~ 0*b2; b3 ~~ 0*b3; b4 ~~ 0*b4",
    "wa2 ~ wa1 + wb1; wa3 ~ wa2 + wb2; wa4 ~ wa3 + wb3",
    "wb2 ~ wb1 + wa1; wb3 ~ wb2 + wa2; wb4 ~ wb3 + wa3",
    "RI_a ~~ RI_b",
    "wa1 ~~ wb1; wa2 ~~ wb2; wa3 ~~ wb3; wa4 ~~ wb4",
    "RI_a ~~ 0*wa1; RI_a ~~ 0*wb1; RI_b ~~ 0*wa1; RI_b ~~ 0*wb1",
    sep = "\n"
  )
  r_ri <- kit_sem_run(csv_path, list(list(name = "RICLPM", syntax = syn_ri)), out_dir = tmp)
  expect_true(r_ri$status %in% c("ok", "warning"))
  expect_true(grepl("RI_a ~~ RI_b", r_ri$data$summary_table_md, fixed = TRUE))
  expect_true(grepl("wb2 ~ wa1", r_ri$data$summary_table_md, fixed = TRUE))
  expect_true(grepl("wa2 ~ wb1", r_ri$data$summary_table_md, fixed = TRUE))
})

test_that("kit_sem_run is registered in MCP tool specs", {
  specs <- kitmcp:::kit_mcp_tool_specs()
  tool_names <- vapply(specs, function(s) s$name, character(1))
  expect_true("kit_sem_run" %in% tool_names)
})
