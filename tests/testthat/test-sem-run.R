library(testthat)
library(kitmcp)

test_that("kit_sem_run fits CFA/SEM/LGM with token-minimal key-parameter filtering and saves full CSV", {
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
  syn_lgm <- "i =~ 1*y_t1 + 1*y_t2 + 1*y_t3 + 1*y_t4\ns =~ 0*y_t1 + 1*y_t2 + 2*y_t3 + 3*y_t4"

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
  expect_true(grepl("Fit Indices", res$data$summary_table_md, fixed = TRUE))
  expect_true(grepl("Factor Loadings Summary", res$data$summary_table_md, fixed = TRUE))
  expect_true(grepl("kit_sem_run", res$provenance_footer, fixed = TRUE))

  # Token budget check: full MCP JSON payload for 3 models (18-item CFA + SEM + LGM) must stay compact (< 1,200 tokens)
  payload_bytes <- nchar(as.character(jsonlite::toJSON(res, auto_unbox = TRUE)), type = "bytes")
  est_tokens <- ceiling(payload_bytes / 4)
  expect_lt(est_tokens, 1200)
})

test_that("kit_sem_run is registered in MCP tool specs", {
  specs <- kitmcp:::kit_mcp_tool_specs()
  tool_names <- vapply(specs, function(s) s$name, character(1))
  expect_true("kit_sem_run" %in% tool_names)
})
