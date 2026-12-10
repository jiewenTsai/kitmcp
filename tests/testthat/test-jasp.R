library(testthat)
library(kitmcp)

test_that("kit_export_jasp builds a valid .jasp archive with SQLite data and encoded SEM models", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  skip_if_not_installed("lavaan")

  tmp <- tempfile("kitmcp_jasp_test_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  old_root <- Sys.getenv("KITMCP_ROOT", unset = NA_character_)
  on.exit({
    if (is.na(old_root)) Sys.unsetenv("KITMCP_ROOT") else Sys.setenv(KITMCP_ROOT = old_root)
  }, add = TRUE)
  Sys.setenv(KITMCP_ROOT = tmp)

  set.seed(42)
  d <- data.frame(
    id = sprintf("P%03d", 1:40),
    y1 = rnorm(40, 0, 1),
    y2 = rnorm(40, 0.5, 1),
    y3 = rnorm(40, 1.0, 1),
    stringsAsFactors = FALSE
  )
  # Inject KIT missing code to verify recoding
  d$y2[1] <- 9999
  csv_path <- file.path(tmp, "sim_lgm.csv")
  write.csv(d, csv_path, row.names = FALSE)

  syn1 <- "i =~ 1*y1 + 1*y2 + 1*y3\ns =~ 0*y1 + 1*y2 + 2*y3"
  syn2 <- "i =~ 1*y1 + 1*y2 + 1*y3\ns =~ 0*y1 + y2 + 1*y3"
  out_jasp <- file.path(tmp, "test_out.jasp")

  res <- kit_export_jasp(
    artifact_id_or_path = csv_path,
    models = list(
      list(name = "01_LGM", syntax = syn1, analysis_title = "Growth Models"),
      list(name = "02_LBM", syntax = syn2, analysis_title = "Growth Models")
    ),
    out_path = out_jasp,
    estimator = "mlr",
    missing = "fiml",
    standardized = TRUE
  )

  expect_equal(res$status, "ok")
  expect_true(file.exists(out_jasp))
  expect_equal(res$data$n_rows, 40L)
  expect_equal(res$data$n_cols, 4L)
  expect_equal(res$data$n_analyses, 1L)
  expect_equal(res$data$n_models, 2L)
  expect_equal(res$data$n_missing_recoded, 1L)
  expect_true(grepl("kit_export_jasp", res$provenance_footer, fixed = TRUE))

  # Verify ZIP archive contents
  unzip_dir <- file.path(tmp, "unzipped")
  dir.create(unzip_dir)
  utils::unzip(out_jasp, exdir = unzip_dir)
  expect_true(all(file.exists(file.path(unzip_dir, c("manifest.json", "internal.sqlite", "analyses.json", "index.html")))))

  # Verify SQLite contents
  con <- DBI::dbConnect(RSQLite::SQLite(), file.path(unzip_dir, "internal.sqlite"))
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  cols_tbl <- DBI::dbReadTable(con, "Columns")
  ds_tbl <- DBI::dbReadTable(con, "DataSet_1")
  expect_equal(cols_tbl$name, c("id", "y1", "y2", "y3"))
  expect_equal(cols_tbl$columnType, c("nominal", "scale", "scale", "scale"))
  expect_equal(nrow(ds_tbl), 40L)
  expect_true(is.na(ds_tbl$Column_3[1]))

  # Verify analyses.json structure
  aj <- jsonlite::fromJSON(file.path(unzip_dir, "analyses.json"), simplifyVector = FALSE)
  expect_equal(length(aj$analyses), 1L)
  an0 <- aj$analyses[[1]]
  expect_equal(an0$title, "Growth Models")
  expect_equal(an0$options$estimator, "mlr")
  expect_equal(an0$options$naAction, "fiml")
  expect_true(isTRUE(an0$options$standardizedEstimate))
  expect_equal(length(an0$options$models), 2L)
  expect_true(grepl("JaspColumn_", an0$options$models[[1]]$syntax$model, fixed = TRUE))
})

test_that("kit_export_jasp blocks invalid syntax or missing variables", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  skip_if_not_installed("lavaan")

  tmp <- tempfile("kitmcp_jasp_bad_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  old_root <- Sys.getenv("KITMCP_ROOT", unset = NA_character_)
  on.exit({
    if (is.na(old_root)) Sys.unsetenv("KITMCP_ROOT") else Sys.setenv(KITMCP_ROOT = old_root)
  }, add = TRUE)
  Sys.setenv(KITMCP_ROOT = tmp)

  d <- data.frame(id = 1:20, y1 = rnorm(20), y2 = rnorm(20))
  csv_path <- file.path(tmp, "d.csv")
  write.csv(d, csv_path, row.names = FALSE)

  r_miss <- kit_export_jasp(csv_path, models = list(list(name = "M1", syntax = "y2 ~ y_nonexistent")))
  expect_equal(r_miss$status, "blocked")
  expect_true(grepl("y_nonexistent", r_miss$blocked_reasons[1], fixed = TRUE))

  r_est <- kit_export_jasp(csv_path, models = list(list(name = "M1", syntax = "y2 ~ y1")), estimator = "bogus_est")
  expect_equal(r_est$status, "blocked")
})

test_that("kit_export_jasp is registered in MCP tool specs", {
  specs <- kitmcp:::kit_mcp_tool_specs()
  tool_names <- vapply(specs, function(s) s$name, character(1))
  expect_true("kit_export_jasp" %in% tool_names)
})
