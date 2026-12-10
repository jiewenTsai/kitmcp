library(testthat)
library(kitmcp)

test_that("3-tier package registry contains core and all approved optional packages", {
  core <- kit_core_packages()
  opt <- kit_optional_packages()
  all_allowed <- kit_allowed_packages(include_optional = TRUE)
  core_only <- kit_allowed_packages(include_optional = FALSE)

  expect_true(all(c("kits", "lavaan", "ggplot2", "haven", "base") %in% core))
  expect_equal(core, core_only)

  expected_opt <- c(
    "lme4", "lmerTest", "glmmTMB",
    "survey", "mice",
    "semTools", "tidySEM", "mxsem",
    "mclust", "tidyLPA", "poLCA",
    "emmeans", "broom", "broom.mixed", "performance",
    "effectsize", "report", "parameters", "lavaanExtra", "flextable",
    "mgcv", "RTMB",
    "rstan", "cmdstanr", "brms", "rjags", "R2jags",
    "mirt", "TAM", "psychotools", "dexter", "eRm", "cNORM"
  )
  expect_true(all(expected_opt %in% opt$package))
  expect_true(all(expected_opt %in% all_allowed))
  expect_false("ltm" %in% all_allowed)
})

test_that("kit_check_packages normalizes jags/r2jags aliases and separates tiers", {
  res <- kit_check_packages(c("kits", "jags", "r2jags"))
  expect_true("rjags" %in% res$data$packages)
  expect_true("R2jags" %in% res$data$packages)
  expect_equal(length(res$data$external_packages), 0L)
  expect_true(nzchar(res$data$summary_table_md))
})

test_that("kit_install_package enforces whitelist and explicit user consent", {
  # Unlisted external package is ALWAYS blocked even if user_confirmed = TRUE
  r_bad <- kit_install_package(c("nonexistentUnlistedPkgXYZ"), user_confirmed = TRUE, dry_run = TRUE)
  expect_equal(r_bad$status, "blocked")
  expect_true("nonexistentUnlistedPkgXYZ" %in% r_bad$data$unlisted_packages)

  # Already-installed core package returns ok with consent_required = FALSE
  r_core <- kit_install_package(c("stats"), user_confirmed = FALSE)
  expect_equal(r_core$status, "ok")
  expect_false(isTRUE(r_core$data$consent_required))
  expect_true("stats" %in% r_core$data$already_installed)

  # Find at least one optional package not installed on this machine (or test dry_run logic)
  opt_pkgs <- kit_optional_packages()$package
  uninstalled <- opt_pkgs[!vapply(opt_pkgs, function(p) nzchar(system.file(package = p)), logical(1))]
  if (length(uninstalled) > 0L) {
    target <- uninstalled[1L]
    r_ask <- kit_install_package(target, user_confirmed = FALSE)
    expect_equal(r_ask$status, "warning")
    expect_true(isTRUE(r_ask$data$consent_required))
    expect_true(target %in% r_ask$data$missing_packages)
    expect_true(grepl(target, r_ask$data$consent_prompt, fixed = TRUE))
    expect_true(nzchar(r_ask$reproducible_r_code))

    r_dry <- kit_install_package(target, user_confirmed = TRUE, dry_run = TRUE)
    expect_equal(r_dry$status, "ok")
    expect_true(isTRUE(r_dry$data$dry_run))
    expect_false(isTRUE(r_dry$data$consent_required))
  }

  # cmdstanr auto-includes stan-dev r-universe repo when missing
  if (!nzchar(system.file(package = "cmdstanr"))) {
    r_cs <- kit_install_package("cmdstanr", user_confirmed = FALSE)
    expect_true("https://stan-dev.r-universe.dev" %in% r_cs$data$repos)
  }
})

test_that("kit_install_package is registered in MCP tool specs and dispatch", {
  specs <- kitmcp:::kit_mcp_tool_specs()
  tool_names <- vapply(specs, function(s) s$name, character(1))
  expect_true("kit_install_package" %in% tool_names)

  r_disp <- kitmcp:::kit_mcp_dispatch("kit_install_package", list(packages = list("stats"), user_confirmed = FALSE))
  expect_equal(r_disp$status, "ok")
  expect_true(grepl("kit_install_package", r_disp$provenance_footer, fixed = TRUE))
  expect_true(grepl(paste0("kitmcp v", as.character(utils::packageVersion("kitmcp"))), r_disp$provenance_footer, fixed = TRUE))
  expect_true(grepl("\u672c\u6a5f kitmcp \u8a08\u7b97\u9a57\u8b49\uff0cAI \u8f14\u52a9\u6587\u5b57\u6574\u7406\uff0c\u7814\u7a76\u8005\u8ca0\u6700\u7d42\u8a6e\u91cb\u8cac\u4efb", r_disp$provenance_footer, fixed = TRUE))

  r_ovr <- kit_check_packages("ltm", allow_external = TRUE)
  expect_true(grepl("\u8b66\u8a9e\uff1a", r_ovr$provenance_footer, fixed = TRUE))
  expect_true(grepl("\u672c\u6a5f kitmcp \u8a08\u7b97\u9a57\u8b49", r_ovr$provenance_footer, fixed = TRUE))
})

test_that("kit_default_pkg_repos respects KITMCP_CRAN and cmdstanr r-universe", {
  old <- Sys.getenv("KITMCP_CRAN", unset = NA_character_)
  on.exit({
    if (is.na(old)) Sys.unsetenv("KITMCP_CRAN") else Sys.setenv(KITMCP_CRAN = old)
  }, add = TRUE)

  Sys.setenv(KITMCP_CRAN = "file:///tmp/offline_cran")
  r1 <- kitmcp:::kit_default_pkg_repos(c("lavaanExtra"))
  expect_equal(r1[1L], "file:///tmp/offline_cran")

  r2 <- kitmcp:::kit_default_pkg_repos(c("cmdstanr"))
  expect_equal(r2[1L], "https://stan-dev.r-universe.dev")
  expect_true("file:///tmp/offline_cran" %in% r2)
})

test_that("kit_diagnose_install_error classifies SSL, timeout, lock, and toolchain errors", {
  expect_true(grepl("SSL/TLS", kitmcp:::kit_diagnose_install_error("schannel: SEC_E_UNTRUSTED_ROOT"), fixed = TRUE))
  expect_true(grepl("timed out", kitmcp:::kit_diagnose_install_error("Operation timed out after 60s"), fixed = TRUE))
  expect_true(grepl("locked", kitmcp:::kit_diagnose_install_error("cannot remove prior installation"), fixed = TRUE))
  expect_true(grepl("Rtools", kitmcp:::kit_diagnose_install_error("compilation failed; Rtools required"), fixed = TRUE))
})

test_that("kit_install_env_vars enables openssl backend on Windows when CURL_CA_BUNDLE exists", {
  if (.Platform$OS.type == "windows") {
    tmp_ca <- tempfile(fileext = ".pem")
    writeLines("dummy", tmp_ca)
    on.exit(unlink(tmp_ca), add = TRUE)

    old_ca <- Sys.getenv("CURL_CA_BUNDLE", unset = NA_character_)
    old_bk <- Sys.getenv("CURL_SSL_BACKEND", unset = NA_character_)
    on.exit({
      if (is.na(old_ca)) Sys.unsetenv("CURL_CA_BUNDLE") else Sys.setenv(CURL_CA_BUNDLE = old_ca)
      if (is.na(old_bk)) Sys.unsetenv("CURL_SSL_BACKEND") else Sys.setenv(CURL_SSL_BACKEND = old_bk)
    }, add = TRUE)

    Sys.setenv(CURL_CA_BUNDLE = tmp_ca)
    Sys.unsetenv("CURL_SSL_BACKEND")
    ev <- kitmcp:::kit_install_env_vars()
    expect_equal(ev[["CURL_SSL_BACKEND"]], "openssl")
    expect_equal(ev[["R_LIBCURL_SSL_REVOKE_BEST_EFFORT"]], "TRUE")
  }
})
