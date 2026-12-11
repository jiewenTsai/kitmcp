# Windows computer-lab regressions: server started in a system folder, several workspace
# folders, readable permission errors, config writes that cannot fail the installer, and the
# package library baked into the MCP entry (Rscript --vanilla skips ~/.Renviron).

with_root <- function(value, code) {
  old <- Sys.getenv("KITMCP_ROOT", unset = NA_character_)
  on.exit(if (is.na(old)) Sys.unsetenv("KITMCP_ROOT") else Sys.setenv(KITMCP_ROOT = old), add = TRUE)
  if (is.na(value)) Sys.unsetenv("KITMCP_ROOT") else Sys.setenv(KITMCP_ROOT = value)
  force(code)
}

test_that("system and app folders are not used as the workspace", {
  expect_true(kitmcp:::kit_is_system_dir(R.home()))
  expect_true(kitmcp:::kit_is_system_dir(file.path(R.home(), "bin")))
  expect_true(kitmcp:::kit_is_system_dir("/"))
  expect_false(kitmcp:::kit_is_system_dir(tempdir()))
})

test_that("a server started in R's own folder falls back to the home folder", {
  old_wd <- setwd(R.home())
  on.exit(setwd(old_wd), add = TRUE)
  with_root(NA_character_, {
    roots <- kitmcp:::kit_workspace_roots()
    expect_identical(roots, kitmcp:::kit_user_home())
    home_file <- file.path(kitmcp:::kit_user_home(), "kit_data.csv")
    expect_true(kitmcp:::is_path_allowed(home_file, allow_artifact_dir = FALSE))
  })
})

test_that("a normal working folder is still the workspace", {
  tmp <- tempfile("kitws_")
  dir.create(tmp)
  old_wd <- setwd(tmp)
  on.exit({ setwd(old_wd); unlink(tmp, recursive = TRUE) }, add = TRUE)
  with_root(NA_character_, {
    expect_identical(kitmcp:::kit_workspace_roots(), kitmcp:::kit_clean_path(tmp))
  })
})

test_that("KITMCP_ROOT may list several folders", {
  a <- tempfile("kitA_"); b <- tempfile("kitB_"); c <- tempfile("kitC_")
  dir.create(a); dir.create(b); dir.create(c)
  on.exit(unlink(c(a, b, c), recursive = TRUE), add = TRUE)
  with_root(paste(a, b, sep = .Platform$path.sep), {
    expect_length(kitmcp:::kit_workspace_roots(), 2L)
    expect_true(kitmcp:::is_path_allowed(file.path(a, "x.csv"), allow_artifact_dir = FALSE))
    expect_true(kitmcp:::is_path_allowed(file.path(b, "y.csv"), allow_artifact_dir = FALSE))
    expect_false(kitmcp:::is_path_allowed(file.path(c, "z.csv"), allow_artifact_dir = FALSE))
  })
})

test_that("blocked workspace messages say which folders are allowed and how to fix it", {
  a <- tempfile("kitA_"); dir.create(a)
  on.exit(unlink(a, recursive = TRUE), add = TRUE)
  with_root(a, {
    msg <- kitmcp:::kit_outside_reason("Path is outside the allowed workspace directory.")
    expect_match(msg, basename(a), fixed = TRUE)
    expect_match(msg, "kit_mcp_register(workspace", fixed = TRUE)
  })
})

test_that("permission and lock errors get a fixed code and hint, never the raw message", {
  res <- kitmcp:::sanitize_error(simpleError("cannot open file 'C:/secret/S001.csv': Permission denied"))
  expect_identical(res$data$error_code, "ERR_PERMISSION")
  expect_false(grepl("S001", paste(res$blocked_reasons, collapse = " ")))
  res2 <- kitmcp:::sanitize_error(simpleError("The process cannot access the file because it is being used by another process"))
  expect_identical(res2$data$error_code, "ERR_FILE_LOCKED")
  res3 <- kitmcp:::sanitize_error(simpleError("This program is blocked by group policy."))
  expect_identical(res3$data$error_code, "ERR_POLICY_BLOCKED")
  res4 <- kitmcp:::sanitize_error(simpleError("something odd"))
  expect_identical(res4$data$error_code, "ERR_INTERNAL")
})

test_that("a config that cannot be written does not stop registration", {
  skip_on_os("windows") # chmod does not make a folder read-only on Windows
  skip_if(identical(Sys.info()[["user"]], "root"))
  ro <- tempfile("kitro_")
  dir.create(ro)
  Sys.chmod(ro, "0555")
  on.exit({ Sys.chmod(ro, "0755"); unlink(ro, recursive = TRUE) }, add = TRUE)
  ok <- kitmcp:::ktv_atomic_write("{}", file.path(ro, "cfg.json"))
  expect_false(isTRUE(ok))
  expect_true(nzchar(attr(ok, "error")))

  res <- kitmcp::kit_mcp_register(
    clients = "cursor",
    config_paths = list(cursor = file.path(ro, "mcp.json")),
    install_rules = FALSE, prefer = "current"
  )
  expect_identical(res$details$action, "write_failed")
  expect_true(any(grepl("kit_mcp_register", res$warnings, fixed = TRUE)))
})

test_that("the MCP entry carries the package library of this R session", {
  tmp <- tempfile("kitcfg_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  cfg <- file.path(tmp, "mcp.json")
  res <- kitmcp::kit_mcp_register(
    clients = "cursor", config_paths = list(cursor = cfg),
    install_rules = FALSE, prefer = "current"
  )
  expect_identical(res$details$action, "registered")
  obj <- jsonlite::fromJSON(cfg, simplifyVector = FALSE)
  expr <- obj$mcpServers$kitmcp$args[[4L]]
  kit_lib <- normalizePath(dirname(system.file(package = "kitmcp")), winslash = "/", mustWork = FALSE)
  if (!kit_lib %in% normalizePath(c(.Library, .Library.site), winslash = "/", mustWork = FALSE)) {
    expect_match(expr, kit_lib, fixed = TRUE)
  }
  expect_match(expr, "kitmcp::kit_mcp_serve()", fixed = TRUE)
  expect_true(file.exists(obj$mcpServers$kitmcp$command))
})

test_that("kit_mcp_doctor reports the workspace", {
  doc <- kitmcp::kit_mcp_doctor(probe_r = FALSE)
  expect_true(length(doc$workspace_roots) >= 1L)
  expect_true(is.character(unclass(doc$workspace_warnings)))
})
