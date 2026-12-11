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

# ---- Tier-1 fixes from the adversarial review ----

test_that("Codex TOML escapes quotes once, so the file parses", {
  esc <- kitmcp:::ktv_toml_escape('a"b\\c')
  expect_identical(esc, 'a\\"b\\\\c')
  tmp <- tempfile("kitcodex_"); dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  cfg <- file.path(tmp, "config.toml")
  kitmcp::kit_mcp_register(clients = "codex", config_paths = list(codex = cfg),
                           install_rules = FALSE, prefer = "current")
  txt <- readLines(cfg)
  args_line <- grep("^args = ", txt, value = TRUE)
  expect_length(args_line, 1L)
  # every quote inside the -e string is escaped by exactly one backslash
  expect_false(grepl('\\\\\\\\"', args_line))
  if (nzchar(Sys.which("python3")) &&
      identical(suppressWarnings(system2("python3", c("-c", shQuote("import tomllib")), stdout = FALSE, stderr = FALSE)), 0L)) {
    rc <- system2("python3", c("-c", shQuote(sprintf("import tomllib;tomllib.load(open(%s,'rb'))", deparse(cfg)))))
    expect_identical(rc, 0L)
  }
})

test_that("only the system drive's root is a system folder", {
  skip_on_os(c("mac", "linux", "solaris"))
  expect_true(kitmcp:::kit_is_system_dir(paste0(Sys.getenv("SystemDrive", "C:"), "/")))
  expect_false(kitmcp:::kit_is_system_dir("D:/"))
  expect_false(kitmcp:::kit_is_system_dir("H:/"))
})

test_that("JSON configs keep other apps' numbers and nulls, and their permissions", {
  tmp <- tempfile("kitjson_"); dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  cfg <- file.path(tmp, "claude.json")
  writeLines('{"lastCost": 0.123456789, "tiny": 0.000012345, "nullv": null, "mcpServers": {}}', cfg)
  Sys.chmod(cfg, "0600")
  kitmcp::kit_mcp_register(clients = "claude_code", config_paths = list(claude_code = cfg),
                           rule_paths = list(claude_code = file.path(tmp, "CLAUDE.md")),
                           prefer = "current")
  obj <- jsonlite::fromJSON(cfg, simplifyVector = FALSE)
  expect_equal(obj$lastCost, 0.123456789)
  expect_equal(obj$tiny, 0.000012345)
  expect_true("nullv" %in% names(obj) && is.null(obj$nullv))
  expect_true(grepl('"nullv": null', paste(readLines(cfg), collapse = "\n"), fixed = TRUE))
  if (.Platform$OS.type != "windows") {
    expect_identical(as.character(file.info(cfg)$mode), "600")
  }
})

test_that("unpaired rule markers leave the user's rule file untouched", {
  tmp <- tempfile("kitrule_"); dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  rp <- file.path(tmp, "CLAUDE.md")
  before <- c("# my rules", "keep me 1", "<!-- kitmcp-rule:start -->", "old", "keep me 2", "more user rules")
  writeLines(before, rp)
  expect_null(kitmcp:::ktv_rule_strip(before))
  res <- kitmcp::kit_mcp_register(clients = "claude_code",
                                  config_paths = list(claude_code = file.path(tmp, "c.json")),
                                  rule_paths = list(claude_code = rp), prefer = "current")
  expect_identical(readLines(rp), before)
  expect_true(any(grepl("unpaired", res$warnings)))
  # paired markers are still replaced
  writeLines(c("mine", "<!-- kitmcp-rule:start -->", "old", "<!-- kitmcp-rule:end -->", "mine 2"), rp)
  kitmcp::kit_mcp_register(clients = "claude_code",
                           config_paths = list(claude_code = file.path(tmp, "c.json")),
                           rule_paths = list(claude_code = rp), prefer = "current")
  out <- readLines(rp)
  expect_true(all(c("mine", "mine 2") %in% out))
  expect_false("old" %in% out)
  expect_equal(sum(out == "<!-- kitmcp-rule:start -->"), 1L)
})

test_that("an unchanged write keeps the backup, and the first original is kept once", {
  tmp <- tempfile("kitbak_"); dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  p <- file.path(tmp, "f.txt")
  writeLines("v1", p)
  expect_true(kitmcp:::ktv_atomic_write("v2", p))
  expect_identical(readLines(paste0(p, ".bak")), "v1")
  expect_true(kitmcp:::ktv_atomic_write("v2", p))          # no change
  expect_identical(readLines(paste0(p, ".bak")), "v1")     # backup not clobbered
  expect_true(kitmcp:::ktv_atomic_write("v3", p))
  expect_identical(readLines(paste0(p, ".kitmcp-orig.bak")), "v1")
})

test_that("config_paths for one client never reaches other clients' real files", {
  tmp <- tempfile("kitiso_"); dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  cfg <- file.path(tmp, "c.json")
  res <- kitmcp::kit_mcp_register(clients = "auto", config_paths = list(cursor = cfg),
                                  prefer = "current")
  expect_true(all(res$details$client %in% "cursor"))
  expect_length(res$rules_updated, 0L)
  un <- kitmcp::kit_mcp_unregister(clients = "all", config_paths = list(cursor = cfg))
  expect_true(all(un$unregistered %in% "cursor"))
  expect_length(un$rules_cleaned, 0L)
})

test_that("server outputs default to a lasting folder and stale ids are forgotten", {
  tmp <- tempfile("kitout_"); dir.create(tmp)
  old_out <- Sys.getenv("KITMCP_OUTPUT_DIR", unset = NA_character_)
  on.exit({
    if (is.na(old_out)) Sys.unsetenv("KITMCP_OUTPUT_DIR") else Sys.setenv(KITMCP_OUTPUT_DIR = old_out)
    unlink(tmp, recursive = TRUE)
  }, add = TRUE)
  with_root(tmp, {
    d <- kitmcp:::kit_default_output_dir()
    expect_identical(d, kitmcp:::kit_clean_path(file.path(tmp, "kitmcp_outputs")))
    Sys.setenv(KITMCP_OUTPUT_DIR = d)
    expect_identical(kitmcp:::kit_artifact_dir(NULL), d)
    f <- file.path(d, "x.csv"); writeLines("a", f)
    aid <- kitmcp:::register_artifact(f, "file")
    expect_false(is.null(kitmcp:::resolve_artifact(aid)))
    unlink(f)
    expect_null(kitmcp:::resolve_artifact(aid))
  })
})
