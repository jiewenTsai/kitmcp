library(testthat)
library(jsonlite)
library(kitmcp)

test_that("kit_mcp_register safely merges JSON, preserves other keys, backs up, and unregisters", {
  tmp <- tempfile("kitmcp_reg_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  json_cfg <- file.path(tmp, "claude_desktop_config.json")
  existing <- list(
    theme = "dark",
    mcpServers = list(
      other_tool = list(command = "node", args = list("server.js"))
    )
  )
  writeLines(toJSON(existing, pretty = TRUE, auto_unbox = TRUE), json_cfg)

  overrides <- list(claude_desktop = json_cfg)
  res <- kit_mcp_register(
    clients = "claude_desktop",
    workspace = tmp,
    backup = TRUE,
    config_paths = overrides
  )
  expect_equal(res$status, "ok")
  expect_equal(res$registered, "claude_desktop")
  expect_true(file.exists(paste0(json_cfg, ".bak")))

  merged <- read_json(json_cfg, simplifyVector = FALSE)
  expect_equal(merged$theme, "dark")
  expect_equal(merged$mcpServers$other_tool$command, "node")
  expect_true(!is.null(merged$mcpServers$kitmcp))
  expect_equal(merged$mcpServers$kitmcp$env$KITMCP_ROOT, normalizePath(tmp, winslash = "/", mustWork = FALSE))

  # Idempotent unregister preserves other_tool and theme
  unreg <- kit_mcp_unregister(clients = "claude_desktop", backup = FALSE, config_paths = overrides)
  expect_equal(unreg$unregistered, "claude_desktop")
  after <- read_json(json_cfg, simplifyVector = FALSE)
  expect_equal(after$theme, "dark")
  expect_equal(after$mcpServers$other_tool$command, "node")
  expect_null(after$mcpServers$kitmcp)
})

test_that("kit_mcp_register aborts safely on malformed JSON without overwriting", {
  tmp <- tempfile("kitmcp_badjson_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  bad_cfg <- file.path(tmp, "mcp.json")
  writeLines("{ broken json", bad_cfg)

  res <- kit_mcp_register(clients = "cursor", config_paths = list(cursor = bad_cfg))
  expect_equal(res$status, "failed")
  expect_equal(res$skipped, "cursor")
  expect_equal(readLines(bad_cfg), "{ broken json")
})

test_that("kit_mcp_register treats 0-byte and whitespace-only JSON configs as empty list", {
  tmp <- tempfile("kitmcp_emptyjson_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  # 1. 0-byte empty file (e.g. fresh Antigravity mcp_config.json)
  empty_cfg <- file.path(tmp, "mcp_config.json")
  file.create(empty_cfg)
  expect_equal(file.info(empty_cfg)$size, 0)

  r1 <- kit_mcp_register(clients = "antigravity", backup = FALSE, config_paths = list(antigravity = empty_cfg))
  expect_equal(r1$status, "ok")
  expect_equal(r1$registered, "antigravity")
  parsed1 <- jsonlite::read_json(empty_cfg, simplifyVector = FALSE)
  expect_true(!is.null(parsed1$mcpServers$kitmcp))

  # 2. Whitespace + UTF-8 BOM only file
  ws_cfg <- file.path(tmp, "ws_config.json")
  con <- file(ws_cfg, open = "wb")
  writeBin(c(as.raw(c(0xef, 0xbb, 0xbf)), charToRaw("   \r\n\t  ")), con)
  close(con)

  r2 <- kit_mcp_register(clients = "claude_desktop", backup = FALSE, config_paths = list(claude_desktop = ws_cfg))
  expect_equal(r2$status, "ok")
  expect_equal(r2$registered, "claude_desktop")
  parsed2 <- jsonlite::read_json(ws_cfg, simplifyVector = FALSE)
  expect_true(!is.null(parsed2$mcpServers$kitmcp))
})

test_that("kit_mcp_register safely merges and unregisters Codex TOML", {
  tmp <- tempfile("kitmcp_toml_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  toml_cfg <- file.path(tmp, "config.toml")
  writeLines(c(
    'model = "o3"',
    "",
    "[mcp_servers.other]",
    'command = "python"'
  ), toml_cfg)

  overrides <- list(codex = toml_cfg)
  r1 <- kit_mcp_register(clients = "codex", workspace = tmp, config_paths = overrides)
  expect_equal(r1$status, "ok")
  # Re-run idempotently: should only have one [mcp_servers.kitmcp]
  r2 <- kit_mcp_register(clients = "codex", workspace = tmp, config_paths = overrides)
  expect_equal(r2$status, "ok")

  lines <- readLines(toml_cfg)
  expect_equal(sum(trimws(lines) == "[mcp_servers.kitmcp]"), 1L)
  expect_true(any(grepl('model = "o3"', lines, fixed = TRUE)))
  expect_true(any(trimws(lines) == "[mcp_servers.other]"))

  kit_mcp_unregister(clients = "codex", config_paths = overrides)
  lines_after <- readLines(toml_cfg)
  expect_equal(sum(trimws(lines_after) == "[mcp_servers.kitmcp]"), 0L)
  expect_true(any(trimws(lines_after) == "[mcp_servers.other]"))
})

test_that("kit_mcp_register safely installs and removes marker-delimited rules in GEMINI.md", {
  tmp <- tempfile("kitmcp_rules_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  cfg_file <- file.path(tmp, "mcp_config.json")
  rule_file <- file.path(tmp, "GEMINI.md")
  writeLines(c("# My Existing Rules", "- Always reply concisely."), rule_file)

  r1 <- kit_mcp_register(
    clients = "antigravity",
    install_rules = TRUE,
    config_paths = list(antigravity = cfg_file),
    rule_paths = list(antigravity = rule_file)
  )
  expect_equal(r1$status, "ok")
  expect_equal(length(r1$rules_updated), 1L)
  # Re-run idempotently: only one marker block
  kit_mcp_register(
    clients = "antigravity",
    install_rules = TRUE,
    config_paths = list(antigravity = cfg_file),
    rule_paths = list(antigravity = rule_file)
  )
  rlines <- readLines(rule_file, encoding = "UTF-8")
  expect_equal(sum(trimws(rlines) == "<!-- kitmcp-rule:start -->"), 1L)
  expect_true(any(grepl("# My Existing Rules", rlines, fixed = TRUE)))

  u1 <- kit_mcp_unregister(
    clients = "antigravity",
    remove_rules = TRUE,
    config_paths = list(antigravity = cfg_file),
    rule_paths = list(antigravity = rule_file)
  )
  expect_equal(length(u1$rules_cleaned), 1L)
  rlines_after <- readLines(rule_file, encoding = "UTF-8")
  expect_equal(sum(trimws(rlines_after) == "<!-- kitmcp-rule:start -->"), 0L)
  expect_true(any(grepl("# My Existing Rules", rlines_after, fixed = TRUE)))
})

test_that("ktv_select_r_install prevents silent downgrade when multiple R versions exist", {
  r_df <- data.frame(
    rscript_path = c("C:/Program Files/R/R-4.5.3/bin/Rscript.exe", "C:/Program Files/R/R-4.6.2/bin/x64/Rscript.exe"),
    r_version = c("4.5.3", "4.6.2"),
    kitmcp_version = c("0.1.2", "0.1.1"),
    is_current = c(TRUE, FALSE),
    stringsAsFactors = FALSE
  )
  sel1 <- kitmcp:::ktv_select_r_install(r_df, prefer = "newest_kitmcp")
  expect_equal(sel1$rscript_path, "C:/Program Files/R/R-4.5.3/bin/Rscript.exe")
  expect_true(!is.null(sel1$warning))

  # When both R versions have the same kitmcp version, tie-break to newest R
  r_df$kitmcp_version <- c("0.1.2", "0.1.2")
  sel2 <- kitmcp:::ktv_select_r_install(r_df, prefer = "newest_kitmcp")
  expect_equal(sel2$rscript_path, "C:/Program Files/R/R-4.6.2/bin/x64/Rscript.exe")
  expect_null(sel2$warning)
})

test_that("ktv_probe_rscript isolates child R from parent R_LIBS_USER", {
  fake_lib <- tempfile("kitmcp_fake_rlib_")
  dir.create(fake_lib)
  on.exit(unlink(fake_lib, recursive = TRUE), add = TRUE)

  old_user <- Sys.getenv("R_LIBS_USER", unset = NA_character_)
  on.exit({
    if (is.na(old_user)) Sys.unsetenv("R_LIBS_USER") else Sys.setenv(R_LIBS_USER = old_user)
  }, add = TRUE)
  Sys.setenv(R_LIBS_USER = fake_lib)

  out <- kitmcp:::ktv_probe_rscript(kitmcp:::ktv_current_rscript())
  expect_true(length(out) >= 1L)
  parts <- strsplit(paste(out, collapse = ""), "|", fixed = TRUE)[[1L]]
  expect_equal(parts[1L], as.character(getRversion()))
  # Child R must NOT inherit the polluted fake_lib as its primary library
  expect_false(identical(
    tolower(normalizePath(parts[3L], winslash = "/", mustWork = FALSE)),
    tolower(normalizePath(fake_lib, winslash = "/", mustWork = FALSE))
  ))
  # Parent R_LIBS_USER must be cleanly restored after probing
  expect_equal(Sys.getenv("R_LIBS_USER"), fake_lib)
})
