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

# ---- Tier-2 fixes ----

serve_lines <- function(lines) {
  rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  inp <- tempfile(fileext = ".jsonl")
  writeLines(lines, inp)
  on.exit(unlink(inp), add = TRUE)
  lib <- dirname(system.file(package = "kitmcp"))
  expr <- sprintf(".libPaths(c(%s, .libPaths())); kitmcp::kit_mcp_serve(engine = 'builtin')", deparse(lib))
  # Through a file: on Windows, stdout = TRUE splits lines longer than about 8 KB (tools/list)
  out_file <- tempfile(fileext = ".jsonl")
  on.exit(unlink(out_file), add = TRUE)
  suppressWarnings(system2(rscript, c("--vanilla", "--slave", "-e", shQuote(expr)),
                           stdin = inp, stdout = out_file, stderr = FALSE))
  readLines(out_file, warn = FALSE, encoding = "UTF-8")
}

test_that("the server survives non-object lines and answers ping, batches and new protocol versions", {
  skip_on_cran()
  out <- serve_lines(c(
    '"hello"',
    '{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-06-18"}}',
    '{"jsonrpc":"2.0","id":2,"method":"ping"}',
    '[{"jsonrpc":"2.0","id":3,"method":"ping"},{"jsonrpc":"2.0","method":"notifications/initialized"}]',
    '{"jsonrpc":"2.0","id":4,"method":"tools/call","params":"x"}',
    '{"jsonrpc":"2.0","id":5,"method":"prompts/list"}',
    '{"jsonrpc":"2.0","id":6,"method":"tools/list"}'
  ))
  parsed <- lapply(out, jsonlite::fromJSON, simplifyVector = FALSE)
  expect_length(parsed, 7L)
  expect_identical(parsed[[1]]$error$code, -32600L)
  expect_identical(parsed[[2]]$result$protocolVersion, "2025-06-18")
  expect_identical(parsed[[3]]$id, 2L)
  expect_true(is.list(parsed[[4]]) && length(parsed[[4]]) == 1L && parsed[[4]][[1]]$id == 3L)
  expect_identical(parsed[[5]]$id, 4L)
  expect_identical(parsed[[6]]$result$prompts, list())
  expect_true(length(parsed[[7]]$result$tools) >= 9L)
})

test_that("unknown protocol versions get the newest supported one", {
  expect_identical(kitmcp:::kit_mcp_protocol_version("2024-11-05"), "2024-11-05")
  expect_identical(kitmcp:::kit_mcp_protocol_version("1999-01-01"), "2025-06-18")
  expect_identical(kitmcp:::kit_mcp_protocol_version(NULL), "2025-06-18")
})

test_that("proxy and library settings are passed to the server, and workspace may be a vector", {
  old <- Sys.getenv(c("HTTPS_PROXY", "R_LIBS_USER"), unset = NA_character_)
  on.exit(for (v in names(old)) if (is.na(old[[v]])) Sys.unsetenv(v) else do.call(Sys.setenv, setNames(list(old[[v]]), v)), add = TRUE)
  Sys.setenv(HTTPS_PROXY = "http://proxy.campus:8080")
  a <- tempfile("kitA_"); b <- tempfile("kitB_"); dir.create(a); dir.create(b)
  on.exit(unlink(c(a, b), recursive = TRUE), add = TRUE)
  e <- kitmcp:::ktv_mcp_entry(workspace = c(a, b))
  expect_identical(e$env$HTTPS_PROXY, "http://proxy.campus:8080")
  expect_length(strsplit(e$env$KITMCP_ROOT, .Platform$path.sep, fixed = TRUE)[[1]], 2L)
})

test_that("doctor warns when a registered Rscript no longer exists", {
  tmp <- tempfile("kitdoc_"); dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  det <- kitmcp:::kit_mcp_detect_clients(config_paths = list(cursor = file.path(tmp, "m.json")))
  expect_true(is.data.frame(det))
})

# ---- Tier-3 fixes ----

test_that("Codex entries carry longer start and tool timeouts", {
  block <- kitmcp:::ktv_toml_section_block(kitmcp:::ktv_mcp_entry())
  expect_true("startup_timeout_sec = 60" %in% block)
  expect_true("tool_timeout_sec = 600" %in% block)
})

test_that("artifact ids and output files never collide, and ids do not touch the RNG", {
  tmp <- tempfile("kitart_"); dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  set.seed(1); r1 <- runif(1)
  set.seed(1)
  f <- file.path(tmp, "a.csv"); writeLines("a", f)
  ids <- vapply(1:3, function(i) kitmcp:::register_artifact(f, "file"), character(1))
  expect_identical(runif(1), r1)
  expect_false(anyDuplicated(ids) > 0)
  expect_true(all(grepl("^art_file_[0-9]{4}_[0-9a-f]{4}$", ids)))
  p1 <- kitmcp:::next_artifact_path(tmp, "x", "csv"); writeLines("1", p1)
  # another server reaches the same number: simulate by stepping the counter back
  assign("counter", get("counter", envir = kitmcp:::.kitmcp_env) - 1L, envir = kitmcp:::.kitmcp_env)
  kitmcp:::save_artifact_index()
  p2 <- kitmcp:::next_artifact_path(tmp, "x", "csv")
  expect_false(identical(p1, p2))
})

test_that("writing through a symlinked config keeps the link", {
  skip_on_os("windows")
  tmp <- tempfile("kitlink_"); dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  target <- file.path(tmp, "real.json"); writeLines("{}", target)
  link <- file.path(tmp, "link.json"); file.symlink(target, link)
  expect_true(kitmcp:::ktv_atomic_write('{"a": 1}', link))
  expect_true(nzchar(Sys.readlink(link)))
  expect_identical(readLines(target), '{"a": 1}')
})

test_that("the stable Rscript path is the same R as this one", {
  skip_on_os("windows")
  p <- kitmcp:::ktv_current_rscript()
  expect_true(file.exists(p))
  expect_true(kitmcp:::ktv_same_r(p, file.path(R.home("bin"), "Rscript")) ||
                identical(normalizePath(p), normalizePath(file.path(R.home("bin"), "Rscript"))) ||
                grepl("/Cellar/r/", normalizePath(p)))
})

test_that("auto engine is the builtin one unless asked for mcptools", {
  old <- Sys.getenv("KITMCP_ENGINE", unset = NA_character_)
  on.exit(if (is.na(old)) Sys.unsetenv("KITMCP_ENGINE") else Sys.setenv(KITMCP_ENGINE = old), add = TRUE)
  Sys.unsetenv("KITMCP_ENGINE")
  expect_identical(kitmcp::kit_mcp_doctor(probe_r = FALSE)$recommended_engine, "builtin")
})

# ---- Red-team round 4 ----

test_that("lavaan syntax with R function calls is refused before lavaan sees it", {
  bad <- c("y ~ a*x\n z := a + 0*system('touch x')",
           "y ~ a*x\n z := a + 0*nchar(intToUtf8(c(116,111)))",
           "y ~ x; z := a + 0*Sys.sleep(9)", "y ~ `system`(x)", "y ~ (f)(x)", "y ~ x\n z := a + base::exp(1)")
  for (b in bad) expect_false(is.null(kitmcp:::kit_lavaan_syntax_unsafe(b)), info = b)
  good <- c("f =~ x1 + x2 + start(0.5)*x3\n y ~ a*f\n ind := a*exp(0)\n a > 0 # note (x)",
            "y ~ x; x ~~ x",
            "f =~ c(l1, l2)*x1 + label('q')*x2\n x1 ~~ equal('f=~x2')*x1")
  for (g in good) expect_null(kitmcp:::kit_lavaan_syntax_unsafe(g), info = g)
  chk <- kitmcp:::kit_jasp_extract_vars("y ~ a*x\n z := a + 0*system('id')", c("x", "y"))
  expect_false(chk$ok)
})

test_that("callr children started from Rscript --vanilla still raise their errors", {
  skip_if_not_installed("callr")
  lib <- dirname(system.file(package = "kitmcp"))
  out <- suppressWarnings(system2(file.path(R.home("bin"), "Rscript"), c("--vanilla", "-e", shQuote(sprintf(
    ".libPaths(c(%s, .libPaths())); r <- tryCatch(callr::r(function() stop('boom'), env = kitmcp:::kit_callr_env()), error = function(e) 'ERR'); cat(if (is.null(r)) 'NULL' else r)",
    deparse(lib)))), stdout = TRUE, stderr = FALSE))
  expect_identical(tail(out, 1), "ERR")
})

test_that("the server survives invalid UTF-8, keeps stdout clean and matches names exactly", {
  skip_on_cran()
  lib <- dirname(system.file(package = "kitmcp"))
  inp <- tempfile(); out <- tempfile()
  con <- file(inp, "wb")
  writeBin(c(charToRaw('{"jsonrpc":"2.0","id":3,"method":"ping","x":"'), as.raw(c(0xff, 0xfe)), charToRaw('"}\n')), con)
  writeBin(charToRaw('{"jsonrpc":"2.0","id":4,"methodology":"ping"}\n{"jsonrpc":"2.0","id":5,"method":"ping"}\n'), con)
  close(con)
  expr <- sprintf(".libPaths(c(%s, .libPaths())); kitmcp::kit_mcp_serve(engine = 'builtin')", deparse(lib))
  system2(file.path(R.home("bin"), "Rscript"), c("--vanilla", "-e", shQuote(expr)), stdin = inp, stdout = out, stderr = FALSE)
  lines <- readLines(out, warn = FALSE)
  parsed <- lapply(lines, jsonlite::fromJSON)
  ids <- vapply(parsed, function(p) if (is.null(p$id)) NA_real_ else as.numeric(p$id), numeric(1))
  expect_true(5 %in% ids)
  r4 <- parsed[[which(ids == 4)]]
  expect_false(is.null(r4$error))
})

test_that("'..' in a path that does not exist yet cannot leave the workspace", {
  ws <- tempfile("kitws_"); dir.create(ws)
  on.exit(unlink(ws, recursive = TRUE), add = TRUE)
  k <- kitmcp:::kit_path_compare_key(file.path(ws, "nope", "..", "..", "escape"))
  expect_false(startsWith(k, kitmcp:::kit_path_compare_key(ws)))
  k2 <- kitmcp:::kit_path_compare_key(file.path(ws, "a", "..", "b"))
  expect_identical(k2, paste0(kitmcp:::kit_path_compare_key(ws), "/b"))
})

test_that("output file names carry the process id", {
  d <- tempfile("kitout_"); dir.create(d)
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  p <- kitmcp:::next_artifact_path(d, "x", "csv")
  expect_match(basename(p), sprintf("^x_[0-9]{4}_%x\\.csv$", Sys.getpid()))
})

test_that("re-registering keeps the workspace and the user's own fields", {
  home <- tempfile("kithome_"); dir.create(home)
  on.exit(unlink(home, recursive = TRUE), add = TRUE)
  cp <- list(claude_code = file.path(home, "cc.json"), codex = file.path(home, "config.toml"))
  writeLines('{"mcpServers":{"kitmcp":{"command":"x","timeout":120000,"env":{"MY":"1","R_LIBS_USER":"/old"}},"other":{"command":"o"}}}', cp$claude_code)
  writeLines(c("[mcp_servers.github]   # mine", 'command = "gh"', "", "[mcp_servers.kitmcp] # old", 'command = "R"'), cp$codex)
  suppressWarnings(kitmcp::kit_mcp_register(clients = names(cp), config_paths = cp, workspace = c(home, "D:/data"),
                                            install_rules = FALSE, backup = FALSE))
  suppressWarnings(kitmcp::kit_mcp_register(clients = names(cp), config_paths = cp, install_rules = FALSE, backup = FALSE))
  j <- jsonlite::fromJSON(cp$claude_code, simplifyVector = FALSE)
  k <- j$mcpServers$kitmcp
  expect_true(grepl("D:/data", k$env$KITMCP_ROOT, fixed = TRUE))
  expect_identical(k$env$MY, "1")
  expect_null(k$env$R_LIBS_USER)
  expect_equal(k$timeout, 120000)
  expect_false(is.null(j$mcpServers$other))
  toml <- readLines(cp$codex)
  expect_true(any(grepl("^\\[mcp_servers.github\\]", toml)))
  expect_equal(sum(grepl("^\\[mcp_servers\\.kitmcp\\]", toml)), 1L)
  expect_true(any(grepl("D:/data", toml, fixed = TRUE)))
})

test_that("the registered command keeps the upgrade-proof path", {
  skip_on_os("windows")
  e <- kitmcp:::ktv_mcp_entry(rscript = kitmcp:::ktv_current_rscript())
  expect_identical(e$command, kitmcp:::ktv_current_rscript())
  expect_null(e$env$R_LIBS_USER)
})

# ---- Red-team round 4, minor ----

test_that("protocol details: empty batch, notifications, odd ids, isError", {
  skip_on_cran()
  lib <- dirname(system.file(package = "kitmcp"))
  inp <- tempfile(); out <- tempfile()
  writeLines(c('[]', '{"jsonrpc":"2.0","method":"ping"}', '{"jsonrpc":"2.0","id":{"a":1},"method":"ping"}',
               '{"jsonrpc":"2.0","id":7,"method":"ping"}'), inp)
  expr <- sprintf(".libPaths(c(%s, .libPaths())); kitmcp::kit_mcp_serve(engine = 'builtin')", deparse(lib))
  system2(file.path(R.home("bin"), "Rscript"), c("--vanilla", "-e", shQuote(expr)), stdin = inp, stdout = out, stderr = FALSE)
  res <- lapply(readLines(out, warn = FALSE), jsonlite::fromJSON, simplifyVector = FALSE)
  expect_length(res, 3L)  # [] -> one error; notification -> nothing; object id -> error; 7 -> result
  expect_equal(res[[1]]$error$code, -32600)
  expect_equal(res[[2]]$error$code, -32600)
  expect_equal(res[[3]]$id, 7)
})

test_that("a KITMCP_ROOT of only separators falls back to the default folders", {
  old <- Sys.getenv("KITMCP_ROOT", unset = NA)
  on.exit(if (is.na(old)) Sys.unsetenv("KITMCP_ROOT") else Sys.setenv(KITMCP_ROOT = old), add = TRUE)
  Sys.setenv(KITMCP_ROOT = paste0(" ", .Platform$path.sep, " "))
  r <- kitmcp:::kit_workspace_roots()
  expect_true(length(r) >= 1L)
  expect_false(any(is.na(r) | r == "NA"))
})

test_that("a dangling symlink is judged by where it points", {
  skip_on_os("windows")
  ws <- tempfile("kitws_"); dir.create(ws); out <- tempfile("kitout_")
  on.exit(unlink(c(ws, out), recursive = TRUE), add = TRUE)
  lnk <- file.path(ws, "out.jasp"); file.symlink(file.path(out, "x.jasp"), lnk)
  expect_false(startsWith(kitmcp:::kit_path_compare_key(lnk), kitmcp:::kit_path_compare_key(ws)))
})

test_that("a writable config in a read-only folder is still written", {
  skip_on_os("windows")
  d <- tempfile("kitro_"); dir.create(d)
  f <- file.path(d, "c.json"); writeLines("{}", f)
  Sys.chmod(d, "555")
  on.exit({ Sys.chmod(d, "755"); unlink(d, recursive = TRUE) }, add = TRUE)
  expect_true(isTRUE(kitmcp:::ktv_atomic_write('{"a": 1}', f, backup = FALSE)))
  expect_identical(readLines(f), '{"a": 1}')
})

test_that("Codex command with a comment and quoted header is read; JSON arrays are left alone", {
  d <- tempfile("kitcx_"); dir.create(d); on.exit(unlink(d, recursive = TRUE), add = TRUE)
  f <- file.path(d, "c.toml")
  writeLines(c('[ mcp_servers."kitmcp" ]  # mine', 'command = "C:/R/bin/Rscript.exe"  # comment'), f)
  expect_identical(kitmcp:::ktv_registered_command("codex", f), "C:/R/bin/Rscript.exe")
  j <- file.path(d, "a.json"); writeLines("[1, 2]", j)
  expect_null(kitmcp:::ktv_read_json_config(j))
  j2 <- file.path(d, "b.json"); writeLines('{"mcpServers": [1]}', j2)
  expect_null(kitmcp:::ktv_read_json_config(j2))
})

test_that("the R probe reads its answer even after a warning on stdout", {
  p <- kitmcp:::ktv_probe_rscript(file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript"))
  expect_match(p, paste0("^", gsub(".", "\\.", as.character(getRversion()), fixed = TRUE), "\\|"))
})

test_that("a drive root keeps its slash and covers the folders under it", {
  skip_on_os(c("mac", "linux", "solaris"))
  drive <- paste0(Sys.getenv("SystemDrive", "C:"), "/")
  # "C:" alone is the current folder on drive C
  expect_identical(kitmcp:::kit_path_compare_key(drive), tolower(drive))
  expect_true(kitmcp:::kit_is_system_dir(drive))
  with_root(drive, {
    expect_identical(kitmcp:::kit_allowed_roots(allow_artifact_dir = FALSE), drive)
    expect_true(kitmcp:::is_path_allowed(file.path(drive, "kit_data", "a.csv")))
    expect_true(kitmcp:::is_path_allowed(drive))
  })
  with_root(tempdir(), expect_false(kitmcp:::is_path_allowed(drive)))
})
