# MCP stdio server (7 tools) + cross-platform Win/Mac/Ubuntu config & doctor

kit_mcp_tool_specs <- function() {
  footer_rule <- " Output structure: (1) concise summary metrics as a Markdown table (not bullet lists) without raw IDs/rows, (2) warnings or blocked_reasons if any, (3) reproducible_r_code or lavaan_syntax if returned, (4) verbatim provenance_footer on the last line."
  list(
    list(
      name = "kit_search_codebook",
      description = paste0("Search full 2,603-item KIT codebook (parent, childcare_teacher, child_adolescent; Chinese & English keywords + item labels) with token-safe pagination (default limit=25), subscale boundaries, and trap warnings.", footer_rule),
      inputSchema = list(
        type = "object",
        properties = list(
          query = list(type = "string"),
          domain = list(type = "string"),
          wave = list(type = "string"),
          respondent = list(type = "string", enum = list("parent", "childcare_teacher", "child_adolescent")),
          limit = list(type = "integer"),
          include_label = list(type = "boolean")
        )
      )
    ),
    list(
      name = "kit_inspect_dir",
      description = paste0("Safely inspect local .sav/.csv directory metadata without returning any participant IDs or rows.", footer_rule),
      inputSchema = list(
        type = "object",
        properties = list(path = list(type = "string")),
        required = list("path")
      )
    ),
    list(
      name = "kit_convert_file",
      description = paste0("Convert .sav/.csv with KIT missing-code recoding and range audit; returns opaque artifact_id.", footer_rule),
      inputSchema = list(
        type = "object",
        properties = list(
          in_path = list(type = "string"),
          out_format = list(type = "string", enum = list("csv", "sav")),
          recode_missing = list(type = "boolean"),
          min_valid = list(type = "number"),
          max_valid = list(type = "number"),
          out_dir = list(type = "string")
        ),
        required = list("in_path")
      )
    ),
    list(
      name = "kit_join_prepare",
      description = paste0("Merge or stack multi-wave KIT files with duplicate-ID blocking and full-sample default; returns opaque artifact_id.", footer_rule),
      inputSchema = list(
        type = "object",
        properties = list(
          files = list(type = "array", items = list(type = "string")),
          waves = list(type = "array", items = list(type = "string")),
          id_col = list(type = "string"),
          keep_cols = list(type = "array", items = list(type = "string")),
          mode = list(type = "string", enum = list("wide", "long")),
          join_type = list(type = "string", enum = list("full", "left")),
          recode_missing = list(type = "boolean"),
          out_dir = list(type = "string")
        ),
        required = list("files", "waves")
      )
    ),
    list(
      name = "kit_score_wle",
      description = paste0("Run pure kits PCM/WLE scoring with construct-pollution blocking, BFS connectivity, and diagnostic flags.", footer_rule),
      inputSchema = list(
        type = "object",
        properties = list(
          artifact_id_or_path = list(type = "string"),
          id_col = list(type = "string"),
          wave_col = list(type = "string"),
          items = list(type = "array", items = list(type = "string")),
          dataset_source = list(type = "string"),
          out_dir = list(type = "string")
        ),
        required = list("artifact_id_or_path", "items")
      )
    ),
    list(
      name = "kit_sem_syntax",
      description = paste0("Generate guardrailed lavaan/JASP syntax for LGM, Latent Basis LBM, or RI-CLPM with SI correction.", footer_rule),
      inputSchema = list(
        type = "object",
        properties = list(
          model = list(type = "string", enum = list("lgm", "lbm", "riclpm")),
          vars_x = list(type = "array", items = list(type = "string")),
          vars_y = list(type = "array", items = list(type = "string")),
          score_artifact_id_x = list(type = "string"),
          score_artifact_id_y = list(type = "string"),
          suffix_x = list(type = "string"),
          suffix_y = list(type = "string"),
          error_vars_x = list(type = "array", items = list(type = "number")),
          error_vars_y = list(type = "array", items = list(type = "number")),
          rel_x = list(type = "array", items = list(type = "number")),
          rel_y = list(type = "array", items = list(type = "number")),
          si = list(type = "boolean")
        ),
        required = list("model")
      )
    ),
    list(
      name = "kit_plot",
      description = paste0("Render privacy-safe aggregate PNG plots (trajectory, ability_dist, item_fit) from score_artifact_id.", footer_rule),
      inputSchema = list(
        type = "object",
        properties = list(
          kind = list(type = "string", enum = list("trajectory", "ability_dist", "item_fit")),
          score_artifact_id = list(type = "string"),
          title = list(type = "string"),
          out_dir = list(type = "string")
        ),
        required = list("kind", "score_artifact_id")
      )
    )
  )
}

kit_mcp_dispatch <- function(tool_name, args) {
  if (is.null(args)) args <- list()
  if (tool_name == "kit_search_codebook") {
    return(kit_search_codebook(
      query = if (!is.null(args$query)) args$query else "",
      domain = args$domain,
      wave = args$wave,
      respondent = args$respondent,
      limit = if (!is.null(args$limit)) as.integer(args$limit) else 25L,
      include_label = if (!is.null(args$include_label)) isTRUE(args$include_label) else TRUE
    ))
  }
  if (tool_name == "kit_inspect_dir") {
    return(kit_inspect_dir(path = args$path))
  }
  if (tool_name == "kit_convert_file") {
    return(kit_convert_file(
      in_path = args$in_path,
      out_format = if (!is.null(args$out_format)) args$out_format else "csv",
      recode_missing = if (!is.null(args$recode_missing)) isTRUE(args$recode_missing) else TRUE,
      min_valid = if (!is.null(args$min_valid)) as.numeric(args$min_valid) else NULL,
      max_valid = if (!is.null(args$max_valid)) as.numeric(args$max_valid) else NULL,
      out_dir = args$out_dir
    ))
  }
  if (tool_name == "kit_join_prepare") {
    return(kit_join_prepare(
      files = unlist(args$files),
      waves = unlist(args$waves),
      id_col = if (!is.null(args$id_col)) args$id_col else "id",
      keep_cols = if (!is.null(args$keep_cols)) unlist(args$keep_cols) else NULL,
      mode = if (!is.null(args$mode)) args$mode else "wide",
      join_type = if (!is.null(args$join_type)) args$join_type else "full",
      recode_missing = if (!is.null(args$recode_missing)) isTRUE(args$recode_missing) else TRUE,
      out_dir = args$out_dir
    ))
  }
  if (tool_name == "kit_score_wle") {
    return(kit_score_wle(
      artifact_id_or_path = args$artifact_id_or_path,
      id_col = if (!is.null(args$id_col)) args$id_col else "id",
      wave_col = if (!is.null(args$wave_col)) args$wave_col else "wave",
      items = unlist(args$items),
      dataset_source = if (!is.null(args$dataset_source)) args$dataset_source else "data1",
      out_dir = args$out_dir
    ))
  }
  if (tool_name == "kit_sem_syntax") {
    return(kit_sem_syntax(
      model = args$model,
      vars_x = if (!is.null(args$vars_x)) unlist(args$vars_x) else NULL,
      vars_y = if (!is.null(args$vars_y)) unlist(args$vars_y) else NULL,
      score_artifact_id_x = args$score_artifact_id_x,
      score_artifact_id_y = args$score_artifact_id_y,
      suffix_x = if (!is.null(args$suffix_x)) args$suffix_x else "",
      suffix_y = if (!is.null(args$suffix_y)) args$suffix_y else "",
      error_vars_x = if (!is.null(args$error_vars_x)) as.numeric(unlist(args$error_vars_x)) else NULL,
      error_vars_y = if (!is.null(args$error_vars_y)) as.numeric(unlist(args$error_vars_y)) else NULL,
      rel_x = if (!is.null(args$rel_x)) as.numeric(unlist(args$rel_x)) else NULL,
      rel_y = if (!is.null(args$rel_y)) as.numeric(unlist(args$rel_y)) else NULL,
      si = if (!is.null(args$si)) isTRUE(args$si) else TRUE
    ))
  }
  if (tool_name == "kit_plot") {
    return(kit_plot(
      kind = args$kind,
      score_artifact_id = args$score_artifact_id,
      title = args$title,
      out_dir = args$out_dir
    ))
  }
  kit_result(status = "blocked", blocked_reasons = paste("Unknown tool:", tool_name), source_tool = "kitmcp::mcp_serve")
}

kit_mcp_serve_builtin <- function() {
  con_in <- file("stdin", open = "rb")
  on.exit(close(con_in), add = TRUE)

  send_json <- function(obj) {
    txt <- enc2utf8(as.character(jsonlite::toJSON(obj, auto_unbox = TRUE, null = "null")))
    cat(txt, "\n", sep = "", file = stdout())
    flush(stdout())
  }

  repeat {
    line <- readLines(con_in, n = 1L, warn = FALSE)
    if (length(line) == 0L) break
    line <- trimws(line)
    if (!nzchar(line)) next

    req <- tryCatch(jsonlite::fromJSON(line, simplifyVector = FALSE), error = function(e) NULL)
    if (is.null(req)) next

    id <- req$id
    method <- req$method

    if (identical(method, "initialize")) {
      send_json(list(
        jsonrpc = "2.0",
        id = id,
        result = list(
          protocolVersion = "2024-11-05",
          capabilities = list(tools = setNames(list(), character(0))),
          serverInfo = list(name = "kitmcp", version = as.character(utils::packageVersion("kitmcp"))),
          instructions = paste0(
            "After calling any kitmcp tool, always structure your reply in 4 parts: ",
            "(1) present numerical metrics and multi-wave/multi-file/multi-item reports as a Markdown table (never raw participant IDs/rows; use summary_table_md if provided), ",
            "(2) warnings or blocked_reasons if any, ",
            "(3) reproducible_r_code or lavaan_syntax if returned, and ",
            "(4) ALWAYS copy the exact provenance_footer string verbatim onto the very last line of your reply. ",
            "Soft package policy: ALWAYS prefer kitmcp tools and kitverse/kitmcp dependencies (kits, kitJoin, kitsUI, lavaan, haven, ggplot2). ",
            "Do NOT invoke external R packages (such as TAM, mirt, eRm) on your own; warn the user first and only proceed if they explicitly insist, with a disclaimer that results are not guaranteed to match kitverse expectations."
          )
        )
      ))
    } else if (identical(method, "notifications/initialized")) {
      next
    } else if (identical(method, "tools/list")) {
      send_json(list(
        jsonrpc = "2.0",
        id = id,
        result = list(tools = kit_mcp_tool_specs())
      ))
    } else if (identical(method, "tools/call")) {
      tname <- req$params$name
      targs <- req$params$arguments
      res <- tryCatch(kit_mcp_dispatch(tname, targs), error = function(e) sanitize_error(e))
      payload_txt <- jsonlite::toJSON(res, auto_unbox = TRUE, null = "null")
      content_blocks <- list(list(type = "text", text = as.character(payload_txt)))
      if (!is.null(res$provenance_footer) && nzchar(res$provenance_footer)) {
        content_blocks[[2L]] <- list(
          type = "text",
          text = paste0(
            "---\n",
            "\u3010\u5fc5\u9808\u539f\u5c01\u4e0d\u52d5\u8cbc\u5728\u56de\u8986\u6700\u5f8c\u4e00\u884c / MUST COPY VERBATIM AS LAST LINE\u3011\n",
            res$provenance_footer
          )
        )
      }
      send_json(list(
        jsonrpc = "2.0",
        id = id,
        result = list(
          content = content_blocks
        )
      ))
    } else if (!is.null(id)) {
      send_json(list(
        jsonrpc = "2.0",
        id = id,
        error = list(code = -32601L, message = paste("Method not found:", method))
      ))
    }
  }
}

kit_mcp_serve <- function(engine = c("auto", "mcptools", "builtin")) {
  engine <- match.arg(engine)
  Sys.setenv(KITMCP_PERSIST_ARTIFACTS = "1")
  use_posit <- (engine == "mcptools") ||
    (engine == "auto" && requireNamespace("mcptools", quietly = TRUE) && requireNamespace("ellmer", quietly = TRUE))

  if (use_posit) {
    footer_rule <- " Output structure: (1) concise summary metrics as a Markdown table (not bullet lists) without raw IDs/rows, (2) warnings or blocked_reasons if any, (3) reproducible_r_code or lavaan_syntax if returned, (4) verbatim provenance_footer on the last line."
    safe_wrap <- function(fn) {
      function(...) tryCatch(fn(...), error = function(e) sanitize_error(e))
    }
    tools <- list(
      ellmer::tool(
        safe_wrap(kit_search_codebook),
        paste0("Search full 2,603-item KIT codebook (parent, childcare_teacher, child_adolescent) with token-safe pagination, subscale boundaries, and trap warnings.", footer_rule),
        query = ellmer::type_string("Keyword to search", required = FALSE),
        domain = ellmer::type_string("Optional domain/subscale filter", required = FALSE),
        wave = ellmer::type_string("Optional wave filter", required = FALSE),
        respondent = ellmer::type_string("Optional respondent filter: parent, childcare_teacher, or child_adolescent", required = FALSE),
        limit = ellmer::type_integer("Max items returned (default 25, max 80)", required = FALSE),
        include_label = ellmer::type_boolean("Include truncated item labels (default TRUE)", required = FALSE)
      ),
      ellmer::tool(
        safe_wrap(kit_inspect_dir),
        paste0("Safely inspect local .sav/.csv directory metadata without returning any participant IDs or rows.", footer_rule),
        path = ellmer::type_string("Local directory path")
      ),
      ellmer::tool(
        safe_wrap(kit_convert_file),
        paste0("Convert .sav/.csv with KIT missing-code recoding and range audit.", footer_rule),
        in_path = ellmer::type_string("Input file path or artifact_id"),
        out_format = ellmer::type_string("Target format: csv or sav", required = FALSE),
        recode_missing = ellmer::type_boolean("Recode KIT missing codes to NA", required = FALSE),
        min_valid = ellmer::type_number("Optional minimum valid value check", required = FALSE),
        max_valid = ellmer::type_number("Optional maximum valid value check", required = FALSE),
        out_dir = ellmer::type_string("Optional output directory", required = FALSE)
      ),
      ellmer::tool(
        safe_wrap(kit_join_prepare),
        paste0("Merge or stack multi-wave KIT files with duplicate-ID blocking and full-sample default.", footer_rule),
        files = ellmer::type_array(ellmer::type_string()),
        waves = ellmer::type_array(ellmer::type_string()),
        id_col = ellmer::type_string("ID column name", required = FALSE),
        keep_cols = ellmer::type_array(ellmer::type_string(), required = FALSE),
        mode = ellmer::type_string("wide or long", required = FALSE),
        join_type = ellmer::type_string("full or left", required = FALSE),
        recode_missing = ellmer::type_boolean("Recode KIT missing codes", required = FALSE),
        out_dir = ellmer::type_string("Optional output directory", required = FALSE)
      ),
      ellmer::tool(
        safe_wrap(kit_score_wle),
        paste0("Run pure kits PCM/WLE scoring with construct-pollution blocking and diagnostic flags.", footer_rule),
        artifact_id_or_path = ellmer::type_string("Long-format file path or artifact_id"),
        id_col = ellmer::type_string("ID column name", required = FALSE),
        wave_col = ellmer::type_string("Wave column name", required = FALSE),
        items = ellmer::type_array(ellmer::type_string()),
        dataset_source = ellmer::type_string("Dataset source, default data1", required = FALSE),
        out_dir = ellmer::type_string("Optional output directory", required = FALSE)
      ),
      ellmer::tool(
        safe_wrap(kit_sem_syntax),
        paste0("Generate guardrailed lavaan/JASP syntax for LGM, LBM, or RI-CLPM with SI correction.", footer_rule),
        model = ellmer::type_string("Model type: lgm, lbm, or riclpm"),
        vars_x = ellmer::type_array(ellmer::type_string(), required = FALSE),
        vars_y = ellmer::type_array(ellmer::type_string(), required = FALSE),
        score_artifact_id_x = ellmer::type_string("Authoritative score_artifact_id for X", required = FALSE),
        score_artifact_id_y = ellmer::type_string("Authoritative score_artifact_id for Y", required = FALSE),
        suffix_x = ellmer::type_string("Optional suffix for X variables", required = FALSE),
        suffix_y = ellmer::type_string("Optional suffix for Y variables", required = FALSE),
        error_vars_x = ellmer::type_array(ellmer::type_number(), required = FALSE),
        error_vars_y = ellmer::type_array(ellmer::type_number(), required = FALSE),
        rel_x = ellmer::type_array(ellmer::type_number(), required = FALSE),
        rel_y = ellmer::type_array(ellmer::type_number(), required = FALSE),
        si = ellmer::type_boolean("Apply SI reliability correction", required = FALSE)
      ),
      ellmer::tool(
        safe_wrap(kit_plot),
        paste0("Render privacy-safe aggregate PNG plots (trajectory, ability_dist, item_fit).", footer_rule),
        kind = ellmer::type_string("Plot kind: trajectory, ability_dist, or item_fit"),
        score_artifact_id = ellmer::type_string("score_artifact_id from kit_score_wle"),
        title = ellmer::type_string("Optional plot title", required = FALSE),
        out_dir = ellmer::type_string("Optional output directory", required = FALSE)
      )
    )
    return(mcptools::mcp_server(tools = tools))
  }

  kit_mcp_serve_builtin()
}

kit_mcp_config_path <- function(client = c("antigravity", "claude_desktop", "claude_code", "gemini_cli", "codex", "cursor")) {
  client <- match.arg(client)
  sys <- Sys.info()[["sysname"]]
  home <- if (identical(sys, "Windows")) {
    normalizePath(Sys.getenv("USERPROFILE", unset = path.expand("~")), winslash = "/", mustWork = FALSE)
  } else {
    normalizePath("~", winslash = "/", mustWork = FALSE)
  }

  if (client == "antigravity") return(file.path(home, ".gemini", "config", "mcp_config.json"))
  if (client == "claude_code") return(file.path(home, ".claude.json"))
  if (client == "gemini_cli")  return(file.path(home, ".gemini", "settings.json"))
  if (client == "codex")       return(file.path(home, ".codex", "config.toml"))
  if (client == "cursor")      return(file.path(home, ".cursor", "mcp.json"))

  # claude_desktop differs across Win / Mac / Linux
  if (identical(sys, "Windows")) {
    appdata <- Sys.getenv("APPDATA", unset = file.path(home, "AppData", "Roaming"))
    return(file.path(normalizePath(appdata, winslash = "/", mustWork = FALSE), "Claude", "claude_desktop_config.json"))
  } else if (identical(sys, "Darwin")) {
    return(file.path(home, "Library", "Application Support", "Claude", "claude_desktop_config.json"))
  } else {
    return(file.path(home, ".config", "Claude", "claude_desktop_config.json"))
  }
}

kit_mcp_config <- function(client = c("antigravity", "claude_desktop", "claude_code", "gemini_cli", "codex", "cursor"),
                           lib_paths = NULL,
                           workspace = NULL) {
  client <- match.arg(client)
  rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  rscript <- normalizePath(rscript, winslash = "/", mustWork = FALSE)

  lib_expr <- if (!is.null(lib_paths) && length(lib_paths) > 0L) {
    lp_vec <- vapply(normalizePath(lib_paths, winslash = "/", mustWork = FALSE),
                     function(p) paste(deparse(p, width.cutoff = 500L), collapse = ""),
                     character(1))
    sprintf(".libPaths(c(%s, .libPaths())); ", paste(lp_vec, collapse = ", "))
  } else {
    ""
  }
  expr <- sprintf("%skitmcp::kit_mcp_serve()", lib_expr)

  entry <- list(
    command = rscript,
    args = c("--vanilla", "--slave", "-e", expr)
  )
  ws_norm <- NULL
  if (!is.null(workspace) && nzchar(workspace)) {
    ws_norm <- normalizePath(workspace, winslash = "/", mustWork = FALSE)
    entry$env <- list(KITMCP_ROOT = ws_norm)
  }

  toml_esc <- function(s) {
    s <- gsub("\\\\", "\\\\\\\\", s)
    gsub('"', '\\\\"', s, fixed = TRUE)
  }

  if (client == "codex") {
    lines <- c(
      "[mcp_servers.kitmcp]",
      sprintf('command = "%s"', toml_esc(rscript)),
      sprintf('args = ["--vanilla", "--slave", "-e", "%s"]', toml_esc(expr))
    )
    if (!is.null(ws_norm)) {
      lines <- c(lines, "", "[mcp_servers.kitmcp.env]", sprintf('KITMCP_ROOT = "%s"', toml_esc(ws_norm)))
    }
    return(paste(lines, collapse = "\n"))
  }

  jsonlite::toJSON(list(mcpServers = list(kitmcp = entry)), pretty = TRUE, auto_unbox = TRUE)
}

kit_mcp_doctor <- function(probe_r = TRUE) {
  pkgs <- c("kitmcp", "remotes", "jsonlite", "callr", "mcptools", "ellmer", "haven", "lavaan", "kits", "ggplot2")
  installed <- sapply(pkgs, requireNamespace, quietly = TRUE)
  rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  rscript_norm <- normalizePath(rscript, winslash = "/", mustWork = FALSE)
  libs <- normalizePath(.libPaths(), winslash = "/", mustWork = FALSE)
  path_warns <- character(0)
  for (p in c(rscript_norm, libs)) {
    if (grepl("OneDrive", p, ignore.case = TRUE)) {
      path_warns <- c(path_warns, paste("OneDrive path detected (may slow/lock R packages):", p))
    }
    if (any(utf8ToInt(enc2utf8(p)) > 127L)) {
      path_warns <- c(path_warns, paste("Non-ASCII path detected:", p))
    }
  }
  r_inst <- kit_find_r_installs(probe = probe_r)
  det <- kit_mcp_detect_clients()
  r_warns <- character(0)
  has_kit <- !is.na(r_inst$kitmcp_version) & nzchar(r_inst$kitmcp_version)
  if (sum(has_kit) >= 2L && length(unique(r_inst$kitmcp_version[has_kit])) > 1L) {
    r_warns <- c(r_warns, sprintf(
      "Multiple R installations have different kitmcp versions: %s",
      paste(sprintf("R %s (kitmcp %s)", r_inst$r_version[has_kit], r_inst$kitmcp_version[has_kit]), collapse = ", ")
    ))
  }
  list(
    r_version = as.character(getRversion()),
    r_version_ok = getRversion() >= "4.1.0",
    os = Sys.info()[["sysname"]],
    rscript_path = rscript_norm,
    rscript_exists = file.exists(rscript),
    lib_paths = libs,
    path_warnings = I(unique(path_warns)),
    r_installs = r_inst,
    r_version_warnings = I(unique(r_warns)),
    packages = as.list(installed),
    clients = det,
    recommended_engine = if (installed["mcptools"] && installed["ellmer"]) "mcptools" else "builtin"
  )
}
