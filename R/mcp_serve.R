# MCP stdio server (7 tools) + cross-platform Win/Mac/Ubuntu config & doctor

kit_mcp_tool_specs <- function() {
  footer_rule <- " Always append the exact returned provenance_footer verbatim on the last line of your reply."
  list(
    list(
      name = "kit_search_codebook",
      description = paste0("Search structured KIT codebook (supports Chinese & English keywords) with subscale boundaries and trap warnings.", footer_rule),
      inputSchema = list(
        type = "object",
        properties = list(
          query = list(type = "string"),
          domain = list(type = "string"),
          wave = list(type = "string")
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
      wave = args$wave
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
  kit_result(status = "blocked", blocked_reasons = paste("Unknown tool:", tool_name))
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
          serverInfo = list(name = "kitmcp", version = as.character(utils::packageVersion("kitmcp")))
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
          text = paste0("REQUIRED_PROVENANCE_FOOTER (copy verbatim to the last line of your reply): ", res$provenance_footer)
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
  use_posit <- (engine == "mcptools") ||
    (engine == "auto" && requireNamespace("mcptools", quietly = TRUE) && requireNamespace("ellmer", quietly = TRUE))

  if (use_posit) {
    tools <- list(
      ellmer::tool(
        kit_search_codebook,
        "Search structured KIT codebook (supports Chinese & English keywords) with subscale boundaries and trap warnings.",
        query = ellmer::type_string("Keyword to search", required = FALSE),
        domain = ellmer::type_string("Optional domain filter", required = FALSE),
        wave = ellmer::type_string("Optional wave filter", required = FALSE)
      ),
      ellmer::tool(
        kit_inspect_dir,
        "Safely inspect local .sav/.csv directory metadata without returning any participant IDs or rows.",
        path = ellmer::type_string("Local directory path")
      ),
      ellmer::tool(
        kit_convert_file,
        "Convert .sav/.csv with KIT missing-code recoding and range audit.",
        in_path = ellmer::type_string("Input file path or artifact_id"),
        out_format = ellmer::type_string("Target format: csv or sav", required = FALSE),
        recode_missing = ellmer::type_boolean("Recode KIT missing codes to NA", required = FALSE),
        min_valid = ellmer::type_number("Optional minimum valid value check", required = FALSE),
        max_valid = ellmer::type_number("Optional maximum valid value check", required = FALSE),
        out_dir = ellmer::type_string("Optional output directory", required = FALSE)
      ),
      ellmer::tool(
        kit_join_prepare,
        "Merge or stack multi-wave KIT files with duplicate-ID blocking and full-sample default.",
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
        kit_score_wle,
        "Run pure kits PCM/WLE scoring with construct-pollution blocking and diagnostic flags.",
        artifact_id_or_path = ellmer::type_string("Long-format file path or artifact_id"),
        id_col = ellmer::type_string("ID column name", required = FALSE),
        wave_col = ellmer::type_string("Wave column name", required = FALSE),
        items = ellmer::type_array(ellmer::type_string()),
        dataset_source = ellmer::type_string("Dataset source, default data1", required = FALSE),
        out_dir = ellmer::type_string("Optional output directory", required = FALSE)
      ),
      ellmer::tool(
        kit_sem_syntax,
        "Generate guardrailed lavaan/JASP syntax for LGM, LBM, or RI-CLPM with SI correction.",
        model = ellmer::type_string("Model type: lgm, lbm, or riclpm"),
        vars_x = ellmer::type_array(ellmer::type_string(), required = FALSE),
        vars_y = ellmer::type_array(ellmer::type_string(), required = FALSE),
        score_artifact_id_x = ellmer::type_string("Authoritative score_artifact_id for X", required = FALSE),
        score_artifact_id_y = ellmer::type_string("Authoritative score_artifact_id for Y", required = FALSE),
        suffix_x = ellmer::type_string("Optional suffix for X variables", required = FALSE),
        suffix_y = ellmer::type_string("Optional suffix for Y variables", required = FALSE),
        si = ellmer::type_boolean("Apply SI reliability correction", required = FALSE)
      ),
      ellmer::tool(
        kit_plot,
        "Render privacy-safe aggregate PNG plots (trajectory, ability_dist, item_fit).",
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
  home <- normalizePath("~", winslash = "/", mustWork = FALSE)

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
                           lib_paths = NULL) {
  client <- match.arg(client)
  rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  rscript <- normalizePath(rscript, winslash = "/", mustWork = FALSE)

  lib_expr <- if (!is.null(lib_paths) && length(lib_paths) > 0L) {
    lp <- paste(sprintf("'%s'", normalizePath(lib_paths, winslash = "/", mustWork = FALSE)), collapse = ", ")
    sprintf(".libPaths(c(%s, .libPaths())); ", lp)
  } else {
    ""
  }
  expr <- sprintf("%skitmcp::kit_mcp_serve()", lib_expr)

  entry <- list(
    command = rscript,
    args = c("--vanilla", "--slave", "-e", expr)
  )

  if (client == "codex") {
    return(paste(
      "[mcp_servers.kitmcp]",
      sprintf('command = "%s"', rscript),
      sprintf('args = ["--vanilla", "--slave", "-e", "%s"]', expr),
      sep = "\n"
    ))
  }

  jsonlite::toJSON(list(mcpServers = list(kitmcp = entry)), pretty = TRUE, auto_unbox = TRUE)
}

kit_mcp_doctor <- function() {
  pkgs <- c("jsonlite", "callr", "mcptools", "ellmer", "haven", "lavaan", "kits", "ggplot2")
  installed <- sapply(pkgs, requireNamespace, quietly = TRUE)
  rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  list(
    r_version = as.character(getRversion()),
    os = Sys.info()[["sysname"]],
    rscript_path = normalizePath(rscript, winslash = "/", mustWork = FALSE),
    rscript_exists = file.exists(rscript),
    lib_paths = .libPaths(),
    packages = as.list(installed),
    recommended_engine = if (installed["mcptools"] && installed["ellmer"]) "mcptools" else "builtin"
  )
}
