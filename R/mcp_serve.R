# MCP stdio server (12 tools) + cross-platform Win/Mac/Ubuntu config & doctor

kit_mcp_tool_specs <- function() {
  list(
    list(
      name = "kit_search_codebook",
      description = "Search full 2,603-item KIT codebook (parent/\u5bb6\u9577, childcare_teacher/\u6559\u4fdd\u8001\u5e2b, child_adolescent/\u5152\u5c11) with AND-first Chinese/English search, wave token matching, offset pagination (default limit=20), subscale boundaries, and trap warnings.",
      inputSchema = list(
        type = "object",
        properties = list(
          query = list(type = "string", description = "1-3 short Chinese/English keywords (e.g. '\u8a9e\u8a00', '\u60c5\u7dd2\u8abf\u7bc0', '\u53cd\u5411'); avoid full sentences."),
          domain = list(type = "string", description = "Optional domain or subscale filter."),
          wave = list(type = "string", description = "Optional wave filter (e.g. 'M24', '24M', '3\u6b72', 'M36')."),
          respondent = list(type = "string", description = "Optional respondent filter: parent (\u5bb6\u9577), childcare_teacher (\u8001\u5e2b/\u6559\u4fdd), or child_adolescent (\u5152\u7ae5/\u5152\u5c11)."),
          limit = list(type = "integer", description = "Max items returned per page (default 20, max 80)."),
          offset = list(type = "integer", description = "Pagination offset (default 0)."),
          reverse_only = list(type = "boolean", description = "Return only reverse-coded items."),
          pcm_only = list(type = "boolean", description = "Return only PCM-eligible items."),
          include_label = list(type = "boolean", description = "Include truncated item labels (default TRUE).")
        )
      )
    ),
    list(
      name = "kit_inspect_dir",
      description = "Safely inspect local .sav/.csv directory metadata without returning any participant IDs or rows.",
      inputSchema = list(
        type = "object",
        properties = list(
          path = list(type = "string"),
          deep_scan = list(type = "boolean", description = "If TRUE, read full files for exact missing counts (default FALSE for fast schema/sample scan).")
        ),
        required = list("path")
      )
    ),
    list(
      name = "kit_convert_file",
      description = "Convert .sav/.csv with KIT missing-code recoding and range audit; returns opaque artifact_id.",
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
      description = "Merge or stack multi-wave KIT files with duplicate-ID blocking and full-sample default; returns opaque artifact_id.",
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
      description = "Run pure kits PCM/WLE scoring with construct-pollution blocking, reverse-item guard, BFS connectivity, and diagnostic flags.",
      inputSchema = list(
        type = "object",
        properties = list(
          artifact_id_or_path = list(type = "string"),
          id_col = list(type = "string"),
          wave_col = list(type = "string"),
          items = list(type = "array", items = list(type = "string")),
          dataset_source = list(type = "string", description = "Default 'auto' (allows any single source, blocks cross-source mixing)."),
          already_reverse_coded = list(type = "boolean", description = "Set TRUE only after reverse-coded items have been reversed."),
          out_dir = list(type = "string")
        ),
        required = list("artifact_id_or_path", "items")
      )
    ),
    list(
      name = "kit_sem_syntax",
      description = "Generate guardrailed lavaan/JASP syntax for LGM, Latent Basis LBM, or RI-CLPM with SI correction. Default SI presets: 'wle_bechger' (WLE + Bechger) or 'sum_omega' (Sum score + Omega); 'custom' allowed without blocking.",
      inputSchema = list(
        type = "object",
        properties = list(
          model = list(type = "string", enum = list("lgm", "lbm", "riclpm")),
          si_preset = list(type = "string", enum = list("wle_bechger", "sum_omega", "custom"), description = "Default SI pair: 'wle_bechger' (WLE + Bechger) or 'sum_omega' (Sum score + Omega); 'custom' for user-specified pairings."),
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
          si = list(type = "boolean"),
          out_dir = list(type = "string")
        ),
        required = list("model")
      )
    ),
    list(
      name = "kit_plot",
      description = "Render privacy-safe aggregate PNG plots (trajectory, ability_dist, item_fit, item_map) from score_artifact_id.",
      inputSchema = list(
        type = "object",
        properties = list(
          kind = list(type = "string", enum = list("trajectory", "ability_dist", "item_fit", "item_map")),
          score_artifact_id = list(type = "string"),
          title = list(type = "string"),
          out_dir = list(type = "string")
        ),
        required = list("kind", "score_artifact_id")
      )
    ),
    list(
      name = "kit_check_drift",
      description = "Check cross-wave item drift using kits::kits_drift() with privacy-safe summary table and reproducible R code.",
      inputSchema = list(
        type = "object",
        properties = list(
          artifact_id_or_path = list(type = "string"),
          items = list(type = "array", items = list(type = "string")),
          wave_col = list(type = "string"),
          ref_wave = list(type = "string"),
          target_wave = list(type = "string"),
          cut = list(type = "number"),
          min_n = list(type = "integer"),
          already_reverse_coded = list(type = "boolean"),
          out_dir = list(type = "string")
        ),
        required = list("artifact_id_or_path", "items")
      )
    ),
    list(
      name = "kit_check_dif",
      description = "Check group Differential Item Functioning (DIF) using kits::kits_dif() with n >= 10 per-group privacy gate.",
      inputSchema = list(
        type = "object",
        properties = list(
          artifact_id_or_path = list(type = "string"),
          items = list(type = "array", items = list(type = "string")),
          group_col = list(type = "string"),
          wave_col = list(type = "string"),
          wave = list(type = "string"),
          already_reverse_coded = list(type = "boolean"),
          out_dir = list(type = "string")
        ),
        required = list("artifact_id_or_path", "items", "group_col")
      )
    ),
    list(
      name = "kit_install_package",
      description = "Check install status of kitmcp whitelisted on-demand R packages (lme4, lmerTest, glmmTMB, survey, mice, semTools, tidySEM, mxsem, mclust, tidyLPA, poLCA, emmeans, broom, broom.mixed, performance, effectsize, report, parameters, lavaanExtra, flextable, DBI, RSQLite, mgcv, RTMB, rstan, cmdstanr, brms, rjags, R2jags, mirt, TAM, psychotools, dexter, eRm, cNORM) and install them ONLY after explicit user consent (user_confirmed = TRUE). Refuses unlisted packages.",
      inputSchema = list(
        type = "object",
        properties = list(
          packages = list(type = "array", items = list(type = "string"), description = "One or more R package names to check or install."),
          user_confirmed = list(type = "boolean", description = "Must be FALSE when checking status; set TRUE ONLY after the user explicitly agrees to install the missing whitelisted package(s)."),
          repos = list(type = "array", items = list(type = "string"), description = "Optional custom repository URLs.")
        ),
        required = list("packages")
      )
    ),
    list(
      name = "kit_export_jasp",
      description = "Export a privacy-safe, double-click-ready JASP (.jasp) SEM archive containing validated dataset + lavaan models (auto-extracts observed variables, recodes KIT missing codes, validates syntax). Users open the .jasp file in JASP to compute results automatically.",
      inputSchema = list(
        type = "object",
        properties = list(
          artifact_id_or_path = list(type = "string", description = "Dataset file path (.csv/.sav) or opaque artifact_id."),
          models = list(
            type = "array",
            description = "Array of SEM model objects, each with name, syntax (lavaan), and optional analysis_title.",
            items = list(
              type = "object",
              properties = list(
                name = list(type = "string"),
                syntax = list(type = "string"),
                analysis_title = list(type = "string")
              ),
              required = list("name", "syntax")
            )
          ),
          out_path = list(type = "string", description = "Optional output .jasp file path inside workspace."),
          out_dir = list(type = "string", description = "Optional output directory."),
          title = list(type = "string", description = "Default JASP analysis card title."),
          estimator = list(type = "string", enum = list("default", "ml", "mlr", "mlm", "wlsmv", "dwls", "gls", "uls")),
          missing = list(type = "string", enum = list("fiml", "listwise")),
          standardized = list(type = "boolean"),
          additional_fit_measures = list(type = "boolean"),
          path_plot = list(type = "boolean"),
          recode_missing = list(type = "boolean")
        ),
        required = list("artifact_id_or_path", "models")
      )
    ),
    list(
      name = "kit_sem_run",
      description = "Fit one or more lavaan SEM/CFA/LGM/RI-CLPM models with token-minimal Markdown summaries by default: returns side-by-side fit indices, key parameters only (regressions, latent means, latent variances/covariances, defined params), factor loading summary ranges, automatic anomaly alerts (non-convergence, Heywood negative variances, low loadings < 0.40), and saves the full parameter table to a local CSV artifact.",
      inputSchema = list(
        type = "object",
        properties = list(
          artifact_id_or_path = list(type = "string", description = "Dataset file path (.csv/.sav) or opaque artifact_id."),
          models = list(
            type = "array",
            description = "Array of SEM model objects, each with name and lavaan syntax.",
            items = list(
              type = "object",
              properties = list(
                name = list(type = "string"),
                syntax = list(type = "string")
              ),
              required = list("name", "syntax")
            )
          ),
          estimator = list(type = "string", description = "lavaan estimator (default 'MLR')."),
          missing = list(type = "string", description = "Missing data handling: 'fiml' (default) or 'listwise'."),
          recode_missing = list(type = "boolean", description = "Recode KIT missing codes (7777/8888/9995/9996/9999) to NA (default TRUE)."),
          include_loadings = list(type = "string", enum = list("summary", "full"), description = "Default 'summary' (compact std.all min-max per factor) to save tokens; 'full' lists every loading."),
          save_full_csv = list(type = "boolean", description = "Save full parameterEstimates() table to local CSV artifact (default TRUE)."),
          out_dir = list(type = "string", description = "Optional output directory for full CSV artifact.")
        ),
        required = list("artifact_id_or_path", "models")
      )
    )
  )
}

kit_mcp_dispatch <- function(tool_name, args) {
  if (is.null(args)) args <- list()
  if (tool_name == "kit_search_codebook") {
    return(kit_search_codebook(
      query = if (!is.null(args[["query"]])) args[["query"]] else "",
      domain = args[["domain"]],
      wave = args[["wave"]],
      respondent = args[["respondent"]],
      limit = if (!is.null(args[["limit"]])) as.integer(args[["limit"]]) else 20L,
      offset = if (!is.null(args[["offset"]])) as.integer(args[["offset"]]) else 0L,
      reverse_only = isTRUE(args[["reverse_only"]]),
      pcm_only = isTRUE(args[["pcm_only"]]),
      include_label = if (!is.null(args[["include_label"]])) isTRUE(args[["include_label"]]) else TRUE
    ))
  }
  if (tool_name == "kit_inspect_dir") {
    return(kit_inspect_dir(
      path = args[["path"]],
      deep_scan = isTRUE(args[["deep_scan"]])
    ))
  }
  if (tool_name == "kit_convert_file") {
    return(kit_convert_file(
      in_path = args[["in_path"]],
      out_format = if (!is.null(args[["out_format"]])) args[["out_format"]] else "csv",
      recode_missing = if (!is.null(args[["recode_missing"]])) isTRUE(args[["recode_missing"]]) else TRUE,
      min_valid = if (!is.null(args[["min_valid"]])) as.numeric(args[["min_valid"]]) else NULL,
      max_valid = if (!is.null(args[["max_valid"]])) as.numeric(args[["max_valid"]]) else NULL,
      out_dir = args[["out_dir"]]
    ))
  }
  if (tool_name == "kit_join_prepare") {
    return(kit_join_prepare(
      files = unlist(args[["files"]]),
      waves = unlist(args[["waves"]]),
      id_col = if (!is.null(args[["id_col"]])) args[["id_col"]] else "id",
      keep_cols = if (!is.null(args[["keep_cols"]])) unlist(args[["keep_cols"]]) else NULL,
      mode = if (!is.null(args[["mode"]])) args[["mode"]] else "wide",
      join_type = if (!is.null(args[["join_type"]])) args[["join_type"]] else "full",
      recode_missing = if (!is.null(args[["recode_missing"]])) isTRUE(args[["recode_missing"]]) else TRUE,
      out_dir = args[["out_dir"]]
    ))
  }
  if (tool_name == "kit_score_wle") {
    return(kit_score_wle(
      artifact_id_or_path = args[["artifact_id_or_path"]],
      id_col = if (!is.null(args[["id_col"]])) args[["id_col"]] else "id",
      wave_col = if (!is.null(args[["wave_col"]])) args[["wave_col"]] else "wave",
      items = unlist(args[["items"]]),
      dataset_source = if (!is.null(args[["dataset_source"]])) args[["dataset_source"]] else "auto",
      already_reverse_coded = isTRUE(args[["already_reverse_coded"]]),
      out_dir = args[["out_dir"]]
    ))
  }
  if (tool_name == "kit_sem_syntax") {
    return(kit_sem_syntax(
      model = args[["model"]],
      vars_x = if (!is.null(args[["vars_x"]])) unlist(args[["vars_x"]]) else NULL,
      vars_y = if (!is.null(args[["vars_y"]])) unlist(args[["vars_y"]]) else NULL,
      score_artifact_id_x = args[["score_artifact_id_x"]],
      score_artifact_id_y = args[["score_artifact_id_y"]],
      suffix_x = if (!is.null(args[["suffix_x"]])) args[["suffix_x"]] else "",
      suffix_y = if (!is.null(args[["suffix_y"]])) args[["suffix_y"]] else "",
      error_vars_x = if (!is.null(args[["error_vars_x"]])) as.numeric(unlist(args[["error_vars_x"]])) else NULL,
      error_vars_y = if (!is.null(args[["error_vars_y"]])) as.numeric(unlist(args[["error_vars_y"]])) else NULL,
      rel_x = if (!is.null(args[["rel_x"]])) as.numeric(unlist(args[["rel_x"]])) else NULL,
      rel_y = if (!is.null(args[["rel_y"]])) as.numeric(unlist(args[["rel_y"]])) else NULL,
      si = if (!is.null(args[["si"]])) isTRUE(args[["si"]]) else TRUE,
      si_preset = if (!is.null(args[["si_preset"]])) args[["si_preset"]] else "wle_bechger",
      out_dir = args[["out_dir"]]
    ))
  }
  if (tool_name == "kit_plot") {
    return(kit_plot(
      kind = args[["kind"]],
      score_artifact_id = args[["score_artifact_id"]],
      title = args[["title"]],
      out_dir = args[["out_dir"]]
    ))
  }
  if (tool_name == "kit_check_drift") {
    return(kit_check_drift(
      artifact_id_or_path = args[["artifact_id_or_path"]],
      items = unlist(args[["items"]]),
      wave_col = if (!is.null(args[["wave_col"]])) args[["wave_col"]] else "wave",
      ref_wave = args[["ref_wave"]],
      target_wave = args[["target_wave"]],
      cut = if (!is.null(args[["cut"]])) as.numeric(args[["cut"]]) else 2,
      min_n = if (!is.null(args[["min_n"]])) as.integer(args[["min_n"]]) else 30L,
      already_reverse_coded = isTRUE(args[["already_reverse_coded"]]),
      out_dir = args[["out_dir"]]
    ))
  }
  if (tool_name == "kit_check_dif") {
    return(kit_check_dif(
      artifact_id_or_path = args[["artifact_id_or_path"]],
      items = unlist(args[["items"]]),
      group_col = args[["group_col"]],
      wave_col = if (!is.null(args[["wave_col"]])) args[["wave_col"]] else "wave",
      wave = args[["wave"]],
      already_reverse_coded = isTRUE(args[["already_reverse_coded"]]),
      out_dir = args[["out_dir"]]
    ))
  }
  if (tool_name == "kit_install_package") {
    return(kit_install_package(
      packages = unlist(args[["packages"]]),
      user_confirmed = isTRUE(args[["user_confirmed"]]),
      repos = if (!is.null(args[["repos"]])) unlist(args[["repos"]]) else NULL
    ))
  }
  if (tool_name == "kit_export_jasp") {
    return(kit_export_jasp(
      artifact_id_or_path = args[["artifact_id_or_path"]],
      models = args[["models"]],
      out_path = args[["out_path"]],
      out_dir = args[["out_dir"]],
      title = if (!is.null(args[["title"]])) args[["title"]] else "KIT SEM Analysis",
      estimator = if (!is.null(args[["estimator"]])) args[["estimator"]] else "mlr",
      missing = if (!is.null(args[["missing"]])) args[["missing"]] else "fiml",
      standardized = if (!is.null(args[["standardized"]])) isTRUE(args[["standardized"]]) else TRUE,
      additional_fit_measures = if (!is.null(args[["additional_fit_measures"]])) isTRUE(args[["additional_fit_measures"]]) else TRUE,
      path_plot = isTRUE(args[["path_plot"]]),
      recode_missing = if (!is.null(args[["recode_missing"]])) isTRUE(args[["recode_missing"]]) else TRUE
    ))
  }
  if (tool_name == "kit_sem_run") {
    return(kit_sem_run(
      artifact_id_or_path = args[["artifact_id_or_path"]],
      models = args[["models"]],
      estimator = if (!is.null(args[["estimator"]])) args[["estimator"]] else "MLR",
      missing = if (!is.null(args[["missing"]])) args[["missing"]] else "fiml",
      recode_missing = if (!is.null(args[["recode_missing"]])) isTRUE(args[["recode_missing"]]) else TRUE,
      include_loadings = if (!is.null(args[["include_loadings"]])) args[["include_loadings"]] else "summary",
      save_full_csv = if (!is.null(args[["save_full_csv"]])) isTRUE(args[["save_full_csv"]]) else TRUE,
      out_dir = args[["out_dir"]]
    ))
  }
  kit_result(status = "blocked", blocked_reasons = paste("Unknown tool:", tool_name), source_tool = "kitmcp::mcp_serve")
}

# Answer with the client's protocol version when it is one this server speaks, else the newest
kit_mcp_protocol_version <- function(requested) {
  known <- c("2025-06-18", "2025-03-26", "2024-11-05")
  if (is.character(requested) && length(requested) == 1L && requested %in% known) requested else known[1L]
}

kit_mcp_serve_builtin <- function() {
  kit_ensure_utf8_locale()
  con_in <- file("stdin", open = "rb")
  on.exit(try(close(con_in), silent = TRUE), add = TRUE)

  send_json <- function(obj) {
    txt <- enc2utf8(as.character(jsonlite::toJSON(obj, auto_unbox = TRUE, null = "null", digits = NA)))
    writeLines(txt, con = stdout(), useBytes = TRUE)
    flush(stdout())
  }

  handle_one <- function(req) {
    # [[ ]] matches names exactly; $ would read "methodology" as "method"
    id <- req[["id"]]
    method <- req[["method"]]

    if (identical(method, "initialize")) {
      return(list(
        jsonrpc = "2.0",
        id = id,
        result = list(
          protocolVersion = kit_mcp_protocol_version(if (is.list(req[["params"]])) req[["params"]][["protocolVersion"]] else NULL),
          capabilities = list(tools = setNames(list(), character(0))),
          serverInfo = list(name = "kitmcp", version = as.character(utils::packageVersion("kitmcp"))),
          instructions = paste0(
            "After calling any kitmcp tool, always structure your reply in 4 parts: ",
            "(1) present numerical metrics and multi-wave/multi-file/multi-item reports as a Markdown table (never raw participant IDs/rows; use summary_table_md if provided), ",
            "(2) warnings or blocked_reasons if any, ",
            "(3) reproducible_r_code or lavaan_syntax if returned, and ",
            "(4) ALWAYS put the provenance_footer on the very last line of your reply: for a single tool copy it verbatim; when multiple kitmcp tools are called in one reply, merge them into ONE last line joining tool sources with ' + ', keeping the kitmcp version and accountability watermark once, and appending any deduplicated disclaimers under '\uff5c\u8b66\u8a9e\uff1a' separated by '\uff1b'. ",
            "3-tier package policy: (1) Core first: ALWAYS prefer kitmcp tools and kitverse core (kits, kitJoin, kitsUI, lavaan, haven, ggplot2, base R). ",
            "(2) Approved on-demand whitelist (not pre-installed: lme4, lmerTest, glmmTMB, survey, mice, semTools, tidySEM, mxsem, mclust, tidyLPA, poLCA, emmeans, broom, broom.mixed, performance, effectsize, report, parameters, lavaanExtra, flextable, mgcv, RTMB, rstan, cmdstanr, brms, rjags, R2jags, mirt, TAM, psychotools, dexter, eRm, cNORM): when an analysis needs one of these, first check with kit_install_package(packages=..., user_confirmed=FALSE); if not installed, ask the user for explicit consent before calling kit_install_package(packages=..., user_confirmed=TRUE) and completing the analysis. For standard KIT PCM/WLE workflows, still prefer kits over mirt/TAM/psychotools/dexter/eRm. ",
            "SEM reporting & visualization guidance: when the user asks for SEM analysis (lavaan), offer/use effectsize (Hu & Bentler 1999 fit cutoffs), report (report_performance/report_table), lavaanExtra (nice_fit, nice_lavaan, and lavaan_plot for path diagrams), and flextable (APA Word/HTML tables) as the primary reporting toolkit (asking consent via kit_install_package first if not installed). ",
            "(3) Unlisted external packages (e.g., ltm, sirt): do NOT invoke on your own; warn the user first and only proceed if they explicitly insist, with a disclaimer that results are not guaranteed to match kitverse expectations. ",
            "SI correction defaults: use one of two canonical pairs -- (1) 'wle_bechger' (WLE + Bechger reliability) or (2) 'sum_omega' (Sum score + McDonald's omega) -- unless the user explicitly asks for a custom pairing."
          )
        )
      ))
    } else if (identical(method, "notifications/initialized")) {
      return(NULL)
    } else if (identical(method, "ping")) {
      return(list(jsonrpc = "2.0", id = id, result = setNames(list(), character(0))))
    } else if (identical(method, "resources/list")) {
      return(list(jsonrpc = "2.0", id = id, result = list(resources = list())))
    } else if (identical(method, "resources/templates/list")) {
      return(list(jsonrpc = "2.0", id = id, result = list(resourceTemplates = list())))
    } else if (identical(method, "prompts/list")) {
      return(list(jsonrpc = "2.0", id = id, result = list(prompts = list())))
    } else if (identical(method, "logging/setLevel")) {
      return(list(jsonrpc = "2.0", id = id, result = setNames(list(), character(0))))
    } else if (is.character(method) && startsWith(method, "notifications/")) {
      return(NULL)
    } else if (identical(method, "tools/list")) {
      return(list(
        jsonrpc = "2.0",
        id = id,
        result = list(tools = kit_mcp_tool_specs())
      ))
    } else if (identical(method, "tools/call")) {
      params <- if (is.list(req[["params"]])) req[["params"]] else list()
      tname <- params[["name"]]
      targs <- if (is.list(params[["arguments"]])) params[["arguments"]] else list()
      # Anything a tool or a package prints would land on stdout, in the middle of the JSON
      # stream, and the client would drop the connection: send it to stderr instead
      res <- NULL
      printed <- utils::capture.output(
        res <- tryCatch(kit_mcp_dispatch(tname, targs), error = function(e) sanitize_error(e))
      )
      if (length(printed) > 0L) try(writeLines(printed, con = stderr()), silent = TRUE)
      payload_txt <- jsonlite::toJSON(res, auto_unbox = TRUE, null = "null", digits = NA)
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
      result <- list(content = content_blocks)
      # An internal error (not a refusal with reasons) is a failed tool call
      if (is.list(res) && is.list(res$data) && !is.null(res$data$error_code)) result$isError <- TRUE
      return(list(jsonrpc = "2.0", id = id, result = result))
    } else if (!is.null(id)) {
      return(list(
        jsonrpc = "2.0",
        id = id,
        error = list(code = -32601L, message = paste("Method not found:", method))
      ))
    }
    NULL
  }

  repeat {
    line <- readLines(con_in, n = 1L, warn = FALSE, encoding = "UTF-8")
    if (length(line) == 0L) break
    # Invalid UTF-8 bytes would stop trimws() and with it the server: replace them
    if (!isTRUE(validUTF8(line))) line <- iconv(line, "UTF-8", "UTF-8", sub = "\ufffd")
    if (is.na(line)) line <- ""
    line <- tryCatch(trimws(kit_mark_utf8(line)), error = function(e) "\u0001")
    if (!nzchar(line)) next

    req <- tryCatch(jsonlite::fromJSON(line, simplifyVector = FALSE), error = function(e) NULL)
    if (is.null(req)) {
      send_json(list(
        jsonrpc = "2.0",
        id = NULL,
        error = list(code = -32700L, message = "Parse error")
      ))
      next
    }

    # A batch (JSON array) gets an array of answers; anything that is not a request object gets
    # "Invalid Request" instead of stopping the server (R would stop on req$id of a string)
    is_req <- function(x) is.list(x) && !is.null(names(x)) && all(nzchar(names(x)))
    answer <- function(r) {
      invalid <- list(jsonrpc = "2.0", id = NULL, error = list(code = -32600L, message = "Invalid Request"))
      if (!is_req(r)) return(invalid)
      # An id must be a string or a number
      if (!is.null(r[["id"]]) && !((is.character(r[["id"]]) || is.numeric(r[["id"]])) && length(r[["id"]]) == 1L)) {
        return(invalid)
      }
      # A request without an id is a notification: never answered
      if (!("id" %in% names(r))) {
        try(handle_one(r), silent = TRUE)
        return(NULL)
      }
      rid <- if (is.null(r[["id"]]) || is.list(r[["id"]])) NULL else r[["id"]]
      tryCatch(handle_one(r), error = function(e) {
        try(sanitize_error(e), silent = TRUE)
        if (is.null(rid)) return(NULL)
        list(jsonrpc = "2.0", id = rid, error = list(code = -32603L, message = "Internal error"))
      })
    }
    out <- if (is.list(req) && is.null(names(req)) && length(req) == 0L) {
      # An empty batch is one Invalid Request
      list(jsonrpc = "2.0", id = NULL, error = list(code = -32600L, message = "Invalid Request"))
    } else if (is.list(req) && is.null(names(req))) {
      Filter(Negate(is.null), lapply(req, answer))
    } else {
      answer(req)
    }
    if (is.null(out) || (is.list(out) && is.null(names(out)) && length(out) == 0L)) next
    tryCatch(send_json(out), error = function(e) {
      send_json(list(jsonrpc = "2.0", id = NULL, error = list(code = -32603L, message = "Internal error")))
    })

  }
}

kit_mcp_serve <- function(engine = c("auto", "mcptools", "builtin")) {
  engine <- match.arg(engine)
  kit_ensure_utf8_locale()
  Sys.setenv(KITMCP_PERSIST_ARTIFACTS = "1")
  if (!nzchar(Sys.getenv("KITMCP_OUTPUT_DIR", unset = ""))) {
    out_default <- kit_default_output_dir()
    if (nzchar(out_default)) Sys.setenv(KITMCP_OUTPUT_DIR = out_default)
  }
  # "auto" is the builtin engine: installing mcptools/ellmer (Suggests) must not quietly switch the
  # server to an implementation without the instructions and provenance block. Opt in with
  # engine = "mcptools" or KITMCP_ENGINE=mcptools.
  if (engine == "auto" && identical(tolower(Sys.getenv("KITMCP_ENGINE", "")), "mcptools")) engine <- "mcptools"
  use_posit <- engine == "mcptools" &&
    requireNamespace("mcptools", quietly = TRUE) && requireNamespace("ellmer", quietly = TRUE)

  if (use_posit) {
    safe_wrap <- function(fn) {
      function(...) tryCatch(fn(...), error = function(e) sanitize_error(e))
    }
    tools <- list(
      ellmer::tool(
        safe_wrap(kit_search_codebook),
        "Search full 2,603-item KIT codebook (parent, childcare_teacher, child_adolescent) with AND-first search, wave matching, offset pagination, and trap warnings.",
        query = ellmer::type_string("1-3 short Chinese/English keywords", required = FALSE),
        domain = ellmer::type_string("Optional domain/subscale filter", required = FALSE),
        wave = ellmer::type_string("Optional wave filter (e.g. M24, 24M, M36)", required = FALSE),
        respondent = ellmer::type_string("Optional respondent filter: parent, childcare_teacher, or child_adolescent (Chinese aliases supported)", required = FALSE),
        limit = ellmer::type_integer("Max items returned (default 20, max 80)", required = FALSE),
        offset = ellmer::type_integer("Pagination offset (default 0)", required = FALSE),
        reverse_only = ellmer::type_boolean("Return only reverse-coded items", required = FALSE),
        pcm_only = ellmer::type_boolean("Return only PCM-eligible items", required = FALSE),
        include_label = ellmer::type_boolean("Include truncated item labels (default TRUE)", required = FALSE)
      ),
      ellmer::tool(
        safe_wrap(kit_inspect_dir),
        "Safely inspect local .sav/.csv directory metadata without returning any participant IDs or rows.",
        path = ellmer::type_string("Local directory path"),
        deep_scan = ellmer::type_boolean("Full-file missing scan (default FALSE)", required = FALSE)
      ),
      ellmer::tool(
        safe_wrap(kit_convert_file),
        "Convert .sav/.csv with KIT missing-code recoding and range audit.",
        in_path = ellmer::type_string("Input file path or artifact_id"),
        out_format = ellmer::type_string("Target format: csv or sav", required = FALSE),
        recode_missing = ellmer::type_boolean("Recode KIT missing codes to NA", required = FALSE),
        min_valid = ellmer::type_number("Optional minimum valid value check", required = FALSE),
        max_valid = ellmer::type_number("Optional maximum valid value check", required = FALSE),
        out_dir = ellmer::type_string("Optional output directory", required = FALSE)
      ),
      ellmer::tool(
        safe_wrap(kit_join_prepare),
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
        safe_wrap(kit_score_wle),
        "Run pure kits PCM/WLE scoring with construct-pollution blocking, reverse-item guard, and diagnostic flags.",
        artifact_id_or_path = ellmer::type_string("Long-format file path or artifact_id"),
        id_col = ellmer::type_string("ID column name", required = FALSE),
        wave_col = ellmer::type_string("Wave column name", required = FALSE),
        items = ellmer::type_array(ellmer::type_string()),
        dataset_source = ellmer::type_string("Dataset source, default auto", required = FALSE),
        already_reverse_coded = ellmer::type_boolean("Set TRUE only after reversing reverse-coded items", required = FALSE),
        out_dir = ellmer::type_string("Optional output directory", required = FALSE)
      ),
      ellmer::tool(
        safe_wrap(kit_sem_syntax),
        "Generate guardrailed lavaan/JASP syntax for LGM, LBM, or RI-CLPM with SI correction.",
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
        si = ellmer::type_boolean("Apply SI reliability correction", required = FALSE),
        si_preset = ellmer::type_string("Default SI pair: wle_bechger, sum_omega, or custom", required = FALSE),
        out_dir = ellmer::type_string("Optional output directory", required = FALSE)
      ),
      ellmer::tool(
        safe_wrap(kit_plot),
        "Render privacy-safe aggregate PNG plots (trajectory, ability_dist, item_fit, item_map).",
        kind = ellmer::type_string("Plot kind: trajectory, ability_dist, item_fit, or item_map"),
        score_artifact_id = ellmer::type_string("score_artifact_id from kit_score_wle"),
        title = ellmer::type_string("Optional plot title", required = FALSE),
        out_dir = ellmer::type_string("Optional output directory", required = FALSE)
      ),
      ellmer::tool(
        safe_wrap(kit_check_drift),
        "Check cross-wave item drift using kits::kits_drift().",
        artifact_id_or_path = ellmer::type_string("Long-format file path or artifact_id"),
        items = ellmer::type_array(ellmer::type_string()),
        wave_col = ellmer::type_string("Wave column name", required = FALSE),
        ref_wave = ellmer::type_string("Reference wave name", required = FALSE),
        target_wave = ellmer::type_string("Target wave name", required = FALSE),
        cut = ellmer::type_number("Drift residual cutoff (default 2)", required = FALSE),
        min_n = ellmer::type_integer("Minimum sample size (default 30)", required = FALSE),
        already_reverse_coded = ellmer::type_boolean("Set TRUE only after reversing reverse-coded items", required = FALSE),
        out_dir = ellmer::type_string("Optional output directory", required = FALSE)
      ),
      ellmer::tool(
        safe_wrap(kit_check_dif),
        "Check group Differential Item Functioning (DIF) using kits::kits_dif().",
        artifact_id_or_path = ellmer::type_string("File path or artifact_id"),
        items = ellmer::type_array(ellmer::type_string()),
        group_col = ellmer::type_string("Grouping column name"),
        wave_col = ellmer::type_string("Wave column name", required = FALSE),
        wave = ellmer::type_string("Optional single wave filter", required = FALSE),
        already_reverse_coded = ellmer::type_boolean("Set TRUE only after reversing reverse-coded items", required = FALSE),
        out_dir = ellmer::type_string("Optional output directory", required = FALSE)
      ),
      ellmer::tool(
        safe_wrap(kit_install_package),
        "Check or install approved kitmcp on-demand whitelisted R packages ONLY after explicit user consent (user_confirmed = TRUE).",
        packages = ellmer::type_array(ellmer::type_string()),
        user_confirmed = ellmer::type_boolean("Set FALSE to check status; set TRUE only after explicit user consent", required = FALSE),
        repos = ellmer::type_array(ellmer::type_string(), required = FALSE)
      ),
      ellmer::tool(
        safe_wrap(kit_export_jasp),
        "Export a privacy-safe, double-click-ready JASP (.jasp) SEM archive containing validated dataset and lavaan models.",
        artifact_id_or_path = ellmer::type_string("Dataset file path (.csv/.sav) or artifact_id"),
        models = ellmer::type_array(ellmer::type_object(
          name = ellmer::type_string("Model name"),
          syntax = ellmer::type_string("lavaan model syntax"),
          analysis_title = ellmer::type_string("Optional JASP analysis card title", required = FALSE)
        )),
        out_path = ellmer::type_string("Optional output .jasp file path", required = FALSE),
        out_dir = ellmer::type_string("Optional output directory", required = FALSE),
        title = ellmer::type_string("Default analysis card title", required = FALSE),
        estimator = ellmer::type_string("SEM estimator (default mlr)", required = FALSE),
        missing = ellmer::type_string("Missing handling: fiml or listwise", required = FALSE),
        standardized = ellmer::type_boolean("Include standardized estimates", required = FALSE),
        additional_fit_measures = ellmer::type_boolean("Include additional fit measures", required = FALSE),
        path_plot = ellmer::type_boolean("Enable JASP path plot", required = FALSE),
        recode_missing = ellmer::type_boolean("Recode KIT missing codes to NA", required = FALSE)
      ),
      ellmer::tool(
        safe_wrap(kit_sem_run),
        "Fit one or more lavaan SEM/CFA/LGM/RI-CLPM models with token-minimal key-parameter Markdown summaries, automatic anomaly alerts, and full CSV export.",
        artifact_id_or_path = ellmer::type_string("Dataset file path (.csv/.sav) or artifact_id"),
        models = ellmer::type_array(ellmer::type_object(
          name = ellmer::type_string("Model name"),
          syntax = ellmer::type_string("lavaan model syntax")
        )),
        estimator = ellmer::type_string("lavaan estimator (default MLR)", required = FALSE),
        missing = ellmer::type_string("Missing handling: fiml or listwise", required = FALSE),
        recode_missing = ellmer::type_boolean("Recode KIT missing codes to NA", required = FALSE),
        include_loadings = ellmer::type_string("summary (default) or full", required = FALSE),
        save_full_csv = ellmer::type_boolean("Save full parameter table to local CSV", required = FALSE),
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

  if (client == "antigravity") {
    # Antigravity reads ~/.gemini/antigravity/mcp_config.json; newer builds link it to
    # ~/.gemini/config/mcp_config.json. Use the file Antigravity actually has.
    ag <- file.path(home, ".gemini", "antigravity", "mcp_config.json")
    cfg <- file.path(home, ".gemini", "config", "mcp_config.json")
    if (file.exists(ag) && !nzchar(Sys.readlink(ag))) return(ag)
    if (!file.exists(cfg) && dir.exists(dirname(ag)) && !dir.exists(dirname(cfg))) return(ag)
    return(cfg)
  }
  if (client == "claude_code") return(file.path(home, ".claude.json"))
  if (client == "gemini_cli")  return(file.path(home, ".gemini", "settings.json"))
  if (client == "codex")       return(file.path(home, ".codex", "config.toml"))
  if (client == "cursor")      return(file.path(home, ".cursor", "mcp.json"))

  # claude_desktop differs across Win / Mac / Linux
  if (identical(sys, "Windows")) {
    # The Microsoft Store (MSIX) build reads a virtualised AppData under Packages
    store <- Sys.glob(file.path(
      normalizePath(Sys.getenv("LOCALAPPDATA", unset = file.path(home, "AppData", "Local")), winslash = "/", mustWork = FALSE),
      "Packages", "Claude_*", "LocalCache", "Roaming", "Claude"
    ))
    appdata <- Sys.getenv("APPDATA", unset = file.path(home, "AppData", "Roaming"))
    classic <- file.path(normalizePath(appdata, winslash = "/", mustWork = FALSE), "Claude", "claude_desktop_config.json")
    # A Store folder left from an earlier install must not win over the normal app: use it when it
    # has a config, or when the normal app has none
    store_cfg <- file.path(store, "claude_desktop_config.json")
    if (any(file.exists(store_cfg))) return(store_cfg[file.exists(store_cfg)][1L])
    if (length(store) > 0L && !file.exists(classic)) return(store_cfg[1L])
    return(classic)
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
  if (is.null(lib_paths)) lib_paths <- ktv_session_lib_paths()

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
    ws_norm <- kit_clean_path(workspace)
    entry$env <- list(KITMCP_ROOT = ws_norm)
  }
  if (.Platform$OS.type != "windows") {
    if (is.null(entry$env)) entry$env <- list()
    entry$env$LANG <- "en_US.UTF-8"
    entry$env$LC_CTYPE <- "en_US.UTF-8"
  }

  toml_esc <- ktv_toml_escape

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
  ws_roots <- kit_workspace_roots()
  ws_warns <- character(0)
  if (!nzchar(Sys.getenv("KITMCP_ROOT", unset = ""))) {
    ws_warns <- c(ws_warns, paste0(
      "No workspace locked (KITMCP_ROOT unset): desktop AI apps will use ", ws_roots[1L],
      ". Data elsewhere (D:/, USB, network drive) is blocked; use kit_mcp_register(workspace = ...)."
    ))
  }
  writable <- function(d) dir.exists(d) && file.access(d, 2L) == 0L
  for (r in ws_roots) {
    if (!dir.exists(r)) ws_warns <- c(ws_warns, paste("Workspace folder does not exist:", r))
    else if (!writable(r)) ws_warns <- c(ws_warns, paste("Workspace folder is not writable (results cannot be saved):", r))
  }
  if (!writable(tempdir())) ws_warns <- c(ws_warns, paste("Temporary folder is not writable:", tempdir()))
  cfg_dirs <- unique(dirname(det$config_path[det$detected]))
  for (d in cfg_dirs) {
    if (dir.exists(d) && !writable(d)) {
      ws_warns <- c(ws_warns, paste("AI client config folder is not writable (registration will fail):", d))
    }
  }
  # A registration can outlive its R: Deep Freeze, a roaming profile on another PC, or an R upgrade
  reg_rows <- det[det$registered & !is.na(det$registered_command), , drop = FALSE]
  for (i in seq_len(nrow(reg_rows))) {
    cmd <- reg_rows$registered_command[i]
    # A bare "Rscript" is found on PATH
    if (!grepl("[/\\\\]", cmd) && nzchar(Sys.which(cmd))) next
    libs <- ktv_registered_lib_paths(reg_rows$client[i], reg_rows$config_path[i])
    gone <- libs[!dir.exists(libs)]
    if (length(gone) > 0L) {
      ws_warns <- c(ws_warns, sprintf(
        "%s loads kitmcp from a library that no longer exists (%s); run kitmcp::kit_mcp_register() again.",
        reg_rows$client[i], paste(gone, collapse = ", ")
      ))
    }
    if (!file.exists(cmd)) {
      ws_warns <- c(ws_warns, sprintf(
        "%s points to an Rscript that does not exist on this computer (%s); run kitmcp::kit_mcp_register() again.",
        reg_rows$client[i], reg_rows$registered_command[i]
      ))
    }
  }
  list(
    r_version = as.character(getRversion()),
    r_version_ok = getRversion() >= "4.1.0",
    workspace_roots = ws_roots,
    workspace_warnings = I(unique(ws_warns)),
    os = Sys.info()[["sysname"]],
    rscript_path = rscript_norm,
    rscript_exists = file.exists(rscript),
    lib_paths = libs,
    path_warnings = I(unique(path_warns)),
    r_installs = r_inst,
    r_version_warnings = I(unique(r_warns)),
    packages = as.list(installed),
    clients = det,
    recommended_engine = "builtin"
  )
}
