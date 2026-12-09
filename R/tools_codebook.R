# Structured KIT codebook and construct-pollution guardrail (with subscale_group)

kit_codebook_curated_overrides <- function() {
  lan_a <- data.frame(
    var_name = sprintf("lanA%02d", 1:6),
    domain = "lan",
    subscale_group = "lan",
    subscale = c(rep("prelinguistic", 4), "comprehension", "expression"),
    label_zh = c(rep("\u8a9e\u8a00\u767c\u5c55 \u524d\u8a9e\u8a00\u671f\u6e9d\u901a", 4), "\u8a9e\u8a00\u767c\u5c55 \u8a9e\u8a00\u7406\u89e3", "\u8a9e\u8a00\u767c\u5c55 \u8a9e\u8a00\u8868\u9054"),
    dataset_source = "data1",
    waves = "M24",
    scale_min = 1L,
    scale_max = 4L,
    missing_codes = "7777,8888,9995,9996,9999",
    reverse_coded = FALSE,
    pcm_eligible = TRUE,
    trap_warning = "",
    stringsAsFactors = FALSE
  )

  lan_b <- data.frame(
    var_name = sprintf("lanB%02d", 1:9),
    domain = "lan",
    subscale_group = "lan",
    subscale = c("comprehension", rep("expression", 5), rep("emergent_literacy", 3)),
    label_zh = c("\u8a9e\u8a00\u767c\u5c55 \u8a9e\u8a00\u7406\u89e3", rep("\u8a9e\u8a00\u767c\u5c55 \u8a9e\u8a00\u8868\u9054", 5), rep("\u8a9e\u8a00\u767c\u5c55 \u8b80\u5beb\u840c\u767c", 3)),
    dataset_source = "data1",
    waves = "M36,M48,M60",
    scale_min = 1L,
    scale_max = 4L,
    missing_codes = "7777,8888,9995,9996,9999",
    reverse_coded = FALSE,
    pcm_eligible = TRUE,
    trap_warning = "",
    stringsAsFactors = FALSE
  )

  lan_c <- data.frame(
    var_name = sprintf("lanC%02d", 1:9),
    domain = "lan",
    subscale_group = "lan",
    subscale = c(rep("comprehension", 2), rep("expression", 4), rep("emergent_literacy", 3)),
    label_zh = c(rep("\u8a9e\u8a00\u767c\u5c55 \u8a9e\u8a00\u7406\u89e3 \u5171\u540c\u984c", 2), rep("\u8a9e\u8a00\u767c\u5c55 \u8a9e\u8a00\u8868\u9054 \u5171\u540c\u984c", 4), rep("\u8a9e\u8a00\u767c\u5c55 \u8b80\u5beb\u840c\u767c \u5171\u540c\u984c", 3)),
    dataset_source = "data1",
    waves = "M24,M36,M48,M60",
    scale_min = 1L,
    scale_max = 4L,
    missing_codes = "7777,8888,9995,9996,9999",
    reverse_coded = FALSE,
    pcm_eligible = TRUE,
    trap_warning = "Anchor items across M24-M60; lanC01 & lanC07 show drift at M60.",
    stringsAsFactors = FALSE
  )

  emo_au <- data.frame(
    var_name = c("socA08", "socA09", "socA10", "socB06", "socB10", "socB11", "socB12", "socC11", "socC12", "socC13", "socC18"),
    domain = "emo",
    subscale_group = "emo_au",
    subscale = c("awareness", "awareness", "understanding", "awareness", "understanding", "understanding", "understanding", "awareness", "awareness", "understanding", "understanding"),
    label_zh = c("\u60c5\u7dd2\u89ba\u5bdf", "\u60c5\u7dd2\u89ba\u5bdf", "\u60c5\u7dd2\u7406\u89e3", "\u60c5\u7dd2\u89ba\u5bdf", rep("\u60c5\u7dd2\u7406\u89e3", 3), rep("\u60c5\u7dd2\u89ba\u5bdf \u5171\u540c\u984c", 2), rep("\u60c5\u7dd2\u7406\u89e3 \u793e\u6703\u53c3\u7167 \u5171\u540c\u984c", 2)),
    dataset_source = "data1",
    waves = c(rep("M24", 3), rep("M36,M48,M60", 4), rep("M24,M36,M48,M60", 4)),
    scale_min = 1L,
    scale_max = 5L,
    missing_codes = "7777,8888,9995,9996,9999",
    reverse_coded = FALSE,
    pcm_eligible = TRUE,
    trap_warning = c("", "", "Underfit in PCM (infit ~1.60)", "Underfit in PCM (infit ~1.38)", rep("", 5), "Social referencing anchor", "Social referencing anchor"),
    stringsAsFactors = FALSE
  )

  emo_reg <- data.frame(
    var_name = sprintf("socB%02d", 13:16),
    domain = "emo",
    subscale_group = "emo_reg",
    subscale = "regulation",
    label_zh = "\u60c5\u7dd2\u8abf\u7bc0",
    dataset_source = "data1",
    waves = "M36,M48,M60",
    scale_min = 1L,
    scale_max = 5L,
    missing_codes = "7777,8888,9995,9996,9999",
    reverse_coded = FALSE,
    pcm_eligible = TRUE,
    trap_warning = "M36-M60 only; not administered at M24.",
    stringsAsFactors = FALSE
  )

  soc_neg <- data.frame(
    var_name = c("socB04", "socB05", "socC01", "socC06"),
    domain = "soc_negative",
    subscale_group = "soc_negative",
    subscale = "negative_emotion",
    label_zh = "\u8ca0\u5411\u60c5\u7dd2 \u7981\u7528\u65bc\u6b63\u5411\u60c5\u7dd2\u52a0\u7e3d",
    dataset_source = "data1",
    waves = "M36,M48,M60",
    scale_min = 1L,
    scale_max = 5L,
    missing_codes = "7777,8888,9995,9996,9999",
    reverse_coded = TRUE,
    pcm_eligible = FALSE,
    trap_warning = "BLOCKED from positive emo/soc sum: opposite direction (negative emotion). KIT manual prohibits summing all soc items.",
    stringsAsFactors = FALSE
  )

  data3_lan <- data.frame(
    var_name = sprintf("language%02d", 1:8),
    domain = "home_language_env",
    subscale_group = "home_language_env",
    subscale = "caregiver_language_use",
    label_zh = "\u6559\u4fdd\u554f\u5377 \u5bb6\u5ead\u8a9e\u8a00\u74b0\u5883 \u975e\u5e7c\u5152\u8a9e\u8a00\u767c\u5c55",
    dataset_source = "data3",
    waves = "M36,M48",
    scale_min = 1L,
    scale_max = 5L,
    missing_codes = "7777,8888,9995,9996,9999",
    reverse_coded = FALSE,
    pcm_eligible = FALSE,
    trap_warning = "TRAP: data3 language01-08 measures home language environment, NOT child language development. Never mix with data1 lan items.",
    stringsAsFactors = FALSE
  )

  rbind(lan_a, lan_b, lan_c, emo_au, emo_reg, soc_neg, data3_lan)
}

kit_codebook_table <- function() {
  rds_path <- system.file("extdata", "kit_codebook.rds", package = "kitmcp")
  if (!nzchar(rds_path) && file.exists("inst/extdata/kit_codebook.rds")) {
    rds_path <- "inst/extdata/kit_codebook.rds"
  }
  if (nzchar(rds_path) && file.exists(rds_path)) {
    mtime <- as.numeric(file.info(rds_path)$mtime)
    if (!is.null(.kitmcp_env$codebook_cache) &&
        identical(.kitmcp_env$codebook_mtime, mtime)) {
      return(.kitmcp_env$codebook_cache)
    }
    full <- readRDS(rds_path)
    .kitmcp_env$codebook_cache <- full
    .kitmcp_env$codebook_mtime <- mtime
    return(full)
  }

  if (!is.null(.kitmcp_env$codebook_cache)) {
    return(.kitmcp_env$codebook_cache)
  }
  curated <- kit_codebook_curated_overrides()
  curated$respondent_group <- ifelse(curated$dataset_source == "data3", "childcare_teacher", "parent")
  curated$item_type <- "MC"
  curated$is_curated <- TRUE
  .kitmcp_env$codebook_cache <- curated
  curated
}

normalize_respondent_arg <- function(x) {
  if (is.null(x) || !nzchar(trimws(x))) return(NULL)
  s <- tolower(trimws(as.character(x)))
  if (grepl("\u5bb6\u9577|\u7236\u6bcd|parent|data1", s)) return("parent")
  if (grepl("\u8001\u5e2b|\u6559\u5e2b|\u6559\u4fdd|\u4fdd\u6bcd|\u6258\u5b30|\u5e7c\u5152\u5712|teacher|childcare|data3", s)) return("childcare_teacher")
  if (grepl("\u5152\u7ae5|\u5152\u5c11|\u5b69\u5b50|\u9752\u5c11\u5e74|\u81ea\u9673|child_adolescent|adolescent|child", s)) return("child_adolescent")
  s
}

match_wave_tokens <- function(waves_col, wave_query) {
  q <- trimws(as.character(wave_query))
  ql <- tolower(q)
  # Map Chinese age expressions to month number
  month_num <- NA_integer_
  if (grepl("^[0-9]+\\s*\u6b72$", q)) {
    yr <- suppressWarnings(as.integer(gsub("[^0-9]", "", q)))
    if (is.finite(yr)) month_num <- yr * 12L
  } else if (grepl("^m?([0-9]+)(m|\u500b\u6708|\u6708)?$", ql)) {
    month_num <- suppressWarnings(as.integer(gsub("[^0-9]", "", ql)))
  }

  vapply(waves_col, function(wstr) {
    if (is.na(wstr) || !nzchar(wstr)) return(FALSE)
    toks <- trimws(unlist(strsplit(wstr, ",", fixed = TRUE)))
    toks_l <- tolower(toks)
    if (!is.na(month_num)) {
      re_m <- paste0("^(m", month_num, "($|_)|", month_num, "m)")
      return(any(grepl(re_m, toks_l)))
    }
    # Exact or prefix boundary match (never let M3 match M36)
    any(toks_l == ql | startsWith(toks_l, paste0(ql, "_")))
  }, logical(1L))
}

compress_waves_display <- function(waves_vec) {
  vapply(waves_vec, function(w) {
    if (is.na(w) || !nzchar(w)) return("")
    toks <- trimws(unlist(strsplit(w, ",", fixed = TRUE)))
    toks <- toks[nzchar(toks)]
    if (length(toks) <= 4L) return(paste(toks, collapse = ","))
    sprintf("%s..%s (%d\u6ce2)", toks[1L], toks[length(toks)], length(toks))
  }, character(1L), USE.NAMES = FALSE)
}

kit_search_codebook <- function(query = "",
                                domain = NULL,
                                wave = NULL,
                                respondent = NULL,
                                limit = 20L,
                                offset = 0L,
                                reverse_only = FALSE,
                                pcm_only = FALSE,
                                include_label = TRUE,
                                max_label_chars = 60L,
                                compact = TRUE) {
  cb <- kit_codebook_table()
  limit <- max(1L, min(as.integer(limit), 80L))
  offset <- max(0L, as.integer(offset))
  max_label_chars <- max(10L, min(as.integer(max_label_chars), 120L))

  resp_norm <- normalize_respondent_arg(respondent)
  if (!is.null(resp_norm)) {
    cb <- cb[tolower(cb$respondent_group) == tolower(resp_norm), , drop = FALSE]
  }
  if (!is.null(domain) && nzchar(trimws(domain))) {
    dl <- tolower(trimws(domain))
    cb <- cb[grepl(dl, tolower(cb$domain), fixed = TRUE) |
               grepl(dl, tolower(cb$subscale_group), fixed = TRUE) |
               grepl(dl, tolower(cb$subscale), fixed = TRUE), , drop = FALSE]
  }
  if (!is.null(wave) && nzchar(trimws(wave))) {
    cb <- cb[match_wave_tokens(cb$waves, wave), , drop = FALSE]
  }
  if (isTRUE(reverse_only)) {
    cb <- cb[isTRUE_vec(cb$reverse_coded), , drop = FALSE]
  }
  if (isTRUE(pcm_only)) {
    cb <- cb[isTRUE_vec(cb$pcm_eligible), , drop = FALSE]
  }

  score <- rep(0, nrow(cb))
  if (nrow(cb) > 0L && !is.null(query) && nzchar(trimws(query))) {
    # Split by whitespace or Chinese/English separators
    raw_terms <- unlist(strsplit(trimws(query), "[[:space:],\u3001\uff0c;\uff1b\u8207\u548c\u53ca/]+"))
    raw_terms <- raw_terms[nzchar(raw_terms)]
    # Drop pure generic filler tokens if other informative terms exist
    stop_re <- "^(\u5e6b\u6211|\u67e5\u8a62|\u984c\u76ee|\u554f\u5377|\u6709\u54ea\u4e9b|\u7684|\u5e6b\u6211\u67e5|kit)$"
    terms <- raw_terms[!grepl(stop_re, tolower(raw_terms))]
    if (length(terms) == 0L) terms <- raw_terms

    # Build per-term match matrix (n_rows x n_terms)
    n_cb <- nrow(cb)
    n_t <- length(terms)
    mat <- matrix(FALSE, nrow = n_cb, ncol = n_t)
    exact_boost <- numeric(n_cb)
    for (ti in seq_len(n_t)) {
      tm <- terms[ti]
      tm_l <- tolower(tm)
      in_var <- grepl(tm_l, tolower(cb$var_name), fixed = TRUE)
      in_grp <- grepl(tm_l, tolower(cb$domain), fixed = TRUE) |
        grepl(tm_l, tolower(cb$subscale_group), fixed = TRUE) |
        grepl(tm_l, tolower(cb$subscale), fixed = TRUE)
      in_lbl <- grepl(tm, cb$label_zh, fixed = TRUE)
      in_trap <- grepl(tm_l, tolower(cb$trap_warning), fixed = TRUE)
      in_rev <- grepl("\u53cd\u5411|reverse", tm_l) & isTRUE_vec(cb$reverse_coded)
      mat[, ti] <- in_var | in_grp | in_lbl | in_trap | in_rev
      exact_boost <- exact_boost + (2 * as.numeric(in_var) + 1.5 * as.numeric(in_grp))
    }
    term_hits <- rowSums(mat)
    # AND-first when multiple terms; fall back to OR if AND returns 0
    if (n_t > 1L && any(term_hits == n_t)) {
      keep <- term_hits == n_t
    } else {
      keep <- term_hits > 0L
    }
    is_cur <- if ("is_curated" %in% names(cb)) isTRUE_vec(cb$is_curated) else rep(FALSE, n_cb)
    has_trap <- nzchar(cb$trap_warning)
    score <- term_hits * 10 + exact_boost + ifelse(is_cur, 5, 0) + ifelse(has_trap, 3, 0)
    cb <- cb[keep, , drop = FALSE]
    score <- score[keep]
    if (nrow(cb) > 1L) {
      ord <- order(-score, cb$var_name)
      cb <- cb[ord, , drop = FALSE]
    }
  } else if (nrow(cb) > 1L) {
    is_cur <- if ("is_curated" %in% names(cb)) isTRUE_vec(cb$is_curated) else rep(FALSE, nrow(cb))
    ord <- order(-as.numeric(is_cur), -as.numeric(nzchar(cb$trap_warning)), cb$var_name)
    cb <- cb[ord, , drop = FALSE]
  }

  n_matched <- nrow(cb)
  warns <- character(0)
  if (n_matched == 0L) {
    warns <- c(warns, "No matching items found (\u67e5\u7121\u7b26\u5408\u984c\u76ee\uff1b\u5efa\u8b70\u6539\u7528 1-2 \u500b\u7c21\u77ed\u95dc\u9375\u8a5e\u6216\u653e\u5bec respondent/wave \u7be9\u9078\u689d\u4ef6).")
  }

  matched_summary <- if (n_matched > 0L) {
    grp_key <- paste0(cb$respondent_group, " | ", ifelse(nzchar(cb$subscale_group), cb$subscale_group, "(ungrouped)"))
    tb <- sort(table(grp_key), decreasing = TRUE)
    top_tb <- utils::head(tb, 12L)
    data.frame(
      group = names(top_tb),
      n_items = as.integer(top_tb),
      stringsAsFactors = FALSE
    )
  } else {
    data.frame(group = character(0), n_items = integer(0), stringsAsFactors = FALSE)
  }

  start_idx <- offset + 1L
  if (n_matched == 0L || start_idx > n_matched) {
    cb_out <- cb[0, , drop = FALSE]
    truncated <- FALSE
  } else {
    end_idx <- min(n_matched, offset + limit)
    cb_out <- cb[start_idx:end_idx, , drop = FALSE]
    truncated <- end_idx < n_matched
    if (truncated) {
      warns <- c(warns, sprintf(
        "Matched %d items; showing %d-%d to save tokens. Use offset = %d for next page, or narrow by domain/wave/respondent (\u5171\u547d\u4e2d %d \u984c\uff0c\u76ee\u524d\u986f\u793a\u7b2c %d-%d \u984c).",
        n_matched, start_idx, end_idx, end_idx, n_matched, start_idx, end_idx
      ))
    }
  }

  if (nrow(cb_out) > 0L) {
    cb_out$waves <- compress_waves_display(cb_out$waves)
    if (isTRUE(include_label)) {
      lbl <- as.character(cb_out$label_zh)
      long_idx <- !is.na(lbl) & nchar(lbl) > max_label_chars
      lbl[long_idx] <- paste0(substr(lbl[long_idx], 1L, max_label_chars), "...")
      cb_out$label_zh <- lbl
    } else {
      cb_out$label_zh <- NULL
    }
  }

  tbl_cols <- intersect(c("var_name", "respondent_group", "subscale_group", "waves", "reverse_coded", "pcm_eligible", "label_zh", "trap_warning"), names(cb_out))
  items_out <- if (isTRUE(compact)) {
    keep_cols <- intersect(c("var_name", "respondent_group", "dataset_source", "subscale_group", "waves", "reverse_coded", "pcm_eligible", "trap_warning"), names(cb_out))
    cb_out[, keep_cols, drop = FALSE]
  } else {
    cb_out
  }

  kit_result(
    status = if (n_matched == 0L) "warning" else "ok",
    data = list(
      n_matched = n_matched,
      n_returned = nrow(cb_out),
      offset = offset,
      truncated = truncated,
      default_missing_codes = "7777,8888,9995,9996,9999",
      matched_summary = matched_summary,
      summary_table_md = format_md_table(cb_out[, tbl_cols, drop = FALSE]),
      items = items_out
    ),
    warnings = warns,
    source_tool = "kitmcp::kit_search_codebook (\u5957\u4ef6\uff1abase; kitItmBank)"
  )
}

isTRUE_vec <- function(x) {
  !is.na(x) & as.logical(x)
}

kit_validate_item_selection <- function(items,
                                        dataset_source = "auto",
                                        allow_custom_items = TRUE,
                                        already_reverse_coded = FALSE) {
  cb <- kit_codebook_table()
  matched <- cb[tolower(cb$var_name) %in% tolower(items), , drop = FALSE]
  # Deduplicate by var_name preferring requested dataset_source if specified
  if (nrow(matched) > 0L && any(duplicated(tolower(matched$var_name)))) {
    if (!is.null(dataset_source) && nzchar(dataset_source) && !identical(dataset_source, "auto")) {
      ord <- order(matched$dataset_source != dataset_source)
      matched <- matched[ord, , drop = FALSE]
    }
    matched <- matched[!duplicated(tolower(matched$var_name)), , drop = FALSE]
  }
  unmatched <- items[!(tolower(items) %in% tolower(cb$var_name))]

  blocked <- character(0)
  warns <- character(0)

  if (length(unmatched) > 0L && nrow(matched) > 0L) {
    warns <- c(warns, sprintf(
      "Mixed known codebook items with %d unindexed item(s) (%s); verify unidimensionality manually (\u6df7\u5408\u5df2\u5efa\u6a94\u8207\u672a\u5efa\u6a94\u984c\u76ee\uff0c\u8acb\u4eba\u5de5\u78ba\u8a8d\u55ae\u7dad\u5ea6).",
      length(unmatched), paste(utils::head(unmatched, 5L), collapse = ", ")
    ))
  }
  if (length(unmatched) > 0L && !isTRUE(allow_custom_items)) {
    blocked <- c(blocked, sprintf(
      "Unregistered items not in KIT codebook: %s (\u4ee5\u4e0b\u984c\u76ee\u4e0d\u5728 KIT \u984c\u5eab\u4e2d).",
      paste(unmatched, collapse = ", ")
    ))
  }

  # dataset_source check: "auto" allows any single source, blocks cross-source mixing
  bad_src <- matched[0, , drop = FALSE]
  if (nrow(matched) > 0L) {
    if (is.null(dataset_source) || !nzchar(dataset_source) || identical(dataset_source, "auto")) {
      uniq_src <- unique(matched$dataset_source)
      if (length(uniq_src) > 1L) {
        bad_src <- matched
        blocked <- c(blocked, sprintf(
          "Cross-source item mixing detected (%s). Never mix items from different respondent files (\u7981\u6b62\u6df7\u7b97\u4e0d\u540c\u586b\u7b54\u8005\u4f86\u6e90\u984c\u76ee\uff0c\u8acb\u5206\u958b\u8a08\u5206).",
          paste(uniq_src, collapse = " + ")
        ))
      }
    } else {
      bad_src <- matched[matched$dataset_source != dataset_source, , drop = FALSE]
      if (nrow(bad_src) > 0L) {
        blocked <- c(blocked, sprintf(
          "Incompatible dataset_source items detected: %s (from %s, not %s) (\u984c\u76ee\u4f86\u6e90\u8207\u6307\u5b9a dataset_source \u4e0d\u7b26).",
          paste(bad_src$var_name, collapse = ", "),
          paste(unique(bad_src$dataset_source), collapse = ", "),
          dataset_source
        ))
      }
    }
  }

  ineligible <- matched[!isTRUE_vec(matched$pcm_eligible), , drop = FALSE]
  if (nrow(ineligible) > 0L) {
    blocked <- c(blocked, sprintf(
      "Non-PCM-eligible / prohibited items detected: %s. %s (\u975e PCM \u53ef\u8a08\u5206\u984c\u6216\u9677\u9631\u984c\uff0c\u5df2\u963b\u64cb\uff1b\u8acb\u79fb\u9664\u5f8c\u518d\u8a08\u5206).",
      paste(ineligible$var_name, collapse = ", "),
      paste(unique(ineligible$trap_warning[nzchar(ineligible$trap_warning)]), collapse = " ")
    ))
  }

  non_empty_groups <- unique(matched$subscale_group[nzchar(matched$subscale_group)])
  has_empty_grp <- any(!nzchar(matched$subscale_group))
  if (length(non_empty_groups) > 1L) {
    blocked <- c(blocked, sprintf(
      "Cross-construct / incompatible subscale_group pollution detected (%s). Separate subscale groups before running unidimensional PCM (\u5075\u6e2c\u5230\u8de8\u69cb\u5ff5\u6df7\u7b97\uff0c\u8acb\u5c07\u4e0d\u540c\u6b21\u91cf\u8868\u5206\u958b\u8a08\u5206).",
      paste(non_empty_groups, collapse = " + ")
    ))
  } else if (has_empty_grp && nrow(matched) > 1L) {
    warns <- c(warns, "Selected items include ungrouped codebook entries; unidimensionality cannot be auto-verified (\u6240\u9078\u984c\u76ee\u542b\u672a\u5206\u7d44\u984c\uff0c\u8acb\u4f9d KIT \u7de8\u78bc\u7c3f\u4eba\u5de5\u78ba\u8a8d\u55ae\u7dad\u5ea6).")
  }

  rev_items <- matched$var_name[isTRUE_vec(matched$reverse_coded)]
  if (length(rev_items) > 0L && !isTRUE(already_reverse_coded)) {
    blocked <- c(blocked, sprintf(
      "Reverse-coded item(s) detected: %s. Reverse-score these items first, then re-run with already_reverse_coded = TRUE (\u5075\u6e2c\u5230\u53cd\u5411\u984c\uff0c\u8acb\u5148\u5b8c\u6210\u53cd\u5411\u8a08\u5206\u5f8c\u518d\u5e36\u5165 already_reverse_coded = TRUE).",
      paste(rev_items, collapse = ", ")
    ))
  }

  if (length(blocked) > 0L) {
    return(kit_result(
      status = "blocked",
      data = list(
        violating_items = I(unique(c(bad_src$var_name, ineligible$var_name, rev_items))),
        reverse_items = I(rev_items)
      ),
      blocked_reasons = blocked,
      source_tool = "kitmcp::kit_validate_item_selection (\u5957\u4ef6\uff1abase)"
    ))
  }

  trap_msgs <- unique(matched$trap_warning[nzchar(matched$trap_warning)])
  if (length(trap_msgs) > 0L) {
    warns <- c(warns, trap_msgs)
  }

  kit_result(
    status = if (length(warns) > 0L) "warning" else "ok",
    data = list(
      n_items = length(items),
      subscale_groups = I(non_empty_groups),
      reverse_items = I(rev_items)
    ),
    warnings = warns,
    source_tool = "kitmcp::kit_validate_item_selection (\u5957\u4ef6\uff1abase)"
  )
}
