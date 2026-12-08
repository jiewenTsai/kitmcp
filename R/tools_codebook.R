# Structured KIT codebook and construct-pollution guardrail (with subscale_group)

kit_codebook_table <- function() {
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

kit_search_codebook <- function(query = "", domain = NULL, wave = NULL) {
  cb <- kit_codebook_table()

  if (!is.null(domain) && nzchar(domain)) {
    cb <- cb[grepl(domain, cb$domain, ignore.case = TRUE), , drop = FALSE]
  }
  if (!is.null(wave) && nzchar(wave)) {
    cb <- cb[grepl(wave, cb$waves, ignore.case = TRUE), , drop = FALSE]
  }
  if (!is.null(query) && nzchar(query)) {
    terms <- unlist(strsplit(trimws(query), "[[:space:],\u3001\uff0c;\uff1b]+"))
    terms <- terms[nzchar(terms)]
    hit <- rep(FALSE, nrow(cb))
    for (tm in terms) {
      hit <- hit |
        grepl(tm, cb$var_name, fixed = TRUE) |
        grepl(tolower(tm), tolower(cb$var_name), fixed = TRUE) |
        grepl(tm, cb$domain, fixed = TRUE) |
        grepl(tm, cb$subscale, fixed = TRUE) |
        grepl(tm, cb$label_zh, fixed = TRUE) |
        grepl(tm, cb$trap_warning, fixed = TRUE)
    }
    cb <- cb[hit, , drop = FALSE]
  }

  warns <- character(0)
  if (nrow(cb) == 0L) {
    warns <- c(warns, "No matching items in built-in 51-item core codebook (covers lan, emo_au, emo_reg, soc_neg, data3_lan; cognitive/motor/positive-soc items are not yet indexed).")
  }
  kit_result(
    status = if (length(warns) > 0L) "warning" else "ok",
    data = list(
      n_matched = nrow(cb),
      items = cb
    ),
    warnings = warns,
    source_tool = "kitmcp::kit_search_codebook (\u5957\u4ef6\uff1abase)"
  )
}

kit_validate_item_selection <- function(items, dataset_source = "data1", allow_custom_items = TRUE) {
  cb <- kit_codebook_table()
  matched <- cb[tolower(cb$var_name) %in% tolower(items), , drop = FALSE]
  unmatched <- items[!(tolower(items) %in% tolower(cb$var_name))]

  blocked <- character(0)
  warns <- character(0)

  if (length(unmatched) > 0L && nrow(matched) > 0L) {
    warns <- c(warns, sprintf("Mixed known codebook items with %d unindexed item(s) (%s); verify unidimensionality manually.", length(unmatched), paste(utils::head(unmatched, 5L), collapse = ", ")))
  }
  if (length(unmatched) > 0L && !isTRUE(allow_custom_items)) {
    blocked <- c(blocked, sprintf("Unregistered items not in KIT codebook: %s", paste(unmatched, collapse = ", ")))
  }

  bad_src <- matched[matched$dataset_source != dataset_source, , drop = FALSE]
  if (nrow(bad_src) > 0) {
    blocked <- c(
      blocked,
      sprintf(
        "Incompatible dataset_source items detected: %s (from %s, not %s).",
        paste(bad_src$var_name, collapse = ", "),
        paste(unique(bad_src$dataset_source), collapse = ", "),
        dataset_source
      )
    )
  }

  ineligible <- matched[!matched$pcm_eligible, , drop = FALSE]
  if (nrow(ineligible) > 0) {
    blocked <- c(
      blocked,
      sprintf(
        "Non-PCM-eligible / prohibited items detected: %s. %s",
        paste(ineligible$var_name, collapse = ", "),
        paste(unique(ineligible$trap_warning[nzchar(ineligible$trap_warning)]), collapse = " ")
      )
    )
  }

  groups <- unique(matched$subscale_group)
  if (length(groups) > 1L) {
    blocked <- c(
      blocked,
      sprintf(
        "Cross-construct / incompatible subscale_group pollution detected (%s). Separate subscale groups before running unidimensional PCM.",
        paste(groups, collapse = " + ")
      )
    )
  }

  if (length(blocked) > 0) {
    return(kit_result(
      status = "blocked",
      data = list(violating_items = I(unique(c(bad_src$var_name, ineligible$var_name)))),
      blocked_reasons = blocked,
      source_tool = "kitmcp::kit_validate_item_selection (\u5957\u4ef6\uff1abase)"
    ))
  }

  trap_msgs <- unique(matched$trap_warning[nzchar(matched$trap_warning)])
  if (length(trap_msgs) > 0) {
    warns <- c(warns, trap_msgs)
  }

  kit_result(
    status = if (length(warns) > 0) "warning" else "ok",
    data = list(n_items = length(items), subscale_groups = I(groups)),
    warnings = warns,
    source_tool = "kitmcp::kit_validate_item_selection"
  )
}
