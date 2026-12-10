# Whitelisted on-demand package checker & consent-gated installer (MCP tool)

kit_install_package <- function(packages,
                                user_confirmed = FALSE,
                                repos = NULL,
                                dry_run = FALSE) {
  pkgs <- kit_normalize_package_names(packages)
  if (length(pkgs) == 0L) {
    return(kit_result(
      status = "blocked",
      blocked_reasons = "No package names provided.",
      source_tool = "kitmcp::kit_install_package (\u5957\u4ef6\uff1autils)"
    ))
  }

  core <- kit_core_packages()
  opt_tbl <- kit_optional_packages()
  opt_names <- opt_tbl$package
  allowed <- union(core, opt_names)
  unlisted <- setdiff(pkgs, allowed)

  is_inst <- function(p) nzchar(system.file(package = p))
  ver_of <- function(p) {
    if (!is_inst(p)) return("-")
    tryCatch(as.character(utils::packageVersion(p)), error = function(e) "installed")
  }
  tier_of <- function(p) {
    if (p %in% core) "core"
    else if (p %in% opt_names) "optional"
    else "external"
  }
  purpose_of <- function(p) {
    idx <- match(p, opt_names)
    if (!is.na(idx)) opt_tbl$purpose[idx]
    else if (p %in% core) "Core kitverse/base R ecosystem"
    else "Not on kitmcp whitelist"
  }

  build_summary <- function(target_pkgs, action_map = NULL) {
    act <- if (is.null(action_map)) {
      vapply(target_pkgs, function(p) {
        if (p %in% unlisted) "blocked_unlisted"
        else if (is_inst(p)) "already_installed"
        else "needs_consent"
      }, character(1))
    } else {
      vapply(target_pkgs, function(p) {
        if (!is.null(action_map[[p]])) action_map[[p]] else "unknown"
      }, character(1))
    }
    df <- data.frame(
      package = target_pkgs,
      tier = vapply(target_pkgs, tier_of, character(1)),
      installed = vapply(target_pkgs, is_inst, logical(1)),
      version = vapply(target_pkgs, ver_of, character(1)),
      action = act,
      purpose = vapply(target_pkgs, purpose_of, character(1)),
      stringsAsFactors = FALSE
    )
    format_md_table(df)
  }

  # Hard security gate: NEVER install packages outside the approved whitelist
  if (length(unlisted) > 0L) {
    return(kit_result(
      status = "blocked",
      data = list(
        packages = I(pkgs),
        unlisted_packages = I(unlisted),
        installed_now = I(character(0)),
        summary_table_md = build_summary(pkgs)
      ),
      blocked_reasons = sprintf(
        "kit_install_package only installs approved kitmcp whitelisted packages. Refused unlisted package(s): %s.",
        paste(unlisted, collapse = ", ")
      ),
      source_tool = "kitmcp::kit_install_package (\u5957\u4ef6\uff1autils)"
    ))
  }

  already <- pkgs[vapply(pkgs, is_inst, logical(1))]
  missing <- setdiff(pkgs, already)

  # Build target repos (automatically include stan-dev r-universe if cmdstanr is requested)
  default_cran <- "https://cloud.r-project.org"
  use_repos <- if (!is.null(repos) && length(repos) > 0L) {
    as.character(repos)
  } else if ("cmdstanr" %in% missing) {
    c("https://stan-dev.r-universe.dev", default_cran)
  } else {
    default_cran
  }

  r_code <- if (length(missing) > 0L) {
    sprintf(
      "install.packages(%s, repos = %s)",
      paste(deparse(missing, width.cutoff = 500L), collapse = ""),
      paste(deparse(use_repos, width.cutoff = 500L), collapse = "")
    )
  } else {
    NULL
  }

  irt_opt <- intersect(pkgs, c("mirt", "TAM", "psychotools", "dexter", "eRm"))
  irt_warn <- if (length(irt_opt) > 0L) {
    sprintf(
      "Note: %s is approved for advanced IRT (e.g., 2PL/GRM/multidimensional), while kitverse 'kits' remains the default for standard KIT PCM/WLE workflows.",
      paste(irt_opt, collapse = ", ")
    )
  } else {
    character(0)
  }

  # Nothing missing -> ready to use
  if (length(missing) == 0L) {
    return(kit_result(
      status = "ok",
      data = list(
        packages = I(pkgs),
        already_installed = I(already),
        missing_packages = I(character(0)),
        installed_now = I(character(0)),
        consent_required = FALSE,
        summary_table_md = build_summary(pkgs)
      ),
      warnings = irt_warn,
      source_tool = "kitmcp::kit_install_package (\u5957\u4ef6\uff1autils)"
    ))
  }

  tc_missing <- missing[missing %in% opt_tbl$package[opt_tbl$needs_toolchain]]
  tc_warn <- if (length(tc_missing) > 0L) {
    sprintf(
      "System prerequisite notice: %s may require a C++ toolchain (Rtools/Xcode) or external binary (CmdStan/JAGS).",
      paste(tc_missing, collapse = ", ")
    )
  } else {
    character(0)
  }

  # Consent gate: MUST get explicit user confirmation before installing
  if (!isTRUE(user_confirmed)) {
    return(kit_result(
      status = "warning",
      data = list(
        packages = I(pkgs),
        already_installed = I(already),
        missing_packages = I(missing),
        installed_now = I(character(0)),
        consent_required = TRUE,
        consent_prompt = sprintf(
          "\u8981\u505a\u9019\u9805\u5206\u6790\uff0c\u6211\u5011\u9700\u8981\u5b89\u88dd\u767d\u540d\u55ae\u5957\u4ef6\uff1a%s\uff0c\u8acb\u554f\u662f\u5426\u540c\u610f\u5b89\u88dd\uff1f",
          paste(missing, collapse = ", ")
        ),
        repos = I(use_repos),
        summary_table_md = build_summary(pkgs)
      ),
      warnings = c(
        sprintf(
          "Installation paused pending user consent for: %s. Ask the user and re-call kit_install_package(..., user_confirmed = TRUE) only after they agree.",
          paste(missing, collapse = ", ")
        ),
        tc_warn,
        irt_warn
      ),
      reproducible_r_code = r_code,
      source_tool = "kitmcp::kit_install_package (\u5957\u4ef6\uff1autils)"
    ))
  }

  # Dry-run path for offline testing
  if (isTRUE(dry_run)) {
    act_map <- as.list(setNames(
      ifelse(pkgs %in% already, "already_installed", "dry_run_would_install"),
      pkgs
    ))
    return(kit_result(
      status = "ok",
      data = list(
        packages = I(pkgs),
        already_installed = I(already),
        missing_packages = I(missing),
        installed_now = I(character(0)),
        dry_run = TRUE,
        repos = I(use_repos),
        consent_required = FALSE,
        summary_table_md = build_summary(pkgs, action_map = act_map)
      ),
      warnings = c(tc_warn, irt_warn),
      reproducible_r_code = r_code,
      source_tool = "kitmcp::kit_install_package (\u5957\u4ef6\uff1autils)"
    ))
  }

  # Execute installation after user confirmation
  install_err <- NULL
  tryCatch(
    utils::install.packages(missing, repos = use_repos, quiet = TRUE),
    error = function(e) {
      install_err <<- conditionMessage(e)
    }
  )

  installed_now <- missing[vapply(missing, is_inst, logical(1))]
  failed <- setdiff(missing, installed_now)

  act_map <- as.list(setNames(
    vapply(pkgs, function(p) {
      if (p %in% already) "already_installed"
      else if (p %in% installed_now) "installed"
      else "failed"
    }, character(1)),
    pkgs
  ))

  post_notes <- character(0)
  if ("cmdstanr" %in% installed_now) {
    post_notes <- c(post_notes, "cmdstanr installed; if CmdStan is not yet installed, run cmdstanr::install_cmdstan().")
  }
  if (any(c("rjags", "R2jags") %in% installed_now)) {
    post_notes <- c(post_notes, "rjags/R2jags installed; ensure the system JAGS binary is installed before sampling.")
  }

  if (length(failed) > 0L) {
    st <- if (length(installed_now) == 0L && length(already) == 0L) "blocked" else "warning"
    msg <- sprintf("Failed to install package(s): %s.", paste(failed, collapse = ", "))
    if (!is.null(install_err) && nzchar(install_err)) {
      msg <- paste(msg, "Check network/CRAN access or compiler toolchain.")
    }
    return(kit_result(
      status = st,
      data = list(
        packages = I(pkgs),
        already_installed = I(already),
        installed_now = I(installed_now),
        failed_packages = I(failed),
        repos = I(use_repos),
        consent_required = FALSE,
        summary_table_md = build_summary(pkgs, action_map = act_map)
      ),
      warnings = c(if (st == "warning") msg else character(0), post_notes, tc_warn, irt_warn),
      blocked_reasons = if (st == "blocked") msg else character(0),
      reproducible_r_code = r_code,
      source_tool = "kitmcp::kit_install_package (\u5957\u4ef6\uff1autils)"
    ))
  }

  kit_result(
    status = "ok",
    data = list(
      packages = I(pkgs),
      already_installed = I(already),
      installed_now = I(installed_now),
      failed_packages = I(character(0)),
      repos = I(use_repos),
      consent_required = FALSE,
      summary_table_md = build_summary(pkgs, action_map = act_map)
    ),
    warnings = c(post_notes, irt_warn),
    reproducible_r_code = r_code,
    source_tool = "kitmcp::kit_install_package (\u5957\u4ef6\uff1autils)"
  )
}
