# Whitelisted on-demand package checker & consent-gated installer (MCP tool)

kit_default_pkg_repos <- function(missing_pkgs = character(0), repos = NULL) {
  if (!is.null(repos) && length(repos) > 0L) {
    out <- as.character(repos)
  } else {
    custom_cran <- Sys.getenv("KITMCP_CRAN", unset = "")
    if (!nzchar(custom_cran)) custom_cran <- Sys.getenv("KITVERSE_CRAN", unset = "")

    if (nzchar(custom_cran)) {
      out <- c(custom_cran, "https://cloud.r-project.org")
    } else if (.Platform$OS.type == "windows") {
      out <- c("https://packagemanager.posit.co/cran/latest", "https://cloud.r-project.org")
    } else if (identical(Sys.info()[["sysname"]], "Linux") && file.exists("/etc/os-release")) {
      rel <- tryCatch(readLines("/etc/os-release", warn = FALSE), error = function(e) character(0))
      id <- gsub("\"", "", sub("^ID=", "", grep("^ID=", rel, value = TRUE)[1L]))
      codename <- sub("^VERSION_CODENAME=", "", grep("^VERSION_CODENAME=", rel, value = TRUE)[1L])
      if (!is.na(id) && id %in% c("ubuntu", "debian") && !is.na(codename) && nzchar(codename)) {
        out <- c(
          paste0("https://packagemanager.posit.co/cran/__linux__/", codename, "/latest"),
          "https://cloud.r-project.org"
        )
      } else {
        out <- c("https://cloud.r-project.org", "https://cran.csie.ntu.edu.tw")
      }
    } else {
      out <- c("https://cloud.r-project.org", "https://cran.csie.ntu.edu.tw")
    }
  }
  if ("cmdstanr" %in% missing_pkgs && !("https://stan-dev.r-universe.dev" %in% out)) {
    out <- c("https://stan-dev.r-universe.dev", out)
  }
  unique(out[nzchar(out)])
}

kit_diagnose_install_error <- function(err_msg) {
  msg <- paste(as.character(err_msg), collapse = " ")
  if (!nzchar(trimws(msg))) {
    return("Check network/CRAN access, proxy settings, or install manually in R.")
  }
  low <- tolower(msg)
  if (grepl("ssl|tls|certificate|schannel|untrusted_root|peer certificate", low)) {
    return("SSL/TLS certificate verification failed (often caused by a corporate/campus HTTPS proxy or missing Windows root CA). Check HTTP_PROXY/HTTPS_PROXY, import the proxy Root CA into the OS trust store, or set KITMCP_CRAN to an internal/offline mirror.")
  }
  if (grepl("timeout|timed out|could not resolve|cannot open url|connection|proxy", low)) {
    return("Network connection failed or timed out while reaching the repository. Check internet access, firewall, or proxy settings, or set KITMCP_CRAN to a reachable/offline mirror.")
  }
  if (grepl("permission|not writable|locked|access is denied|cannot remove prior installation", low)) {
    return("R package library is locked or not writable. Close any running R/Shiny apps and ensure your personal R library (R_LIBS_USER) is writable.")
  }
  if (grepl("rtools|compilation|non-zero exit status|make:|gcc|clang|g\\+\\+", low)) {
    return("Package compilation failed. On Windows, install Rtools (or run `rig system rtools add`); on macOS, install Xcode Command Line Tools (`xcode-select --install`).")
  }
  "Installation did not complete. Check network/CRAN access, proxy settings, or run the reproducible R code directly in your local R console."
}

kit_ensure_user_lib <- function() {
  lib <- path.expand(strsplit(Sys.getenv("R_LIBS_USER"), .Platform$path.sep, fixed = TRUE)[[1L]][1L])
  if (!is.na(lib) && nzchar(lib)) {
    if (!dir.exists(lib)) dir.create(lib, recursive = TRUE, showWarnings = FALSE)
    if (dir.exists(lib) && !(normalizePath(lib, winslash = "/", mustWork = FALSE) %in%
                             normalizePath(.libPaths(), winslash = "/", mustWork = FALSE))) {
      .libPaths(c(lib, .libPaths()))
    }
  }
  .libPaths()[1L]
}

kit_install_env_vars <- function() {
  env <- character(0)
  if (.Platform$OS.type == "windows") {
    # Keeps full TLS cert verification while avoiding campus firewalls blocking CRL/OCSP checks
    env[["R_LIBCURL_SSL_REVOKE_BEST_EFFORT"]] <- "TRUE"
    ca_bundle <- Sys.getenv("CURL_CA_BUNDLE", unset = "")
    ssl_cert <- Sys.getenv("SSL_CERT_FILE", unset = "")
    if (!nzchar(ca_bundle) && nzchar(ssl_cert)) {
      ca_bundle <- ssl_cert
      env[["CURL_CA_BUNDLE"]] <- ca_bundle
    }
    # Windows R ships dual-backend libcurl (OpenSSL + Schannel), defaulting to Schannel
    # which ignores CURL_CA_BUNDLE. When a custom CA bundle is provided by the environment
    # (e.g. Antigravity sandbox / corporate proxy), switch the child R process to OpenSSL
    # so full TLS verification succeeds against the provided CA bundle.
    if (nzchar(ca_bundle) && file.exists(ca_bundle) && !nzchar(Sys.getenv("CURL_SSL_BACKEND", unset = ""))) {
      env[["CURL_SSL_BACKEND"]] <- "openssl"
    }
  }
  env
}

kit_try_install_packages <- function(missing, use_repos) {
  user_lib <- kit_ensure_user_lib()
  lib_paths <- unique(c(user_lib, .libPaths()))
  extra_env <- kit_install_env_vars()

  worker <- function(missing, use_repos, lib_paths) {
    .libPaths(lib_paths)
    is_inst <- function(p) nzchar(system.file(package = p))

    options(
      HTTPUserAgent = sprintf(
        "R/%s R (%s)",
        getRversion(),
        paste(getRversion(), R.version[["platform"]], R.version[["arch"]], R.version[["os"]])
      )
    )

    attempts <- character(0)
    last_err <- character(0)
    still_missing <- missing

    run_install <- function(pkgs_to_get, repo_vec, label) {
      attempts <<- c(attempts, label)
      warns <- character(0)
      err_txt <- NULL
      withCallingHandlers(
        tryCatch(
          utils::install.packages(pkgs_to_get, lib = lib_paths[1L], repos = repo_vec, quiet = TRUE),
          error = function(e) {
            err_txt <<- conditionMessage(e)
          }
        ),
        warning = function(w) {
          warns <<- c(warns, conditionMessage(w))
          invokeRestart("muffleWarning")
        }
      )
      if (!is.null(err_txt)) last_err <<- c(last_err, err_txt)
      if (length(warns) > 0L) last_err <<- c(last_err, warns)
      still_missing <<- still_missing[!vapply(still_missing, is_inst, logical(1))]
    }

    # Stage 1: Prefer pak::pkg_install() when pak is available (e.g., bundled by rig)
    if (length(still_missing) > 0L && nzchar(system.file(package = "pak"))) {
      attempts <- c(attempts, "pak::pkg_install")
      old_repos <- getOption("repos")
      tryCatch({
        repo_names <- ifelse(grepl("r-universe", use_repos, fixed = TRUE), "runiverse",
                             ifelse(grepl("packagemanager", use_repos, fixed = TRUE), "PPM", "CRAN"))
        options(repos = stats::setNames(use_repos, make.unique(repo_names)))
        suppressMessages(suppressWarnings(
          pak::pkg_install(still_missing, lib = lib_paths[1L], ask = FALSE, upgrade = FALSE)
        ))
      }, error = function(e) {
        last_err <<- c(last_err, conditionMessage(e))
      }, finally = {
        options(repos = old_repos)
      })
      still_missing <- still_missing[!vapply(still_missing, is_inst, logical(1))]
    }

    # Stage 2: Standard utils::install.packages() on primary repos (Posit PM / KITMCP_CRAN / CRAN / r-universe)
    if (length(still_missing) > 0L) {
      run_install(still_missing, use_repos, paste0("install.packages(", use_repos[1L], ")"))
    }

    # Stage 3: Fallback CRAN mirror (cloud CRAN / Taiwan NTU CRAN mirror)
    if (length(still_missing) > 0L) {
      fb_repos <- setdiff(c("https://cloud.r-project.org", "https://cran.csie.ntu.edu.tw"), use_repos[1L])
      if ("cmdstanr" %in% still_missing) fb_repos <- c("https://stan-dev.r-universe.dev", fb_repos)
      if (length(fb_repos) > 0L) {
        run_install(still_missing, fb_repos, paste0("fallback(", fb_repos[1L], ")"))
      }
    }

    list(
      installed_now = setdiff(missing, still_missing),
      failed = still_missing,
      attempts = unique(attempts),
      raw_errors = unique(last_err)
    )
  }

  # Run in an isolated callr subprocess so CURL_SSL_BACKEND=openssl takes effect
  # before libcurl initializes and so installs never lock DLLs in the MCP server process.
  tryCatch(
    callr::r(
      worker,
      args = list(missing = missing, use_repos = use_repos, lib_paths = lib_paths),
      env = c(callr::rcmd_safe_env(), extra_env)
    ),
    error = function(e) {
      list(
        installed_now = character(0),
        failed = missing,
        attempts = "callr::r(install)",
        raw_errors = conditionMessage(e)
      )
    }
  )
}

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
  use_repos <- kit_default_pkg_repos(missing_pkgs = missing, repos = repos)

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

  # Execute multi-strategy installation after user confirmation
  res_inst <- kit_try_install_packages(missing, use_repos)
  installed_now <- res_inst$installed_now
  failed <- res_inst$failed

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
    diag_hint <- kit_diagnose_install_error(res_inst$raw_errors)
    msg <- sprintf(
      "Failed to install package(s): %s. Tried: %s. Diagnosis: %s",
      paste(failed, collapse = ", "),
      paste(res_inst$attempts, collapse = " -> "),
      diag_hint
    )
    return(kit_result(
      status = st,
      data = list(
        packages = I(pkgs),
        already_installed = I(already),
        installed_now = I(installed_now),
        failed_packages = I(failed),
        attempts = I(res_inst$attempts),
        diagnostic_hint = diag_hint,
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
      attempts = I(res_inst$attempts),
      repos = I(use_repos),
      consent_required = FALSE,
      summary_table_md = build_summary(pkgs, action_map = act_map)
    ),
    warnings = c(post_notes, irt_warn),
    reproducible_r_code = r_code,
    source_tool = "kitmcp::kit_install_package (\u5957\u4ef6\uff1autils)"
  )
}
