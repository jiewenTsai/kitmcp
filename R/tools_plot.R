# Privacy-safe aggregate plotting tool: kit_plot
# Renders PNG figures using ggplot2 inside callr subprocess; NEVER plots individual points or IDs

if (getRversion() >= "2.15.1") {
  utils::globalVariables(c("wave", "mean_theta", "ymin", "ymax", "mid", "count", "infit", "item_id"))
}

kit_plot <- function(kind = c("trajectory", "ability_dist", "item_fit", "item_map"),
                     score_artifact_id,
                     title = NULL,
                     out_dir = NULL) {
  kind <- match.arg(kind)
  ref <- resolve_artifact(score_artifact_id)
  if (is.null(ref) || is.null(ref$meta$agg_plot_path) || !file.exists(ref$meta$agg_plot_path)) {
    return(kit_result(
      status = "blocked",
      blocked_reasons = "Valid score_artifact_id with aggregate plot metadata is required (\u8acb\u5148\u57f7\u884c kit_score_wle \u4e26\u50b3\u5165\u6709\u6548\u7684 score_artifact_id).",
      source_tool = "kitmcp::kit_plot"
    ))
  }
  if (!is_path_allowed(ref$path) ||
      !is_path_allowed(ref$meta$agg_plot_path) ||
      (!is.null(out_dir) && nzchar(out_dir) && !is_path_allowed(out_dir))) {
    return(kit_result(
      status = "blocked",
      blocked_reasons = kit_outside_reason("Path is outside the allowed workspace directory (\u8def\u5f91\u8d85\u51fa\u5de5\u4f5c\u5340\u5141\u8a31\u7bc4\u570d)."),
      source_tool = "kitmcp::kit_plot"
    ))
  }

  dest_dir <- kit_artifact_dir(out_dir)
  png_path <- next_artifact_path(dest_dir, paste0("kit_plot_", kind), "png")

  tryCatch({
    res <- callr::r(
      function(agg_rds, p_kind, p_title, dst_png, lib_paths) {
        .libPaths(lib_paths)
        if (!requireNamespace("ggplot2", quietly = TRUE)) {
          stop("Package 'ggplot2' is required for kit_plot.")
        }
        agg <- readRDS(agg_rds)

        if (p_kind == "trajectory") {
          df <- agg$reliability
          df$wave <- factor(df$wave, levels = df$wave)
          df$ymin <- df$mean_theta - 1.96 * df$se_mean_theta
          df$ymax <- df$mean_theta + 1.96 * df$se_mean_theta
          p <- ggplot2::ggplot(df, ggplot2::aes(x = wave, y = mean_theta, group = 1)) +
            ggplot2::geom_ribbon(ggplot2::aes(ymin = ymin, ymax = ymax), alpha = 0.2, fill = "#2b6cb0") +
            ggplot2::geom_line(linewidth = 1.1, color = "#2b6cb0") +
            ggplot2::geom_point(size = 3, color = "#1a365d") +
            ggplot2::labs(
              title = if (!is.null(p_title)) p_title else "Mean WLE Trajectory (95% CI)",
              x = "Wave",
              y = "Mean Ability (logit)"
            ) +
            ggplot2::theme_minimal(base_size = 13)
        } else if (p_kind == "ability_dist") {
          df <- agg$bins
          if (is.null(df) || nrow(df) == 0L) {
            return(list(blocked = TRUE, reason = "No histogram bins meet minimum cell size (n >= 10) for privacy-safe plotting."))
          }
          all_waves <- unique(agg$reliability$wave)
          kept_waves <- unique(as.character(df$wave))
          dropped_waves <- setdiff(all_waves, kept_waves)
          df$wave <- factor(df$wave, levels = all_waves)
          p <- ggplot2::ggplot(df, ggplot2::aes(x = mid, y = count)) +
            ggplot2::geom_col(width = 0.45, fill = "#3182ce", alpha = 0.85) +
            ggplot2::facet_wrap(~ wave, scales = "free_y") +
            ggplot2::labs(
              title = if (!is.null(p_title)) p_title else "Binned Ability Distribution (n >= 10 per bin)",
              x = "Ability (logit)",
              y = "Count"
            ) +
            ggplot2::theme_minimal(base_size = 12)
          ggplot2::ggsave(dst_png, plot = p, width = 7.5, height = 4.8, dpi = 150, bg = "white")
          return(list(blocked = FALSE, file = dst_png, dropped_waves = dropped_waves))
        } else if (p_kind == "item_map") {
          if (is.null(agg$item_obj)) {
            return(list(blocked = TRUE, reason = "Item parameter object missing; re-run kit_score_wle to generate item_map."))
          }
          suppressPackageStartupMessages(loadNamespace("kits"))
          p <- ggplot2::autoplot(agg$item_obj)
          if (!is.null(p_title) && nzchar(p_title)) {
            p <- p + ggplot2::labs(title = p_title)
          }
        } else {
          df <- agg$item_fit
          df <- df[is.finite(df$infit), , drop = FALSE]
          df$item_id <- factor(df$item_id, levels = rev(df$item_id))
          p <- ggplot2::ggplot(df, ggplot2::aes(x = infit, y = item_id)) +
            ggplot2::geom_vline(xintercept = c(0.7, 1.3), linetype = "dashed", color = "#c53030") +
            ggplot2::geom_vline(xintercept = 1.0, linetype = "dotted", color = "#718096") +
            ggplot2::geom_point(size = 2.8, color = "#2b6cb0") +
            ggplot2::labs(
              title = if (!is.null(p_title)) p_title else "Item Infit MNSQ Diagnostics",
              x = "Infit MNSQ (acceptable: 0.7 - 1.3)",
              y = "Item"
            ) +
            ggplot2::theme_minimal(base_size = 12)
        }

        ggplot2::ggsave(dst_png, plot = p, width = 7.5, height = 4.8, dpi = 150, bg = "white")
        list(blocked = FALSE, file = dst_png)
      },
      args = list(
        agg_rds = ref$meta$agg_plot_path,
        p_kind = kind,
        p_title = title,
        dst_png = png_path,
        lib_paths = .libPaths()
      ),
      env = kit_callr_env(),
      timeout = 45
    )

    if (isTRUE(res$blocked)) {
      return(kit_result(status = "blocked", blocked_reasons = res$reason, source_tool = "kitmcp::kit_plot"))
    }

    warns <- character(0)
    if (!is.null(res$dropped_waves) && length(res$dropped_waves) > 0L) {
      warns <- c(warns, sprintf("Wave(s) suppressed in ability_dist because no histogram bin met n >= 10: %s", paste(res$dropped_waves, collapse = ", ")))
    }
    aid <- register_artifact(png_path, kind = paste0("plot_", kind), meta = list(kind = kind))
    plot_repro <- if (kind == "item_map") {
      c(
        "library(ggplot2)",
        "library(kits)",
        sprintf("agg <- readRDS(%s)", deparse(ref$meta$agg_plot_path)),
        "p <- ggplot2::autoplot(agg$item_obj)",
        sprintf('ggplot2::ggsave(%s, plot = p, width = 7.5, height = 4.8, dpi = 150, bg = "white")', deparse(png_path))
      )
    } else if (kind == "trajectory") {
      c(
        "library(ggplot2)",
        sprintf("agg <- readRDS(%s)", deparse(ref$meta$agg_plot_path)),
        "df <- agg$reliability; df$wave <- factor(df$wave, levels = df$wave)",
        "df$ymin <- df$mean_theta - 1.96 * df$se_mean_theta; df$ymax <- df$mean_theta + 1.96 * df$se_mean_theta",
        'p <- ggplot(df, aes(x = wave, y = mean_theta, group = 1)) + geom_ribbon(aes(ymin = ymin, ymax = ymax), alpha = 0.2, fill = "#2b6cb0") + geom_line(linewidth = 1.1, color = "#2b6cb0") + geom_point(size = 3) + theme_minimal()',
        sprintf('ggsave(%s, plot = p, width = 7.5, height = 4.8, dpi = 150, bg = "white")', deparse(png_path))
      )
    } else if (kind == "ability_dist") {
      c(
        "library(ggplot2)",
        sprintf("agg <- readRDS(%s)", deparse(ref$meta$agg_plot_path)),
        'p <- ggplot(agg$bins, aes(x = mid, y = count)) + geom_col(width = 0.45, fill = "#3182ce") + facet_wrap(~ wave, scales = "free_y") + theme_minimal()',
        sprintf('ggsave(%s, plot = p, width = 7.5, height = 4.8, dpi = 150, bg = "white")', deparse(png_path))
      )
    } else {
      c(
        "library(ggplot2)",
        sprintf("agg <- readRDS(%s)", deparse(ref$meta$agg_plot_path)),
        'df <- agg$item_fit[is.finite(agg$item_fit$infit), , drop = FALSE]; df$item_id <- factor(df$item_id, levels = rev(df$item_id))',
        'p <- ggplot(df, aes(x = infit, y = item_id)) + geom_vline(xintercept = c(0.7, 1.3), linetype = "dashed", color = "#c53030") + geom_point(size = 2.8) + theme_minimal()',
        sprintf('ggsave(%s, plot = p, width = 7.5, height = 4.8, dpi = 150, bg = "white")', deparse(png_path))
      )
    }
    plot_script_path <- write_repro_script(plot_repro, out_dir = dest_dir, prefix = paste0("kit_plot_", kind), ext = "R")
    plot_script_uri <- encode_file_uri(plot_script_path)
    png_uri <- encode_file_uri(png_path)
    kit_result(
      status = if (length(warns) > 0L) "warning" else "ok",
      data = list(
        plot_artifact_id = aid,
        plot_kind = kind,
        plot_path = png_path,
        plot_script_path = plot_script_path
      ),
      warnings = warns,
      reproducible_r_code = paste(plot_repro, collapse = "\n"),
      source_tool = sprintf(
        "[%s](%s) / [%s](%s) (\u5957\u4ef6\uff1aggplot2, kits, callr; kind=%s)",
        basename(plot_script_path), plot_script_uri, basename(png_path), png_uri, kind
      ),
      disclaimer = "\u672c\u5716\u50c5\u542b n >= 10 \u53bb\u8b58\u5225\u5316\u5f59\u7e3d\u7d71\u8a08\uff0c\u4e0d\u542b\u53d7\u8a66\u8005\u500b\u8cc7\uff1b\u8acb\u4f9d\u539f\u8cc7\u6599\u5eab IRB \u8207 DUA \u898f\u7bc4\u4f7f\u7528\u3002"
    )
  }, error = function(e) {
    if (file.exists(png_path)) unlink(png_path)
    sanitize_error(e, code = "ERR_PLOT")
  })
}
