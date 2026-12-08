# Privacy-safe aggregate plotting tool: kit_plot
# Renders PNG figures using ggplot2 inside callr subprocess; NEVER plots individual points or IDs

kit_plot <- function(kind = c("trajectory", "ability_dist", "item_fit"),
                     score_artifact_id,
                     title = NULL,
                     out_dir = NULL) {
  kind <- match.arg(kind)
  ref <- resolve_artifact(score_artifact_id)
  if (is.null(ref) || is.null(ref$meta$agg_plot_path) || !file.exists(ref$meta$agg_plot_path)) {
    return(kit_result(
      status = "blocked",
      blocked_reasons = "Valid score_artifact_id with aggregate plot metadata is required."
    ))
  }

  dest_dir <- kit_artifact_dir(out_dir)
  png_path <- next_artifact_path(dest_dir, paste0("kit_plot_", kind), "png")

  tryCatch({
    res <- callr::r(
      function(agg_rds, p_kind, p_title, dst_png, lib_paths) {
        .libPaths(lib_paths)
        suppressPackageStartupMessages(library(ggplot2))
        agg <- readRDS(agg_rds)

        if (p_kind == "trajectory") {
          df <- agg$reliability
          df$wave <- factor(df$wave, levels = df$wave)
          df$ymin <- df$mean_theta - 1.96 * df$se_mean_theta
          df$ymax <- df$mean_theta + 1.96 * df$se_mean_theta
          p <- ggplot(df, aes(x = wave, y = mean_theta, group = 1)) +
            geom_ribbon(aes(ymin = ymin, ymax = ymax), alpha = 0.2, fill = "#2b6cb0") +
            geom_line(linewidth = 1.1, color = "#2b6cb0") +
            geom_point(size = 3, color = "#1a365d") +
            labs(
              title = if (!is.null(p_title)) p_title else "Mean WLE Trajectory (95% CI)",
              x = "Wave",
              y = "Mean Ability (logit)"
            ) +
            theme_minimal(base_size = 13)
        } else if (p_kind == "ability_dist") {
          df <- agg$bins
          if (is.null(df) || nrow(df) == 0L) {
            return(list(blocked = TRUE, reason = "No histogram bins meet minimum cell size (n >= 10) for privacy-safe plotting."))
          }
          df$wave <- factor(df$wave, levels = unique(agg$reliability$wave))
          p <- ggplot(df, aes(x = mid, y = count)) +
            geom_col(width = 0.45, fill = "#3182ce", alpha = 0.85) +
            facet_wrap(~ wave, scales = "free_y") +
            labs(
              title = if (!is.null(p_title)) p_title else "Binned Ability Distribution (n >= 10 per bin)",
              x = "Ability (logit)",
              y = "Count"
            ) +
            theme_minimal(base_size = 12)
        } else {
          df <- agg$item_fit
          df <- df[is.finite(df$infit), , drop = FALSE]
          df$item_id <- factor(df$item_id, levels = rev(df$item_id))
          p <- ggplot(df, aes(x = infit, y = item_id)) +
            geom_vline(xintercept = c(0.7, 1.3), linetype = "dashed", color = "#c53030") +
            geom_vline(xintercept = 1.0, linetype = "dotted", color = "#718096") +
            geom_point(size = 2.8, color = "#2b6cb0") +
            labs(
              title = if (!is.null(p_title)) p_title else "Item Infit MNSQ Diagnostics",
              x = "Infit MNSQ (acceptable: 0.7 - 1.3)",
              y = "Item"
            ) +
            theme_minimal(base_size = 12)
        }

        ggsave(dst_png, plot = p, width = 7.5, height = 4.8, dpi = 150, bg = "white")
        list(blocked = FALSE, file = dst_png)
      },
      args = list(
        agg_rds = ref$meta$agg_plot_path,
        p_kind = kind,
        p_title = title,
        dst_png = png_path,
        lib_paths = .libPaths()
      ),
      timeout = 45
    )

    if (isTRUE(res$blocked)) {
      return(kit_result(status = "blocked", blocked_reasons = res$reason))
    }

    aid <- register_artifact(png_path, kind = paste0("plot_", kind), meta = list(kind = kind))
    kit_result(
      status = "ok",
      data = list(
        plot_artifact_id = aid,
        plot_kind = kind,
        plot_path = png_path
      ),
      source_tool = sprintf("kitmcp::kit_plot (kind=%s, ggplot2)", kind),
      disclaimer = "本圖僅含 n >= 10 去識別化彙總統計，不含受試者個資；請依原資料庫 IRB 與 DUA 規範使用。"
    )
  }, error = function(e) {
    if (file.exists(png_path)) unlink(png_path)
    sanitize_error(e, code = "ERR_PLOT")
  })
}
