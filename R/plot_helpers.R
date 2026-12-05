# Environmental space (PC1 vs. PC2) ggplot2 helper

build_pc_plot <- function(accessible_df,
                          selected_df,
                          alpha = DEFAULT_ACCESSIBLE_ALPHA,
                          xlim = NULL,
                          ylim = NULL,
                          n_priority = 0L) {
  p <- ggplot2::ggplot(
    data = accessible_df,
    mapping = ggplot2::aes(x = PC1, y = PC2)
  ) +
    ggplot2::geom_point(
      color = COLOR_ACCESSIBLE_PLOT,
      alpha = alpha,
      size = 1.6
    )

  if (nrow(selected_df) > 0L) {
    plot_sel <- selected_df
    plot_sel$status <- factor(
      classify_selected_sites(
        plot_sel,
        n_priority = n_priority,
        accessible_ids = accessible_df$site_id
      ),
      levels = c("Priority/Sampled", "Planned", "Uploaded")
    )
    planned_df <- plot_sel[plot_sel$status == "Planned", , drop = FALSE]
    uploaded_df <- plot_sel[plot_sel$status == "Uploaded", , drop = FALSE]
    priority_df <- plot_sel[
      plot_sel$status == "Priority/Sampled",
      ,
      drop = FALSE
    ]

    if (nrow(planned_df) > 0L) {
      p <- p + ggplot2::geom_point(
        data = planned_df,
        mapping = ggplot2::aes(x = PC1, y = PC2, color = status),
        size = 2.6,
        alpha = 1,
        inherit.aes = FALSE
      )
    }

    if (nrow(uploaded_df) > 0L) {
      p <- p + ggplot2::geom_point(
        data = uploaded_df,
        mapping = ggplot2::aes(x = PC1, y = PC2, color = status),
        size = 2.8,
        alpha = 1,
        inherit.aes = FALSE
      )
    }

    if (nrow(priority_df) > 0L) {
      p <- p + ggplot2::geom_point(
        data = priority_df,
        mapping = ggplot2::aes(x = PC1, y = PC2, color = status),
        size = 3.2,
        alpha = 1,
        inherit.aes = FALSE
      )
    }
  }

  is_unzoomed <- is.null(xlim) && is.null(ylim)
  p +
    ggplot2::scale_color_manual(
      name = NULL,
      values = c(
        "Priority/Sampled" = COLOR_PRIORITY,
        "Planned" = COLOR_PLANNED,
        "Uploaded" = COLOR_UPLOADED
      ),
      drop = FALSE
    ) +
    ggplot2::coord_cartesian(
      xlim = xlim,
      ylim = ylim,
      expand = is_unzoomed
    ) +
    ggplot2::labs(
      x = "PC1",
      y = "PC2"
    ) +
    ggplot2::theme_bw(base_size = 12) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      legend.position = "top"
    )
}
