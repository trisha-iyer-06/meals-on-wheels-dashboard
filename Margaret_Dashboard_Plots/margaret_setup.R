margaret_data <- setNames(
  lapply(1:6, function(i) {
    readRDS(
      file.path(
        "Margaret_Dashboard_Plots",
        paste0("Plot_", i),
        paste0("plot_", i, "_data.rds")
      )
    )
  }),
  paste0("plot_", 1:6)
)

margaret_context <- readRDS(
  "Margaret_Dashboard_Plots/plot_context.rds"
)

margaret_caption <- function(...) {
  str_wrap(paste(...), width = 110)
}

margaret_theme <- function() {
  theme_minimal(base_size = 12) +
    theme(
      panel.grid.minor = element_blank(),
      panel.grid.major.y = element_blank(),
      
      plot.title = element_text(
        face = "bold",
        colour = "#012169",
        size = 16
      ),
      
      plot.subtitle = element_text(
        size = 10,
        margin = margin(b = 12)
      ),
      
      plot.caption = element_text(
        size = 9,
        hjust = 0
      ),
      
      legend.position = "bottom",
      axis.title.y = element_blank(),
      plot.margin = margin(12, 30, 12, 12)
    )
}

margaret_count_plot <- function(
    data, title, subtitle, caption,
    label_width = 26,
    headroom = 0.35
) {
  
  ggplot(data, aes(x = n_plot, y = category)) +
    geom_col(fill = "#012169", width = 0.65) +
    
    geom_text(
      aes(label = count_label),
      hjust = -0.08,
      size = 3.5
    ) +
    
    scale_y_discrete(
      drop = FALSE,
      labels = function(x) str_wrap(x, label_width)
    ) +
    
    scale_x_continuous(
      labels = label_comma(),
      expand = expansion(mult = c(0, headroom))
    ) +
    
    labs(
      title = title,
      subtitle = subtitle,
      x = "Distinct people",
      caption = caption
    ) +
    
    margaret_theme()
}

margaret_comparison_plot <- function(
    data, title, subtitle, caption
) {
  
  ggplot(
    data,
    aes(
      x = share_plot,
      y = category,
      fill = population,
      group = population
    )
  ) +
    geom_col(
      position = position_dodge(width = 0.8),
      width = 0.7
    ) +
    
    geom_text(
      aes(label = share_label),
      position = position_dodge(width = 0.8),
      hjust = -0.08,
      size = 3.2
    ) +
    
    scale_fill_manual(
      values = c(
        "Served" = "#012169",
        "Waitlisted" = "#C38218"
      )
    ) +
    
    scale_y_discrete(
      drop = FALSE,
      labels = function(x) str_wrap(x, 28)
    ) +
    
    scale_x_continuous(
      labels = label_percent(accuracy = 1),
      expand = expansion(mult = c(0, 0.28))
    ) +
    
    labs(
      title = title,
      subtitle = subtitle,
      x = "Share of each population",
      fill = NULL,
      caption = caption
    ) +
    
    margaret_theme()
}
