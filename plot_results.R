# ============================================================
# Publication-ready compact LSH trade-off figure
# ============================================================

library(ggplot2)

results_dir <- "results/weighted_hybrid_simplified"
figures_dir <- file.path(results_dir, "figures")

dir.create(figures_dir, recursive = TRUE, showWarnings = FALSE)

# Load experimental results
results <- read.csv(
  file.path(results_dir, "lsh_test_results.csv")
)

metrics <- c(
  "pair_quality",
  "pair_completeness",
  "f1_star",
  "f1"
)

panel_titles <- c(
  "(a) Pair quality",
  "(b) Pair completeness",
  "(c) F1*",
  "(d) Final F1"
)

# Calculate means and standard deviations
plot_data <- do.call(rbind, lapply(seq_along(metrics), function(j) {
  
  metric <- metrics[j]
  
  means <- aggregate(
    results[, c("fraction_comparisons", metric)],
    by = list(bands = results$bands),
    FUN = mean
  )
  
  sds <- aggregate(
    results[[metric]],
    by = list(bands = results$bands),
    FUN = sd
  )
  
  data.frame(
    bands = means$bands,
    comparisons = 100 * means$fraction_comparisons,
    mean = means[[metric]],
    sd = sds$x[match(means$bands, sds$bands)],
    metric = panel_titles[j]
  )
}))

plot_data$metric <- factor(
  plot_data$metric,
  levels = panel_titles
)

# Error bars truncated to valid metric range
plot_data$lower <- pmax(0, plot_data$mean - plot_data$sd)
plot_data$upper <- pmin(1, plot_data$mean + plot_data$sd)

# Construct compact figure
p <- ggplot(
  plot_data,
  aes(x = comparisons, y = mean)
) +
  geom_errorbar(
    aes(ymin = lower, ymax = upper),
    width = 0.045,
    linewidth = 0.3,
    colour = "grey45"
  ) +
  geom_line(
    linewidth = 0.4,
    colour = "black"
  ) +
  geom_point(
    size = 1.3,
    colour = "black"
  ) +
  geom_point(
    data = subset(plot_data, bands == 24),
    shape = 23,
    fill = "white",
    colour = "black",
    size = 2.2,
    stroke = 0.5
  ) +
  facet_wrap(
    ~ metric,
    ncol = 2,
    scales = "free_y"
  ) +
  scale_x_log10(
    breaks = c(0.1, 1, 10, 100),
    labels = c("0.1", "1", "10", "100"),
    expand = expansion(mult = c(0.04, 0.05))
  ) +
  scale_y_continuous(
    limits = c(0, NA),
    breaks = scales::breaks_pretty(n = 3),
    expand = expansion(mult = c(0.02, 0.06))
  ) +
  labs(
    x = "Candidate pairs (%)",
    y = NULL
  ) +
  theme_bw(
    base_size = 11,
    base_family = "serif"
  ) +
  theme(
    # Panel titles
    strip.background = element_blank(),
    strip.text = element_text(
      size = 11,
      face = "plain",
      margin = margin(t = 1, b = 3)
    ),
    
    # Axis typography
    axis.text = element_text(
      size = 10,
      colour = "black"
    ),
    axis.text.x = element_text(
      margin = margin(t = 2)
    ),
    axis.text.y = element_text(
      margin = margin(r = 2)
    ),
    axis.title.x = element_text(
      size = 11,
      margin = margin(t = 4)
    ),
    
    # Gridlines
    panel.grid.major.x = element_blank(),
    panel.grid.major.y = element_line(
      colour = "grey88",
      linewidth = 0.25
    ),
    panel.grid.minor = element_blank(),
    
    # Panel borders and axes
    panel.border = element_blank(),
    axis.line = element_line(
      colour = "black",
      linewidth = 0.3
    ),
    axis.ticks = element_line(
      linewidth = 0.25
    ),
    axis.ticks.length = grid::unit(1.2, "mm"),
    
    # Compact panel spacing
    panel.spacing.x = grid::unit(0.5, "cm"),
    panel.spacing.y = grid::unit(0.3, "cm"),
    
    # Minimal external whitespace
    plot.margin = margin(2, 4, 2, 2)
  )

# Display in RStudio
print(p)

# Save compact publication figure
figure_path <- file.path(
  figures_dir,
  "lsh_tradeoffs_compact.pdf"
)

ggsave(
  filename = figure_path,
  plot = p,
  width = 4.8,
  height = 2.6,
  units = "in",
  device = "pdf"
)

cat(
  "Figure saved to:",
  normalizePath(figure_path),
  "\n"
)