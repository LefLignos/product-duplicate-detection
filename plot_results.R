# ============================================================
# Publication-ready LSH trade-off figure
# ============================================================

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
means <- aggregate(
  results[, c("fraction_comparisons", metrics)],
  by = list(bands = results$bands),
  FUN = mean
)

sds <- aggregate(
  results[, metrics],
  by = list(bands = results$bands),
  FUN = sd
)

x <- 100 * means$fraction_comparisons
highlight <- which(means$bands == 24)

x_ticks <- c(0.1, 1, 10, 100)

# New output filename
figure_path <- file.path(
  figures_dir,
  "lsh_tradeoffs_large.pdf"
)

# PDF dimensions and base font size
pdf(
  figure_path,
  width = 6,
  height = 4,
  pointsize = 16,
  family = "Helvetica"
)

# Set layout first
par(mfrow = c(2, 2))

# Explicit physical margins and font scaling
par(
  mai = c(0.32, 0.48, 0.32, 0.15),
  omi = c(0.30, 0, 0.05, 0),
  mgp = c(1.5, 0.35, 0),
  tcl = -0.2,
  las = 1,
  cex = 1,
  bty = "l"
)

for (j in seq_along(metrics)) {
  
  y <- means[[metrics[j]]]
  spread <- sds[[metrics[j]]]
  
  lower <- pmax(0, y - spread)
  upper <- pmin(1, y + spread)
  
  # Explicit vertical axes
  if (metrics[j] == "pair_completeness") {
    y_max <- 1.05
    y_ticks <- c(0, 0.5, 1)
  } else if (metrics[j] == "f1") {
    y_max <- 0.85
    y_ticks <- c(0, 0.2, 0.4, 0.6, 0.8)
  } else {
    y_max <- 0.085
    y_ticks <- c(0, 0.02, 0.04, 0.06, 0.08)
  }
  
  # Empty plotting area
  plot(
    x, y,
    type = "n",
    log = "x",
    xlim = c(0.035, 110),
    ylim = c(0, y_max),
    axes = FALSE,
    ann = FALSE,
    xaxs = "i",
    yaxs = "i"
  )
  
  # Horizontal grid
  abline(
    h = y_ticks,
    col = "grey90",
    lwd = 0.7
  )
  
  # Explicit x-axis font size
  axis(
    side = 1,
    at = x_ticks,
    labels = x_ticks,
    cex.axis = 0.95
  )
  
  # Explicit y-axis font size
  axis(
    side = 2,
    at = y_ticks,
    labels = y_ticks,
    cex.axis = 0.95
  )
  
  box(bty = "l")
  
  # Explicit panel title font size
  title(
    main = panel_titles[j],
    cex.main = 1,
    font.main = 2,
    line = 0.4
  )
  
  # Standard deviation error bars
  arrows(
    x0 = x,
    y0 = lower,
    x1 = x,
    y1 = upper,
    angle = 90,
    code = 3,
    length = 0.035,
    col = "grey45",
    lwd = 1
  )
  
  # Mean performance
  lines(x, y, lwd = 1.6)
  
  points(
    x, y,
    pch = 16,
    cex = 0.65
  )
  
  # Highlight 24 bands
  points(
    x[highlight],
    y[highlight],
    pch = 23,
    bg = "white",
    col = "black",
    cex = 1.1,
    lwd = 1.5
  )
}

# Shared horizontal axis label
mtext(
  "Candidate pairs (%)",
  side = 1,
  outer = TRUE,
  line = 0.3,
  cex = 1
)

dev.off()

cat("Updated figure saved to:", figure_path, "\n")

# Open the new PDF directly on Mac
system2("open", shQuote(figure_path))