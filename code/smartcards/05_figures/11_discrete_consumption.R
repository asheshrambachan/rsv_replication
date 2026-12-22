# The discrete consumption experiment calls this after estimation. To rerender
# saved tables, read aggregate.csv, by_bin.csv, bins.csv and, for quartiles,
# q1_comparison.csv from the run folder.
discrete_consumption_figures <- function(aggregate, by_bin, bins, cfg, q1_comparison = NULL) {
  suppressPackageStartupMessages(library(ggplot2))
  methods <- c(benchmark = "Experimental benchmark",
               uncalibrated_updated = "RSV without employment",
               calibrated_updated = "RSV with employment")
  colors <- c("#35445A", "#2075B8", "#BF5218")
  shapes <- c(15, 16, 17)
  for (table in list(aggregate, by_bin)) {
    if (!setequal(table$stage, names(methods))) stop("Missing or unexpected estimation stage.")
  }
  aggregate$method <- factor(aggregate$stage, levels = names(methods))
  by_bin$method <- factor(by_bin$stage, levels = names(methods))
  k <- nrow(bins)
  bin_note <- if (k == 4L) {
    "Quartiles use the original study sample before imagery matching. Bin means use observational villages."
  } else {
    sprintf("The observational sample defines the %d bins and their mean consumption values.", k)
  }
  ci <- paste0(format(100 * cfg$level), "%")
  note <- sprintf("%s pointwise confidence intervals from %s whole-mandal bootstrap draws. Cutoffs, bin means and predictions held fixed.",
                  ci, format(cfg$B, big.mark = ","))
  if (!is.null(cfg$covariates)) {
    label <- if (is.null(cfg$x_label)) paste(setdiff(names(cfg$covariates), "shrid2"),
                                             collapse = ", ") else cfg$x_label
    x_note <- paste0("Adjusted for ", label, ". Stratum weights use experimental village shares.")
    note <- paste(x_note, note, sep = "\n")
  }
  if (any(!is.finite(c(aggregate$ci_lower, by_bin$ci_lower)))) {
    note <- paste(note, "\nIntervals are withheld for failed estimates or draws. See the results tables.")
  }
  style <- list(
    scale_color_manual(values = colors, labels = unname(methods), drop = FALSE),
    scale_shape_manual(values = shapes, labels = unname(methods), drop = FALSE),
    theme_minimal(base_size = 12),
    theme(text = element_text(colour = "#1D3144"),
          panel.grid.minor = element_blank(), panel.grid.major = element_line(colour = "#E2E8ED"),
          plot.title = element_text(face = "bold", size = 17, margin = margin(b = 6)),
          plot.subtitle = element_text(size = 11, colour = "#465C70", margin = margin(b = 10)),
          plot.title.position = "plot", plot.caption.position = "plot",
          plot.caption = element_text(hjust = 0, size = 9, colour = "#465C70", margin = margin(t = 12)),
          axis.title = element_text(size = 11), axis.text = element_text(size = 10, colour = "#243747"),
          legend.position = "top", legend.justification = "left", legend.title = element_blank(),
          legend.text = element_text(size = 10), legend.margin = margin(0, 0, 6, 0),
          plot.margin = margin(16, 20, 14, 16))
  )
  aggregate$label <- ifelse(is.finite(aggregate$ci_lower),
    sprintf("%.0f  [%.0f, %.0f]", aggregate$estimate, aggregate$ci_lower, aggregate$ci_upper),
    ifelse(is.finite(aggregate$estimate), sprintf("%.0f  [CI unavailable]", aggregate$estimate), "Unavailable"))
  mean_plot <- ggplot(aggregate, aes(x = estimate, y = method, colour = method, shape = method)) +
    style +
    geom_vline(xintercept = 0, colour = "#748597", linetype = "dashed", linewidth = .5) +
    geom_errorbar(aes(xmin = ci_lower, xmax = ci_upper), orientation = "y",
                  width = .14, linewidth = .8, na.rm = TRUE) +
    geom_point(size = 3.6, na.rm = TRUE) +
    geom_text(aes(label = label), x = Inf, hjust = -.1, size = 3.8, fontface = "bold") +
    scale_y_discrete(limits = rev(names(methods)), labels = methods) +
    scale_x_continuous(labels = scales::label_comma(), expand = expansion(mult = .07)) +
    coord_cartesian(clip = "off") +
    labs(title = "Effect of early Smartcard assignment on mean consumption",
         subtitle = bin_note,
         x = "Change in annual consumption per person (2012 INR)", y = NULL, caption = note) +
    theme(legend.position = "none", panel.grid.major.y = element_blank(),
          axis.title.x = element_text(margin = margin(t = 8)),
          plot.margin = margin(16, 155, 14, 16))

  # Position the three estimates side by side, even if an interval is unavailable.
  by_bin$x <- by_bin$bin + (as.integer(by_bin$method) - 2L) * .20
  bin_labels <- paste0(if (k == 4L) "Q" else "Bin ", bins$bin, "\n",
                       format(round(bins$consumption_mean), big.mark = ",", trim = TRUE))
  bin_plot <- ggplot(by_bin, aes(x = x, y = estimate, colour = method, shape = method)) +
    style +
    geom_hline(yintercept = 0, colour = "#748597", linetype = "dashed", linewidth = .5) +
    geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), width = .085, linewidth = .75, na.rm = TRUE) +
    geom_point(size = 3.3, na.rm = TRUE) +
    scale_x_continuous(breaks = bins$bin, labels = bin_labels, limits = c(.5, k + .5), expand = c(0, 0)) +
    scale_y_continuous(expand = expansion(mult = .09)) +
    labs(title = "Effect of early Smartcard assignment by consumption bin",
         subtitle = bin_note,
         y = "Change in probability (percentage points)",
         x = "Consumption bin and mean annual consumption per person (2012 INR)", caption = note) +
    theme(panel.grid.major.x = element_blank(), axis.text.x = element_text(lineheight = 1.15),
          axis.title.x = element_text(margin = margin(t = 10)), axis.title.y = element_text(margin = margin(r = 8)))
  plots <- list(mean_consumption = mean_plot, consumption_bins = bin_plot)
  if (!is.null(q1_comparison)) {
    # Keep the shared experimental benchmark separate from the four RSV estimates.
    values <- q1_comparison
    values$label <- ifelse(is.finite(values$ci_lower),
      sprintf("%.2f [%.2f, %.2f]", values$estimate, values$ci_lower, values$ci_upper),
      ifelse(is.finite(values$estimate), sprintf("%.2f  [CI unavailable]", values$estimate), "Unavailable"))
    comparison_rows <- c("Binary", "Four bins", "Four bins minus binary")
    table_row <- function(model) {
      rows <- values[values$model == model, ]
      stopifnot(nrow(rows) == 2L, setequal(rows$stage, names(methods)[-1L]))
      paste0("| ", model, " | ", paste(rows$label[match(names(methods)[-1L], rows$stage)],
                                      collapse = " | "), " |")
    }
    markdown <- c("### Effect of early Smartcard assignment on the lowest consumption quartile",
      "", sprintf("Effects in percentage points with %s pointwise confidence intervals.", ci),
      paste0("The shared experimental benchmark is **", values$label[values$stage == "benchmark"], "**."),
      "", "| Primary outcome | RSV without employment | RSV with employment |", "|---|---:|---:|",
      vapply(comparison_rows, table_row, character(1L)), "",
      "Binary RSV uses the original Q1 indicator. Four-bin RSV estimates all four probability changes jointly.",
      "Both use estimated variance weights. Employment calibration uses a linear term for 2013 nonfarm employment (`ec13_emp_all`).",
      "", "The last row gives the difference between the two Q1 estimates.",
      sprintf("Both fits use the same villages and %s paired whole-mandal bootstrap draws. The intervals hold cutoffs and fitted predictions fixed.",
              format(cfg$B, big.mark = ",")))
    if (!is.null(cfg$covariates)) markdown <- append(markdown, c("", x_note), after = 1L)
    cat("\n", paste(markdown, collapse = "\n"), "\n", sep = "")

    points <- values[values$model %in% c("Benchmark", "Binary", "Four bins"), ]
    points$method <- factor(points$stage, levels = names(methods))
    points$y <- match(points$model, c("Four bins", "Binary", "Benchmark")) +
      c(0, .17, -.17)[as.integer(points$method)]
    plots$q1_comparison <- ggplot(points, aes(estimate, y, colour = method, shape = method)) +
      style +
      geom_hline(yintercept = c(1.5, 2.5), colour = "#E2E8ED", linewidth = .45) +
      geom_vline(xintercept = 0, colour = "#748597", linetype = "dashed", linewidth = .5) +
      geom_errorbar(aes(xmin = ci_lower, xmax = ci_upper), orientation = "y",
                    width = .105, linewidth = .8, na.rm = TRUE) +
      geom_point(size = 3.5, na.rm = TRUE) +
      geom_text(aes(label = label), x = Inf, hjust = -.08, size = 3.7, fontface = "bold",
                show.legend = FALSE) +
      scale_y_continuous(breaks = 1:3, labels = c("Four bins", "Binary", "Benchmark"),
                         limits = c(.54, 3.34), expand = c(0, 0)) +
      scale_x_continuous(expand = expansion(mult = .06)) +
      coord_cartesian(clip = "off") +
      labs(title = "Effect of early Smartcard assignment on the lowest consumption quartile",
           subtitle = "Binary RSV uses a Q1 indicator. Four-bin RSV estimates changes in all four quartiles jointly.",
           x = "Change in the probability of being in Q1 (percentage points)", y = NULL, caption = note) +
      theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(face = "bold"),
            axis.title.x = element_text(margin = margin(t = 9)),
            plot.margin = margin(16, 168, 14, 16))
  }
  if (!is.null(cfg$output_dir)) {
    out <- file.path(cfg$output_dir, paste0(k, "_bins"))
    dir.create(out, recursive = TRUE, showWarnings = FALSE)
    write.csv(aggregate[setdiff(names(aggregate), c("method", "label"))], file.path(out, "aggregate.csv"), row.names = FALSE)
    write.csv(by_bin[setdiff(names(by_bin), c("method", "x"))], file.path(out, "by_bin.csv"), row.names = FALSE)
    write.csv(bins, file.path(out, "bins.csv"), row.names = FALSE)
    if (!is.null(q1_comparison)) {
      write.csv(q1_comparison, file.path(out, "q1_comparison.csv"), row.names = FALSE)
      writeLines(markdown, file.path(out, "q1_comparison.md"))
    }
    # A bundled font keeps PNG text legible on machines with limited system fonts.
    png_theme <- NULL
    lato <- system.file("rmd/h/bootstrap/css/fonts", c("Lato.ttf", "LatoBold.ttf"), package = "rmarkdown")
    if (requireNamespace("ragg", quietly = TRUE) && length(lato) == 2L &&
        utils::packageVersion("ggplot2") >= "4.0.0") {
      systemfonts::register_font("RSV Lato", plain = lato[1], bold = lato[2])
      png_theme <- theme(text = element_text(family = "RSV Lato"), geom = element_geom(family = "RSV Lato"))
    }
    for (name in names(plots)) {
      is_mean <- name == "mean_consumption"
      width <- if (name == "q1_comparison") 10.5 else if (is_mean) 9.5 else max(9.5, 1.1 * k)
      height <- if (is_mean) 3.9 else 5.7
      ggsave(file.path(out, paste0(name, ".pdf")), plots[[name]], width = width, height = height,
             device = grDevices::pdf, useDingbats = FALSE, bg = "white", limitsize = FALSE)
      if (requireNamespace("ragg", quietly = TRUE)) {
        ggsave(file.path(out, paste0(name, ".png")), plots[[name]] + png_theme, width = width, height = height,
               device = ragg::agg_png, dpi = 180, bg = "white", limitsize = FALSE)
      }
    }
    cat("Saved estimates and figures to", out, "\n")
  }
  plots
}
