# Compare completed consumption runs. Uses saved predictions and draws only.
# The paired change is the estimate with X minus the same estimator without X.
consumption_covariate_comparison <- local({
  root <- "data/interim/smartcards/empirical_discrete_consumption"
  out <- "figures/smartcards/discrete_consumption_x"
  runs <- unique(c("none", getOption("rsv.secondary.x.runs", c("district", "density", "banking"))))
  labels <- c(none = "None", district = "District", density = "Village density",
    banking = "Mandal banking", population = "Village population", paved = "Mandal paved roads",
    village_bank = "Village bank", density_banking = "Density and banking")
  load_fit <- function(name, tag) {
    path <- file.path(paste0(root, "_x"), name, paste0(tag, ".Rds"))
    # The original discrete exercise saved these same two fits under longer names.
    if (name == "none" && !file.exists(path)) {
      old <- if (tag == "binary") "binary" else "quartiles"
      path <- file.path(root, paste0(old, "_1000trees_1000draws.Rds"))
    }
    if (!file.exists(path)) stop("Missing complete run at ", path)
    fit <- readRDS(path)
    b <- fit$bootstrap
    stopifnot(!is.null(b$level_draws), b$level == .9, b$B == 1000L, b$seed == 42L,
              fit$models$Y$num.trees == 1000L, (name == "none") == is.null(fit$X))
    fit
  }
  check_pair <- function(a, b) {
    same <- function(x, y, fields) all(vapply(fields, function(f) identical(x[[f]], y[[f]]), logical(1)))
    stopifnot(same(a, b, c("models", "seed", "y_levels", "yK", "secondary",
                           "sigma2.lower", "sigma2.quantile")),
              same(a$data, b$data, c("Y", "D", "S_o", "S_e")),
              same(a$bootstrap, b$bootstrap, c("seed", "clusters", "strata", "method", "B", "level")),
              same(a$bootstrap$draws, b$bootstrap$draws, c("stage", "draw")))
  }
  extract <- function(fit, stage, measure) {
    sel <- fit$bootstrap$draws$stage == stage
    if (measure == "mean") {
      point <- fit$results$tau[fit$results$stage == stage]
      draws <- fit$bootstrap$draws$tau[sel]
    } else {
      col <- if (measure == "binary") 2L else 1L
      e <- fit$level_effects
      point <- 100 * e$estimate[e$stage == stage & e$y_level == fit$y_levels[col]]
      draws <- 100 * fit$bootstrap$level_draws[sel, col]
    }
    draws[fit$bootstrap$draws$status[sel] != "ok"] <- NA_real_
    stopifnot(length(point) == 1L, length(draws) == fit$bootstrap$B)
    list(point = point, draws = draws)
  }
  ci <- function(point, draws) {
    if (!is.finite(point) || any(!is.finite(draws))) return(c(NA_real_, NA_real_))
    point + c(-1, 1) * qnorm(.95) * sd(draws)
  }
  results <- diagnostics <- list()
  for (tag in c("binary", "4_bins")) {
    base <- load_fit("none", tag)
    for (name in runs) {
      fit <- if (name == "none") base else load_fit(name, tag)
      check_pair(base, fit)
      stages <- c("uncalibrated_updated", "calibrated_updated")
      for (stage in stages) {
        employment <- if (stage == stages[1]) "Without" else "With"
        effect <- fit$effects[[stage]]
        if (name != "none" && !is.null(effect)) {
          d <- effect$by_x
          # Also check saved fits from before experimental weighting was mandatory.
          id <- vctrs::vec_match(fit$X, d[fit$X_cols])
          experimental <- fit$data$S_e == 1
          expected <- tabulate(id[experimental], nbins = nrow(d)) / sum(experimental)
          if (!isTRUE(all.equal(d$weight, expected, tolerance = 1e-12, check.attributes = FALSE))) {
            stop("Refit ", name, " with experimental stratum weights.")
          }
          cells <- fit$state$diagnostics
          d$group <- do.call(paste, c(as.list(d[fit$X_cols]), sep = " / "))
          d$minimum_observations <- apply(matrix(cells$n_observational, nrow = nrow(d),
            byrow = TRUE), 1L, min)
          if (employment == "Without") d$balance <- d$M_condition <- NA_real_
          diagnostics[[length(diagnostics) + 1L]] <- data.frame(adjustment = name, outcome = tag,
            employment = employment, d[setdiff(names(d), fit$X_cols)])
        }
        measures <- if (tag == "binary") "binary" else c("quartiles", "mean")
        for (measure in measures) {
          est <- extract(fit, stage, measure)
          ref <- extract(base, stage, measure)
          diff <- est$point - ref$point
          draws <- est$draws - ref$draws
          bounds <- ci(est$point, est$draws)
          db <- ci(diff, draws)
          squares <- (est$draws - mean(est$draws))^2
          peak <- if (all(is.finite(squares)) && sum(squares) > 0) which.max(squares) else NA_integer_
          results[[length(results) + 1L]] <- data.frame(adjustment = name, outcome = measure,
            employment = employment, estimate = est$point, lower = bounds[1], upper = bounds[2],
            change = diff, change_lower = db[1], change_upper = db[2],
            failed = sum(!is.finite(est$draws)), failed_pairs = sum(!is.finite(draws)),
            largest_draw = peak, share_of_variance = squares[peak] / sum(squares),
            unit = if (measure == "mean") "2012 INR per person per year" else "percentage points")
        }
      }
    }
  }
  table <- do.call(rbind, results)
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  write.csv(table, file.path(out, "comparison.csv"), row.names = FALSE)
  if (length(diagnostics)) write.csv(do.call(rbind, diagnostics), file.path(out, "by_stratum.csv"), row.names = FALSE)
  header <- c("# Smartcards consumption estimates by baseline adjustment", "",
    sprintf("All comparisons use %s villages, including %s experimental and %s observational villages with %s in both samples.",
      format(nrow(base$data), big.mark = ","), format(base$n.exp, big.mark = ","),
      format(base$n.obs, big.mark = ","), format(base$n.both, big.mark = ",")),
    "Within each stratum, RSV estimates the treatment effect with or without linear calibration on 2013 nonfarm employment.",
    "The overall effect weights strata by their shares of experimental villages. Each adjustment is a separate fit.",
    "", "Village density and mandal banking coverage each use two groups split at their 2001 median, with ties in the lower group.",
    "Density uses population per square kilometer. Banking coverage uses the mandal share of villages with banking facilities.",
    "", "Brackets give 90% normal confidence intervals. Changes subtract the corresponding estimate with no baseline adjustment.",
    "The intervals use 1,000 paired whole-mandal bootstrap draws. Predictions from 1,000-tree forests, cutoffs and bin scores remain fixed.",
    "A failed draw makes the corresponding interval unavailable. The intervals exclude prediction-learning uncertainty.")
  sections <- c(binary = "Lowest quartile probability from binary RSV (pp)",
                quartiles = "Lowest quartile probability from four-bin RSV (pp)",
                mean = "Mean binned annual consumption per person (2012 INR)")
  for (measure in names(sections)) {
    rows <- table[table$outcome == measure, ]
    fmt <- if (measure == "mean") "%.0f [%.0f, %.0f]" else "%.2f [%.2f, %.2f]"
    est <- sprintf(fmt, rows$estimate, rows$lower, rows$upper)
    diff <- sprintf(fmt, rows$change, rows$change_lower, rows$change_upper)
    header <- c(header, "", paste("##", sections[measure]), "",
      "| Baseline adjustment | Employment | Effect [90% CI] | Change [90% CI] |", "|---|---|---:|---:|",
      sprintf("| %s | %s | %s | %s |", labels[rows$adjustment], rows$employment, est,
        ifelse(rows$adjustment == "none", "—", diff)))
  }
  header <- c(header, "", "## Bootstrap stability with employment calibration", "",
    "Each entry gives the largest contribution of a single draw to the bootstrap variance.",
    "We divide the largest squared deviation from the bootstrap mean by the sum of squared deviations.",
    "Large shares indicate that the interval is sensitive to a few draws. All draws are retained.", "",
    "| Baseline adjustment | Binary Q1 | Four-bin Q1 | Mean consumption |", "|---|---:|---:|---:|")
  for (name in runs) {
    rows <- table[table$adjustment == name & table$employment == "With", ]
    shares <- rows$share_of_variance[match(names(sections), rows$outcome)]
    values <- ifelse(is.finite(shares), sprintf("%.1f%%", 100 * shares), "Unavailable")
    header <- c(header, paste0("| ", labels[[name]], " | ", paste(values, collapse = " | "), " |"))
  }
  writeLines(header, file.path(out, "comparison.md"))
  cat(paste(header, collapse = "\n"), "\n")
  table
})
