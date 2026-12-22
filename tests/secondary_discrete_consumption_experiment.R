# From the project root, run source("tests/secondary_discrete_consumption_experiment.R").
# Four bins use the same pre-imagery quartiles as binary Ycons. Other bin
# counts use observational quantiles. Bin scores always use observed records.
# Optional overrides before sourcing, e.g.
# options(rsv.secondary.consumption.settings = list(num.trees = 50L, B = 20L))
# The four-bin run also fits binary Ycons on the same villages and compares
# effects on Q1 membership. Set output_dir = NULL for an in-memory run.
# Optional covariates is a data frame keyed by shrid2. The remaining columns
# define discrete strata. Average within-stratum effects over experimental villages.
discrete_consumption_experiment <- local({
  for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(f, local = TRUE)
  cfg <- utils::modifyList(list(bins = 4L, num.trees = 1000L, B = 1000L,
    num.threads = 4L, level = .90, seed = 42L, input_csv = "data/clean/smartcards/data.csv",
    output_dir = "figures/smartcards/discrete_consumption"),
    getOption("rsv.secondary.consumption.settings", list()))
  k <- cfg$bins
  if (!is.numeric(k) || length(k) != 1L || !is.finite(k) || k < 2 || k != floor(k)) {
    stop("bins must be an integer of at least two.")
  }
  header <- names(data.table::fread(cfg$input_csv, nrows = 0L))
  imagery <- grep("^(luminosity_|satellite_)", header, value = TRUE)
  fields <- c("shrid2", "wave", "clusters", "D", "Ycons_raw", "ec13_emp_all")
  if (k == 4L) {
    if (!all(c("Ycons", "Ycons_quartile") %in% header)) {
      stop("Missing Ycons or Ycons_quartile. Refresh the cleaned data with 01_study_data.R and 03_merge_and_pca.R.")
    }
    fields <- c(fields, "Ycons", "Ycons_quartile")
  }
  if (!length(imagery) || !all(fields %in% header)) stop("Missing study or imagery columns.")
  df <- as.data.frame(data.table::fread(cfg$input_csv, select = c(fields, imagery)))
  waves <- c("Experimental: Treated (2010)", "Experimental: Untreated (2011)",
             "Experimental: Untreated (2012)", "Observational (N/A)")
  stopifnot(all(df$wave %in% waves), !anyNA(df$shrid2), !anyDuplicated(df$shrid2),
            !anyNA(df$clusters), is.numeric(df$Ycons_raw), is.numeric(df$ec13_emp_all))
  if (k == 4L) {
    q <- df$Ycons_quartile
    if (any(!is.na(q) & !q %in% 1:4) || any(is.na(q) != is.na(df$Ycons_raw)) ||
        any(is.na(q) != is.na(df$Ycons)) || any((q == 1L) != df$Ycons, na.rm = TRUE)) {
      stop("Invalid consumption quartiles or Q1 does not match binary Ycons.")
    }
  }

  # Restrict by measurements only for observational villages (including overlap).
  excluded <- df$wave %in% waves[c(2, 4)] &
    (!is.finite(df$Ycons_raw) | df$Ycons_raw < 0 |
     !is.finite(df$ec13_emp_all) | df$ec13_emp_all < 0)
  df <- df[!excluded, , drop = FALSE]
  X <- NULL
  if (!is.null(cfg$covariates)) {
    lookup <- as.data.frame(cfg$covariates)
    if (!"shrid2" %in% names(lookup) || anyNA(lookup$shrid2) || anyDuplicated(lookup$shrid2)) {
      stop("Covariates require a unique, nonmissing shrid2 key.")
    }
    idx <- match(df$shrid2, lookup$shrid2)
    if (anyNA(idx)) stop("Missing covariate keys. The common sample cannot change.")
    X <- .secondary_X(lookup[idx, setdiff(names(lookup), "shrid2"), drop = FALSE], nrow(df))
    cat("Conditioning on", names(X), "with experimental stratum weights.\n")
    if (identical(cfg$output_dir, "figures/smartcards/discrete_consumption")) {
      cfg$output_dir <- file.path(cfg$output_dir, paste(names(X), collapse = "_"))
    }
  }
  S_e <- df$wave %in% waves[1:3]
  S_o <- df$wave %in% waves[c(2, 4)]
  consumption <- df$Ycons_raw[S_o]
  if (k == 4L) {
    bin <- df$Ycons_quartile[S_o]
    cat("Fixed base-sample quartiles. Q1 matches Ycons for every village.\n")
  } else {
    if (k > length(unique(consumption))) stop("Too few distinct observed values for these bins.")
    breaks <- quantile(consumption, seq(0, 1, length.out = k + 1L), names = FALSE)
    if (anyDuplicated(breaks)) stop("Ties collapse quantile cutoffs. Use fewer bins.")
    bin <- cut(consumption, breaks, include.lowest = TRUE, labels = FALSE)
  }
  counts <- tabulate(bin, nbins = k)
  if (any(!counts)) stop("Empty observational consumption bin. Use fewer bins.")
  if (k != 4L && diff(range(counts)) > 1L) warning("Ties make quantile bins unequal. Equal values stay together.")
  # Score each bin by its observational mean, keeping consumption units.
  scores <- as.numeric(tapply(consumption, bin, mean))
  bins <- data.frame(bin = seq_len(k), n_obs = counts, consumption_mean = scores)
  if (k == 4L) {
    # Observed ranges can differ from the original cutoffs after filtering.
    bins$observed_min <- as.numeric(tapply(consumption, bin, min))
    bins$observed_max <- as.numeric(tapply(consumption, bin, max))
  } else {
    bins$lower <- head(breaks, -1L)
    bins$upper <- tail(breaks, -1L)
  }
  cat("Observational consumption by bin\n")
  print(bins, row.names = FALSE)
  cat("Excluded observational villages:", sum(excluded), " retained:", nrow(df),
      " observational:", sum(S_o), " experimental:", sum(S_e), " overlap:", sum(S_o & S_e),
      "\nImagery columns:", length(imagery), " trees:", cfg$num.trees, " draws:", cfg$B, "\n")
  rf <- list(model = "rf", num.trees = cfg$num.trees, min.node.size = 20L,
             max.depth = 10L, verbose = FALSE)
  models <- setNames(rep(list(rf), 4L), c("Y", "D", "S_e", "S_o"))
  # Same linear employment basis as the empirical employment specification.
  employment_basis <- function(x) x$ec13_emp_all / 1000
  environment(employment_basis) <- baseenv()
  R <- as.matrix(df[imagery])
  # Share the sample, masking, RF settings and mandal draws across both fits.
  # Each outcome encoding learns its own predictions and variance weights.
  fit_outcome <- function(observed_y, levels, tag) {
    Y <- rep(NA_real_, nrow(df))
    Y[S_o] <- observed_y
    model <- rsv_secondary(Y, df$D, S_e, S_o, R,
      secondary = df["ec13_emp_all"], secondary_basis = employment_basis,
      models = models, y_levels = levels, seed = cfg$seed, num.threads = cfg$num.threads,
      compare_without = TRUE, X = X)
    if (!is.null(cfg$checkpoint_dir)) {
      dir.create(cfg$checkpoint_dir, recursive = TRUE, showWarnings = FALSE)
      path <- file.path(cfg$checkpoint_dir, paste0(tag, ".Rds"))
      saveRDS(model, path)
      cat("Saved point estimates to", path, "\n")
    }
    model <- add_se(model, B = cfg$B, clusters = df$clusters, strata = NULL,
                    level = cfg$level, seed = cfg$seed, by_level = TRUE)
    if (!is.null(cfg$checkpoint_dir)) saveRDS(model, path)
    model
  }
  binary_fit <- if (k == 4L) {
    cat("Fitting binary Ycons (1 = lowest quartile)\n")
    fit_outcome(df$Ycons[S_o], c(0, 1), "binary")
  }
  cat("Fitting discrete consumption with", k, "bins\n")
  fit <- fit_outcome(scores[bin], scores, paste0(k, "_bins"))
  print(fit$results, row.names = FALSE)
  summary <- cbind(fit$results[c("stage", "tau", "status")],
                   fit$inference[c("se", "ci_lower", "ci_upper", "failed_draws")])
  cat("Estimated change in mean binned consumption, in source units.\n",
      100 * cfg$level, "% normal CIs from whole-mandal score draws.",
      "Bin cutoffs, scores and fitted predictions held fixed.\n")
  print(summary, row.names = FALSE)

  # Only the benchmark uses experimental-only outcomes for estimation.
  # Apply the same categories, scores and stratum weights as RSV.
  if (any(!is.finite(df$Ycons_raw[S_e]) | df$Ycons_raw[S_e] < 0)) {
    stop("The experimental benchmark requires valid consumption for each retained experimental village.")
  }
  experimental_bin <- rep(NA_integer_, nrow(df))
  experimental_bin[S_e] <- if (k == 4L) df$Ycons_quartile[S_e] else
    cut(df$Ycons_raw[S_e], c(-Inf, breaks[2:k], Inf), labels = FALSE)
  stratum <- if (!is.null(X)) .secondary_x_index(X, fit$state$strata)
  arm_difference <- function(i) {
    shares <- function(arm) {
      arm_bins <- experimental_bin[i[df$D[i] == arm]]
      if (!length(arm_bins)) return(rep(NA_real_, k))
      tabulate(arm_bins, nbins = k) / length(arm_bins)
    }
    shares(1) - shares(0)
  }
  difference <- function(rows) {
    i <- rows[S_e[rows]]
    if (is.null(X)) return(arm_difference(i))
    cells <- split(i, factor(stratum[i], levels = seq_len(nrow(fit$state$strata))))
    drop(vapply(cells, arm_difference, numeric(k)) %*% (lengths(cells) / length(i)))
  }
  point <- difference(seq_len(nrow(df)))
  sample_rows <- .secondary_cluster_sampler(fit$bootstrap$clusters, fit$bootstrap$strata)
  bench_draws <- t(vapply(seq_len(cfg$B), function(b) {
    difference(sample_rows(cfg$seed + b))
  }, numeric(k)))
  # Aggregate each draw first to retain the covariance between categories.
  aggregate_draws <- drop(bench_draws %*% scores)
  z <- qnorm((1 + cfg$level) / 2)
  benchmark <- function(estimate, se) {
    data.frame(stage = "benchmark", estimate = estimate, se = se,
      ci_lower = estimate - z * se, ci_upper = estimate + z * se,
      failed_draws = sum(!is.finite(aggregate_draws)))
  }
  stages <- c("uncalibrated_updated", "calibrated_updated")
  agg <- summary[match(stages, summary$stage), c("stage", "tau", "se", "ci_lower", "ci_upper", "failed_draws")]
  names(agg)[2L] <- "estimate"
  aggregate <- rbind(benchmark(sum(scores * point), sd(aggregate_draws)), agg)
  by_bin <- fit$level_effects[fit$level_effects$stage %in% stages, ]
  by_bin$bin <- match(by_bin$y_level, scores)
  by_bin$y_level <- NULL
  by_bin <- rbind(cbind(benchmark(point, apply(bench_draws, 2L, sd)), bin = seq_len(k)), by_bin)
  by_bin$consumption_mean <- scores[by_bin$bin]
  for (s in aggregate$stage) {
    p <- by_bin[by_bin$stage == s, ]
    if (all(is.finite(p$estimate))) {
      stopifnot(abs(sum(p$estimate)) < 1e-8,
        isTRUE(all.equal(sum(p$estimate * p$consumption_mean),
                         aggregate$estimate[aggregate$stage == s], tolerance = 1e-7)))
    }
  }
  columns <- c("estimate", "se", "ci_lower", "ci_upper")
  by_bin[columns] <- 100 * by_bin[columns]
  aggregate$unit <- "2012 INR per person per year"
  by_bin$unit <- "percentage points"
  aggregate$ci_level <- by_bin$ci_level <- cfg$level
  cat("\nExperimental benchmark and variance-weighted RSV\n")
  print(aggregate, row.names = FALSE)
  print(by_bin, row.names = FALSE)

  # The comparable estimand is the effect on Pr(Q1). Q1 is level 1 of
  # binary Ycons (second column) and the lowest of the four scores.
  q1_comparison <- NULL
  if (k == 4L) {
    stopifnot(identical(binary_fit$bootstrap$clusters, fit$bootstrap$clusters),
              identical(binary_fit$bootstrap$strata, fit$bootstrap$strata),
              identical(binary_fit$bootstrap$seed, fit$bootstrap$seed),
              identical(binary_fit$bootstrap$draws[c("stage", "draw")],
                        fit$bootstrap$draws[c("stage", "draw")]))
    q1 <- function(model, value) {
      effects <- model$level_effects
      effects <- effects[effects$y_level == value, ]
      draws <- model$bootstrap$level_draws[, match(value, model$y_levels)]
      list(estimate = effects$estimate[match(stages, effects$stage)],
           draws = vapply(stages, function(s) draws[model$bootstrap$draws$stage == s],
                          numeric(cfg$B)))
    }
    binary <- q1(binary_fit, 1)
    discrete <- q1(fit, scores[1L])
    # Difference intervals use draw-by-draw subtraction to retain covariance.
    estimates <- 100 * c(point[1L], binary$estimate, discrete$estimate,
                         discrete$estimate - binary$estimate)
    draws <- 100 * cbind(bench_draws[, 1L], binary$draws, discrete$draws,
                        discrete$draws - binary$draws)
    failed <- colSums(!is.finite(draws))
    se <- apply(draws, 2L, sd)
    se[failed > 0L | !is.finite(estimates)] <- NA_real_
    q1_comparison <- data.frame(
      model = c("Benchmark", rep(c("Binary", "Four bins", "Four bins minus binary"), each = 2L)),
      stage = c("benchmark", rep(stages, 3L)),
      employment = c(NA, rep(c("Without", "With"), 3L)),
      estimate = estimates, se = se, ci_lower = estimates - z * se, ci_upper = estimates + z * se,
      failed_draws = failed, unit = "percentage points", ci_level = cfg$level, row.names = NULL)
  }
  source("code/smartcards/05_figures/11_discrete_consumption.R", local = TRUE)
  plots <- discrete_consumption_figures(aggregate, by_bin, bins, cfg, q1_comparison)
  list(bins = bins, summary = summary, fit = fit, settings = cfg,
       aggregate = aggregate, by_bin = by_bin, plots = plots,
       binary_fit = binary_fit, q1_comparison = q1_comparison,
       benchmark_draws = bench_draws)
})
