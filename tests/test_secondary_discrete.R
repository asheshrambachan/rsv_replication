# Synthetic tests only. Run from the repository root.
for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(f)
local({
  equal <- function(x, y) isTRUE(all.equal(x, y, tolerance = 1e-10, check.attributes = FALSE))
  fails <- function(expr, pattern) {
    e <- tryCatch(force(expr), error = identity)
    stopifnot(inherits(e, "error"), grepl(pattern, conditionMessage(e), fixed = TRUE))
  }

  # Known probability changes sum to zero. Deliberately contaminate each
  # instrument with secondary variation so calibration has work to do.
  for (k in c(2L, 3L, 5L, 7L)) {
    levels <- seq_len(k)^2 / 3 - 2
    y <- rep(levels, each = 2L)
    obs <- rep(TRUE, length(y))
    z <- rep(0:1, k)
    state <- fit_secondary_targets(y, z, obs, y_levels = levels)
    q <- apply_secondary_targets(state, y, obs, z)
    changes <- c(-.02 * (k - 1L), rep(.02, k - 1L))
    for (ref in levels) {
      other <- setdiff(levels, ref)
      O <- outer(y, other, "==") - as.numeric(y == ref)
      colnames(O) <- paste0("delta_o_Y", other)
      deltas <- data.frame(delta_e = rep(changes, each = 2L), O, check.names = FALSE)
      H0 <- O + q %*% matrix(seq_len(k * (k - 1L)), k)
      correction <- calibrate_secondary(q, q, H0)
      effect <- compute_secondary_effect(correction$H, deltas, obs, levels, ref)
      stopifnot(equal(correction$H, O), correction$balance < 1e-12,
                equal(as.numeric(effect$theta), changes[levels != ref]),
                equal(effect$tau, sum(levels * changes)),
                equal(effect$tau, effect$numerator / effect$denominator))
    }
  }
  fails(compute_secondary_effect(O * 0, deltas, obs, levels, ref), "rank deficient")
  cat("PASS: exact mean effect at every reference, 2, 3, 5 and 7 unevenly spaced levels.\n")

  # An exact finite-sample example. The two signals identify each (Y,Z)
  # cell, so balancing Z within Y removes the shift from 25% to 75%.
  # Treatment moves mass (-.2, .1, .1) on (0, 2, 7), giving a mean effect .9.
  local({
    values <- c(0, 2, 7)
    cells <- function(counts, share) {
      data.frame(y = rep(values, counts),
                 z = as.numeric(sequence(counts) <= rep(counts * share, counts)))
    }
    population <- rbind(cells(c(100, 60, 40), .25), cells(c(60, 80, 60), .75),
                        cells(c(100, 100, 100), .50))
    assignment <- rep(c(0, 1, NA_real_), c(200, 200, 300))
    obs <- is.na(assignment)
    signals <- cbind(signal = population$y, proxy = population$z)
    forest <- list(model = "rf", num.trees = 50L, min.node.size = 2L,
                   max.depth = 6L, verbose = FALSE)
    models <- setNames(rep(list(forest), 4L), c("Y", "D", "S_e", "S_o"))
    fit <- rsv_secondary(Y = ifelse(obs, population$y, NA_real_), D = assignment,
                         S_e = !obs, S_o = obs, R = signals,
                         secondary = ifelse(obs, population$z, NA_real_),
                         models = models, y_levels = values, seed = 42L)
    boot <- add_se(fit, clusters = rep(seq_len(nrow(population) / 2L), each = 2L),
                   B = 99L, seed = 31L, level = .95, progress = FALSE)
    for (stage in c("calibrated_unit", "calibrated_updated")) {
      point <- fit$results[fit$results$stage == stage, ]
      by_level <- boot$level_effects[boot$level_effects$stage == stage, ]
      inference <- boot$inference[boot$inference$stage == stage, ]
      rows <- boot$bootstrap$draws$stage == stage
      draws <- boot$bootstrap$level_draws[rows, , drop = FALSE]
      effects <- drop(draws %*% values)
      stopifnot(equal(by_level$y_level, values), equal(by_level$estimate, c(-.2, .1, .1)),
                equal(point$tau, .9), equal(point$tau, sum(values * by_level$estimate)),
                max(abs(crossprod(fit$q, fit$weights[[stage]]) / nrow(population))) < 1e-12,
                nrow(draws) == 99L, inference$failed_draws == 0L, all(is.finite(effects)),
                max(abs(rowSums(draws))) < 1e-12,
                equal(effects, boot$bootstrap$draws$tau[rows]),
                sd(effects) > 0, equal(inference$se, sd(effects)),
                equal(c(inference$ci_lower, inference$ci_upper),
                      .9 + c(-1, 1) * qnorm(.975) * sd(effects)))
    }
    cat("PASS: known effect 0.9 on levels 0, 2, 7, calibration balance and clustered 95% intervals.\n")
  })

  set.seed(109)
  n <- 960L
  x <- seq_len(n)
  S_o <- x %% 4L != 0L
  S_e <- x %% 4L != 1L
  clusters <- rep(seq_len(n / 8L), each = 8L)
  levels <- c(-2, 1 / 3, pi, 4.75, 9.25)
  ref <- levels[3]
  cls <- sample.int(length(levels), n, replace = TRUE)
  Y <- levels[cls]
  z <- rpois(n, 30 + 4 * cls)
  D <- rbinom(n, 1, plogis((cls - 3) / 4))
  R <- cbind(signal = cls + rnorm(n, sd = .35), employment = z + rnorm(n),
             noise1 = rnorm(n), noise2 = rnorm(n))
  Y[!S_o] <- z[!S_o] <- D[!S_e] <- NA_real_
  spec <- list(model = "rf", num.trees = 25L, min.node.size = 5L, max.depth = 6L, verbose = FALSE)
  models <- setNames(rep(list(spec), 4L), c("Y", "D", "S_e", "S_o"))
  args <- list(Y = Y, D = D, S_e = S_e, S_o = S_o, R = R, models = models,
               seed = 31L, y_levels = levels, yK = ref)
  employment <- list(secondary = z, secondary_basis = secondary_polynomial_basis(1))
  check_fit <- function(fit) {
    stopifnot(all(fit$results$status == "ok"), ncol(fit$q) == length(levels),
              all(fit$q[!S_o, ] == 0), all(is.na(fit$data$Y[!S_o])),
              all(is.na(fit$secondary[!S_o, ])), all(is.na(fit$data$D[!S_e])))
    O <- as.matrix(fit$deltas[paste0("delta_o_Y", setdiff(levels, ref))])
    for (stage in fit$results$stage) {
      h <- fit$weights[[stage]]
      stopifnot(identical(dim(h), c(n, length(levels) - 1L)))
      if (startsWith(stage, "calibrated_")) {
        stopifnot(max(abs(crossprod(fit$q, h) / n)) < 1e-12)
      }
      theta <- solve(crossprod(h, O), crossprod(h, fit$deltas$delta_e))
      row <- fit$results[fit$results$stage == stage, ]
      stopifnot(equal(as.numeric(theta), as.numeric(fit$effects[[stage]]$theta)),
                equal(row$tau, sum((setdiff(levels, ref) - ref) * theta)),
                equal(row$tau, row$numerator / row$denominator))
    }
    boot <- add_se(fit, clusters = clusters, B = 5L, seed = 77L, progress = FALSE)
    d <- boot$bootstrap$level_draws
    stopifnot(nrow(d) == nrow(boot$bootstrap$draws), ncol(d) == length(levels),
              max(abs(rowSums(d))) < 1e-12,
              equal(drop(d %*% levels), boot$bootstrap$draws$tau))
    for (s in fit$results$stage) {
      est <- boot$level_effects[boot$level_effects$stage == s, ]
      stopifnot(equal(est$y_level, levels),
                equal(est$se, apply(d[boot$bootstrap$draws$stage == s, ], 2L, sd)),
                equal(est$estimate, .secondary_level_matrix(fit)[s, ]),
                equal(est$ci_upper, est$estimate + qnorm((1 + boot$bootstrap$level) / 2) * est$se))
    }
    stopifnot(all(boot$inference$failed_draws == 0L), all(is.finite(boot$inference$se)),
              equal(boot$se, sd(boot$bootstrap$tau_draws)),
              nrow(confint(boot)) == nrow(fit$results))
    boot
  }

  full <- do.call(rsv_secondary, c(args, employment))
  boot <- check_fit(full)
  theta0 <- as.numeric(full$effects$calibrated_unit$theta)
  O <- as.matrix(full$deltas[paste0("delta_o_Y", setdiff(levels, ref))])
  residual2 <- (full$deltas$delta_e - rowSums(sweep(O, 2L, theta0, "*")))^2
  expected <- fit_variance_regression(R, residual2, spec, 36L, 1L)
  refreshed <- recalibrate_secondary(boot, sigma2.quantile = .1)
  stopifnot(equal(expected$raw, full$raw_sigma), is.null(refreshed$bootstrap),
            all(refreshed$results$status == "ok"), identical(refreshed$yK, ref),
            identical(refreshed$weights$calibrated_unit, full$weights$calibrated_unit))
  plain <- do.call(rsv, c(args, list(sigma2.method = "regression")))
  paired <- do.call(rsv_secondary, c(args, employment, list(compare_without = TRUE)))
  paired_boot <- check_fit(paired)
  stopifnot(equal(paired$weights$uncalibrated_updated, as.matrix(plain$weights)),
            equal(paired$results$tau[4], unname(plain$coefficients)),
            identical(paired$results[1:3, ], full$results),
            identical(paired_boot$bootstrap$tau_draws, boot$bootstrap$tau_draws))
  updated <- refresh_secondary_inference(paired_boot, level = .95)
  stopifnot(equal(updated$level_effects$ci_lower,
    updated$level_effects$estimate - qnorm(.975) * updated$level_effects$se),
    is.null(refreshed$level_effects))
  constant <- do.call(rsv_secondary, c(args, list(secondary = rep(0, n))))
  stopifnot(ncol(constant$q) == 0, equal(coef(constant), unname(plain$coefficients)),
            equal(constant$relevance, plain$relevance),
            equal(constant$weights$calibrated_updated, as.matrix(plain$weights)))
  cat("PASS: full-sample calibration, vector residual, bootstrap, floor update and ordinary RSV parity.\n")

  for (method in c("plugin", "regression")) {
    cv_args <- c(args, list(nfolds = 2L, clusters = clusters, sigma2.method = method))
    ordinary <- do.call(cv.rsv, cv_args)
    fit <- do.call(cv.rsv_secondary, c(cv_args, employment))
    boot <- check_fit(fit)
    reused <- do.call(cv.rsv_secondary, c(cv_args, employment, list(base_fit = ordinary)))
    constant <- do.call(cv.rsv_secondary,
      c(cv_args, list(secondary = rep(0, n), base_fit = ordinary)))
    stopifnot(identical(fit$results, reused$results), identical(fit$g, reused$g),
              equal(fit$results$tau[3], unname(ordinary$coefficients)),
              equal(coef(constant), unname(ordinary$coefficients)),
              equal(constant$weights$calibrated_weighted, as.matrix(ordinary$weights)))
    # Replay the first cluster draw, independently solving the K-1 equations.
    set.seed(78L)
    idx <- .draw_bootstrap_rows(.bootstrap_resampling_plan(n, clusters))
    draw <- .cv_secondary_evaluate(fit$data[idx, ], fit$secondary[idx, , drop = FALSE],
      fit$g[idx, ], fit$secondary_basis, fit$theta_init, .01, NULL,
      y_levels = levels, yK = ref)
    h <- draw$weights$calibrated_weighted
    O <- as.matrix(draw$deltas[paste0("delta_o_Y", setdiff(levels, ref))])
    theta <- solve(crossprod(h, O), crossprod(h, draw$deltas$delta_e))
    stopifnot(equal(boot$bootstrap$tau_draws[1], sum((setdiff(levels, ref) - ref) * theta)))
    cv_args$yK <- levels[1]
    fails(do.call(cv.rsv_secondary, c(cv_args, employment, list(base_fit = ordinary))), "base_fit")
  }
  cat("PASS: both CV variance methods, paired ordinary fits and clustered resampling.\n")

  bad <- args
  bad$yK <- 100
  fails(do.call(rsv_secondary, c(bad, employment)), "reference category")
  bad <- args
  bad$y_levels <- c(levels, 10)
  fails(do.call(cv.rsv_secondary, c(bad, employment)), "empty_group")
  # One sole observation in the last cell. Its held-out fold cannot learn
  # all categories, and a bootstrap draw omitting the cell must fail visibly.
  bad$Y[which(S_o)[1]] <- 10
  fails(do.call(cv.rsv_secondary, c(bad, employment)), "observational training data")
  omit <- which(!S_o | Y != levels[1])
  fails(.secondary_evaluate_predictions(full$data[omit, ], full$secondary[omit, , drop = FALSE],
    full$g[omit, ], full$secondary_basis, full$raw_sigma[omit], y_levels = levels, yK = ref),
    "empty_group")
  singular <- full
  singular$g[,] <- 0
  failed <- add_se(singular, B = 2L, progress = FALSE)
  stopifnot(all(is.na(failed$level_effects$se[failed$level_effects$stage != "uncalibrated_unit"])))
  stopifnot(identical(failed$inference$failed_draws, c(0L, 2L, 2L)),
            all(is.na(failed$inference$se[2:3])))
  cat("PASS: invalid supports and singular calibration draws are flagged.\n")

  # Quartiles are assigned before the imagery match and employment filtering.
  waves <- c("Experimental: Treated (2010)", "Experimental: Untreated (2011)",
             "Experimental: Untreated (2012)", "Observational (N/A)")
  fixture <- data.frame(shrid2 = x, wave = rep(waves, each = n / 4L), clusters = clusters,
    Ycons_raw = 10000 + cls * 1500 + x / 7, ec13_emp_all = round(R[, "employment"]),
    luminosity_1 = R[, "signal"], satellite_1 = R[, "employment"])
  fixture$D <- as.numeric(fixture$wave == waves[1])
  observed <- fixture$wave %in% waves[c(2, 4)]
  fixture$ec13_emp_all[!observed] <- NA

  # Extra low-consumption villages in the base sample shift the fixed cutoffs.
  reference <- c(fixture$Ycons_raw, 1:100)
  fixture$Ycons_quartile <- cut(fixture$Ycons_raw, quantile(reference, 0:4 / 4),
                               include.lowest = TRUE, labels = FALSE)
  fixture$Ycons <- as.integer(fixture$Ycons_raw <= quantile(reference, .25))
  excluded <- which(observed)[1L]
  fixture$ec13_emp_all[excluded] <- NA
  keep <- x != excluded
  obs <- observed & keep
  treated <- fixture$D == 1 & keep
  control <- fixture$wave %in% waves[2:3] & keep
  input <- tempfile(fileext = ".csv")
  out <- tempfile("discrete-plots-")
  on.exit(unlink(c(input, out), recursive = TRUE), add = TRUE)
  write.csv(fixture, input, row.names = FALSE)
  old <- options(rsv.secondary.consumption.settings = list(input_csv = input,
    output_dir = out, num.trees = 20L, B = 3L, num.threads = 1L))
  on.exit(options(old), add = TRUE)
  invisible(capture.output(source("tests/secondary_discrete_consumption_experiment.R", local = TRUE)))
  four <- discrete_consumption_experiment
  means <- as.numeric(tapply(fixture$Ycons_raw[obs], fixture$Ycons_quartile[obs], mean))
  benchmark <- tabulate(fixture$Ycons_quartile[treated], 4L) / sum(treated) -
    tabulate(fixture$Ycons_quartile[control], 4L) / sum(control)
  q1_benchmark <- mean(fixture$Ycons[treated]) - mean(fixture$Ycons[control])
  stopifnot(identical(four$bins$n_obs, tabulate(fixture$Ycons_quartile[obs], 4L)),
            diff(range(four$bins$n_obs)) > 1L,
            equal(four$bins$consumption_mean, means),
            equal(four$fit$data$Y[observed[keep]], means[fixture$Ycons_quartile[obs]]),
            all(is.na(four$fit$data$Y[!observed[keep]])),
            is.na(four$fit$benchmark$estimate),
            equal(benchmark[1L], q1_benchmark),
            equal(four$by_bin$estimate[four$by_bin$stage == "benchmark"], benchmark * 100),
            equal(four$aggregate$estimate[1], sum(benchmark * means)),
            equal(four$aggregate$se[1], sd(drop(four$benchmark_draws %*% means))))
  stopifnot(nrow(four$aggregate) == 3L, nrow(four$by_bin) == 12L,
            nrow(four$fit$data) == sum(keep), ncol(four$fit$q) == 4L,
            ncol(four$fit$weights$calibrated_updated) == 3L,
            identical(names(four$fit$secondary), "ec13_emp_all"),
            all(four$summary$status == "ok"), all(four$summary$failed_draws == 0L),
            all(file.exists(file.path(out, "4_bins", c("aggregate.csv", "by_bin.csv", "bins.csv",
              "mean_consumption.pdf", "consumption_bins.pdf", "q1_comparison.pdf",
              "q1_comparison.csv", "q1_comparison.md")))))
  # Compare the binary mean with the first quartile probability on paired draws.
  binary <- four$binary_fit
  comparison <- four$q1_comparison
  stopifnot(identical(binary$data$D, four$fit$data$D),
            identical(binary$secondary, four$fit$secondary),
            all(is.na(binary$data$Y[!observed[keep]])),
            equal(binary$data$Y[observed[keep]], fixture$Ycons[obs]),
            ncol(binary$q) == 2L, nrow(comparison) == 7L,
            all(comparison$unit == "percentage points"),
            equal(comparison$estimate[comparison$stage == "benchmark"], 100 * q1_benchmark),
            inherits(four$plots$q1_comparison, "ggplot"))
  for (s in c("uncalibrated_updated", "calibrated_updated")) {
    rows <- comparison[comparison$stage == s, ]
    bin_tau <- binary$results$tau[binary$results$stage == s]
    q1 <- four$by_bin[four$by_bin$stage == s & four$by_bin$bin == 1L, ]
    paired <- four$fit$bootstrap$level_draws[four$fit$bootstrap$draws$stage == s, 1L] -
      binary$bootstrap$draws$tau[binary$bootstrap$draws$stage == s]
    diff <- rows[rows$model == "Four bins minus binary", ]
    stopifnot(equal(rows$estimate[rows$model == "Binary"], 100 * bin_tau),
              equal(rows$se[rows$model == "Binary"], 100 * binary$inference$se[binary$inference$stage == s]),
              equal(rows$estimate[rows$model == "Four bins"], q1$estimate),
              equal(rows$se[rows$model == "Four bins"], q1$se),
              equal(diff$estimate, q1$estimate - 100 * bin_tau),
              equal(diff$se, 100 * sd(paired)),
              equal(diff$ci_lower, diff$estimate - qnorm(.95) * diff$se))
  }
  cat("PASS: binary and four-bin Q1 effects with and without employment, paired differences and exports.\n")
  # A shuffled key must leave the common sample, masking and Q1 scores intact.
  # Let the two arms have deliberately different district composition.
  district <- ifelse(x %% 10 < ifelse(treated, 7, 4), "A", "B")
  lookup <- data.frame(shrid2 = rev(x), district = rev(district))
  settings <- getOption("rsv.secondary.consumption.settings")
  settings$covariates <- lookup
  settings["output_dir"] <- list(NULL)
  options(rsv.secondary.consumption.settings = settings)
  invisible(capture.output(source("tests/secondary_discrete_consumption_experiment.R", local = TRUE)))
  adjusted <- discrete_consumption_experiment
  expected <- sum(vapply(c("A", "B"), function(name) {
    arm <- district == name
    mean(arm[treated | control]) *
      (mean(fixture$Ycons[arm & treated]) - mean(fixture$Ycons[arm & control]))
  }, numeric(1)))
  stopifnot(identical(as.character(adjusted$fit$X$district), district[keep]),
            identical(adjusted$bins, four$bins), identical(adjusted$fit$data$Y, four$fit$data$Y),
            identical(adjusted$fit$bootstrap$clusters, four$fit$bootstrap$clusters),
            equal(adjusted$q1_comparison$estimate[1], 100 * expected))
  cat("PASS: keyed X, same villages and scores, experimental stratum benchmark.\n")
  fixture$Ycons[excluded] <- 1L - fixture$Ycons[excluded]
  write.csv(fixture, input, row.names = FALSE)
  fails(source("tests/secondary_discrete_consumption_experiment.R", local = TRUE),
        "Q1 does not match binary Ycons")
  cat("PASS: fixed quartiles, original binary Q1, observational scores and benchmark.\n")
})
