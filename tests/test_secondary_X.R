# Synthetic checks for discrete covariate adjustment, no Smartcards inputs.
for (f in list.files("R", pattern = "[.]R$", full.names = TRUE)) source(f)
local({
  equal <- function(a, b) isTRUE(all.equal(a, b, tolerance = 1e-9, check.attributes = FALSE))
  fails <- function(expr, pattern) {
    error <- tryCatch(force(expr), error = identity)
    stopifnot(inherits(error, "error"), grepl(pattern, conditionMessage(error)))
  }
  # Overlap counts once. Match both keys despite the reversed estimate order.
  sample_df <- data.frame(District = c("A","A","A","B","B"), Year = c(1,1,2,1,1),
                          S_e = c(1,0,1,1,1), S_o = c(1,1,0,0,0))
  strata <- data.frame(District = c("B","A","A"), Year = c(1,2,1), theta_Y1 = c(.3,.2,.1))
  check <- .aggregate_experimental_theta(sample_df, strata, c(1,100,2,1,3))
  stopifnot(equal(check$shares, c(4,2,1) / 7), equal(check$theta_ate$theta_Y1, 1.7 / 7),
            equal(compute_theta_ate(sample_df, strata)$theta_Y1, .225))
  fails(compute_theta_ate(sample_df, strata, c(1,1,0,1,1)), "positive experimental mass")
  # Opposite effects in A and B. B has twice as many experimental records,
  # while the observational samples have the same size and different Z means.
  values <- c(0, 2, 7)
  cells <- function(district, d, sizes, fraction) {
    data.frame(District = district, d = d, y = rep(values, sizes),
      z = as.numeric(sequence(sizes) <= rep(sizes * fraction, sizes)))
  }
  low <- c(100, 60, 40)
  high <- c(60, 80, 60)
  obs <- rep(100, 3)
  p <- rbind(cells("A", 0, low, .25), cells("A", 1, high, .75), cells("A", NA, obs, .4),
             cells("B", 0, high * 2, .25), cells("B", 1, low * 2, .75), cells("B", NA, obs, .6))
  X <- p["District"]
  so <- is.na(p$d)
  n <- nrow(p)
  clusters <- rep(seq_len(n / 2), each = 2)
  spec <- list(model = "rf", num.trees = 40L, min.node.size = 2L, max.depth = 6L, verbose = FALSE)
  models <- setNames(rep(list(spec), 4L), c("Y", "D", "S_e", "S_o"))
  for (binary in c(TRUE, FALSE)) {
    y <- if (binary) as.numeric(p$y == 7) else p$y
    levels <- if (binary) 0:1 else values
    effects <- c(1, -1) * if (binary) .1 else .9
    args <- list(Y = ifelse(so, y, NA_real_), D = p$d, S_e = !so, S_o = so,
      R = cbind(signal = y, proxy = p$z), X = X, y_levels = levels, models = models, seed = 42L)
    fit <- do.call(rsv_secondary, c(args, list(secondary = p$z, compare_without = TRUE)))
    stopifnot(all(fit$results$status == "ok"), all(is.na(fit$secondary[!so, ])),
              equal(coef(fit), sum(effects * c(1, 2) / 3)))
    for (stage in c("calibrated_unit", "calibrated_updated")) {
      parts <- fit$effects[[stage]]$by_x
      stopifnot(equal(parts$weight, c(1, 2) / 3), equal(parts$tau, effects))
      for (district in c("A", "B")) {
        rows <- which(p$District == district)
        q <- fit$q[rows, , drop = FALSE]
        h <- as.matrix(fit$weights[[stage]])[rows, , drop = FALSE]
        stopifnot(max(abs(colMeans(q))) < 1e-12, max(abs(crossprod(q, h) / length(rows))) < 1e-12)
      }
    }
    stopifnot(!equal(coef(fit), sum(effects * c(700, 1100) / n)),
              equal(coef(recalibrate_secondary(fit)), coef(fit)))
    # Signals identify each (X,Y,Z) cell. After calibration even the draws
    # reproduce direct, unmasked experimental contrasts with draw-specific weights.
    boot <- add_se(fit, clusters = clusters, B = 12L, level = .9, by_level = TRUE, progress = FALSE)
    sample_rows <- .secondary_cluster_sampler(boot$bootstrap$clusters, boot$bootstrap$strata)
    truth <- vapply(1:12, function(b) {
      rows <- sample_rows(42L + b)
      rows <- rows[!so[rows]]
      sum(vapply(split(rows, p$District[rows]), function(i) {
        diff(tapply(y[i], p$d[i], mean)) * length(i) / length(rows)
      }, numeric(1)))
    }, numeric(1))
    draws <- boot$bootstrap$level_draws[boot$bootstrap$draws$stage == "calibrated_updated", , drop = FALSE]
    stopifnot(equal(boot$bootstrap$tau_draws, truth), equal(boot$se, sd(truth)),
              equal(drop(draws %*% levels), truth), max(abs(rowSums(draws))) < 1e-12,
              all(boot$inference$failed_draws == 0))
    # A signal depending on Y alone makes the ordinary RSV contrast exact.
    clean <- args
    clean$R <- cbind(signal = y, signal2 = y^2)
    plain <- do.call(rsv, c(clean, list(sigma2.method = "regression")))
    constant <- do.call(rsv_secondary, c(clean, list(secondary = numeric(n))))
    stopifnot(ncol(constant$q) == 0L, equal(coef(constant), unname(plain$coefficients)),
      equal(unname(plain$coefficients), sum(effects * c(1, 2) / 3)))
    ordinary_boot <- add_se(plain, clusters = clusters, B = 12L, seed = 42L)
    stopifnot(equal(ordinary_boot$bootstrap$tau_draws, truth))
    # A cluster contains identical proportions of each (Y,D,Z) cell within
    # its district, even though the two districts have opposite effects.
    cv_cal <- do.call(cv.rsv_secondary, c(args, list(secondary = p$z, nfolds = 2L,
      clusters = rep(1:5, n / 5) + 5 * (p$District == "B"))))
    stopifnot(ncol(cv_cal$q) > 0L, equal(coef(cv_cal), sum(effects * c(1, 2) / 3)),
              equal(cv_cal$effects$calibrated_weighted$by_x$tau, effects))
    # Each cluster replicates its district's outcome distribution. Resampling
    # changes the experimental shares while holding conditional effects fixed.
    balanced_clusters <- rep(1:20, n / 20) + 20 * (p$District == "B")
    balanced <- c(clean, list(nfolds = 2L, clusters = balanced_clusters))
    cv <- do.call(cv.rsv, balanced)
    cv_zero <- do.call(cv.rsv_secondary, c(balanced, list(secondary = numeric(n), base_fit = cv)))
    stopifnot(equal(unname(cv$coefficients), sum(effects * c(1, 2) / 3)),
              equal(coef(cv_zero), unname(cv$coefficients)),
              equal(add_se(cv, method = "influence")$influence$tau_bar, unname(cv$coefficients)))
    if (!binary) for (method in c("score_bootstrap", "bootstrap")) {
      plan <- .bootstrap_resampling_plan(n, balanced_clusters, NULL,
        if (method == "bootstrap") cv$fold_ids else NULL)
      expected <- vapply(1:4, function(b) {
        set.seed(42L + b)
        rows <- .draw_bootstrap_rows(plan)
        mean(ifelse(p$District[rows[!so[rows]]] == "A", .9, -.9))
      }, numeric(1))
      draws <- add_se(cv, method = method, clusters = balanced_clusters, B = 4L, seed = 42L)
      stopifnot(sd(expected) > 0, equal(draws$bootstrap$tau_draws, expected))
      if (method == "score_bootstrap") {
        stopifnot(equal(add_se(cv_zero, B = 4L)$bootstrap$tau_draws, expected))
      }
    }
  }
  cat("PASS: known conditional and marginal effects, paired cluster draws and ordinary RSV parity.\n")
  # Cross-fitting uses training-only centers for prediction, regardless of
  # whether the primary variance is estimated analytically or via regression.
  for (method in c("plugin", "regression")) {
    cv_args <- c(args, list(nfolds = 2L, clusters = clusters, sigma2.method = method))
    ordinary <- do.call(cv.rsv, cv_args)
    fit <- do.call(cv.rsv_secondary, c(cv_args, list(secondary = p$z, base_fit = ordinary)))
    cv_zero <- do.call(cv.rsv_secondary, c(cv_args, list(secondary = numeric(n), base_fit = ordinary)))
    parts <- fit$effects$uncalibrated_weighted$by_x
    stopifnot(all(fit$results$status == "ok"), equal(fit$results$tau[3], unname(ordinary$coefficients)),
              equal(coef(cv_zero), unname(ordinary$coefficients)),
              equal(unname(ordinary$coefficients), sum(parts$tau * c(1,2) / 3)),
              equal(ordinary$relevance, sum(parts$denominator * c(1,2) / 3)),
              max(fit$effects$calibrated_weighted$by_x$balance) < 1e-12)
    for (k in 1:2) {
      state <- fit$training_states[[k]]
      for (group in state$groups) {
        keep <- so & fit$fold_ids != k & p$District == state$strata$District[group$stratum] & y == group$Y
        stopifnot(equal(unname(group$mean), mean(p$z[keep])))
      }
    }
    boot <- add_se(fit, B = 4L)
    score <- add_se(ordinary, method = "score_bootstrap", B = 4L, clusters = clusters, seed = 42L)
    zero_boot <- add_se(cv_zero, B = 4L)
    stopifnot(equal(score$bootstrap$tau_draws, zero_boot$bootstrap$tau_draws),
              equal(score$bootstrap$tau_draws, boot$bootstrap$draws$tau[
                boot$bootstrap$draws$stage == "uncalibrated_weighted"]))
    stopifnot(all(boot$inference$failed_draws == 0), all(is.finite(boot$se)),
      equal(drop(boot$bootstrap$level_draws %*% levels), boot$bootstrap$draws$tau))
  }
  cat("PASS: conditional cross-fitting and both variance methods.\n")
  bad <- args
  bad$D[!so & p$District == "B"] <- 1
  fails(do.call(rsv_secondary, c(bad, list(secondary = p$z))), "experimental D=0")
  fails(fit_secondary_targets(y, p$z, so, X = c(NA, rep(0, n - 1)), y_levels = levels), "nonmissing")
  fails(apply_secondary_targets(fit$state, y, so, p$z, X = data.frame(District = rep("C", n))), "Unseen")
  y0 <- y
  y0[p$District == "B" & y0 == 7] <- 0
  fails(fit_secondary_targets(y0, p$z, so, X = X, y_levels = levels), "empty_group")
  cat("PASS: malformed or unsupported strata rejected.\n")

  # Four joint categories for two secondary variables, with two X columns.
  # A lost joint category must only invalidate the calibrated part of a draw.
  args$X$Zone <- (seq_len(n) %% 2L)
  z <- data.frame(z = p$z, other = as.integer(seq_len(n) %% 4L < 2L))
  args$R <- cbind(args$R, other = z$other)
  both <- do.call(rsv_secondary, c(args, list(secondary = z, compare_without = TRUE,
    secondary_basis = secondary_joint_basis())))
  stopifnot(nrow(both$state$strata) == 4, ncol(both$q) == 9,
            all(both$results$status == "ok"))
  rows <- which(!(so & p$District == "A" & args$X$Zone == 0 & y == 7 & z$z == 1 & z$other == 1))
  partial <- .secondary_evaluate_predictions(both$data[rows, ], both$secondary[rows, ],
    both$g[rows, ], both$secondary_basis, both$raw_sigma[rows],
    raw_without = both$raw_without[rows], y_levels = levels, X_cols = both$X_cols,
    reference_state = both$state)
  stopifnot(all(partial$results$status[c(1,4)] == "ok"),
            all(grepl("changed", partial$results$status[c(2,3)])))
  cat("PASS: multi-column X, joint balance targets and isolated loss of secondary support.\n")
})
