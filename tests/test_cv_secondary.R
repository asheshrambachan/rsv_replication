# Synthetic package checks; no real data or production outputs are written.
for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(f)
local({
  set.seed(124)
  n <- 600L
  R <- matrix(rnorm(n * 4L), n, 4L, dimnames = list(NULL, paste0("r", 1:4)))
  S_e <- rep(c(1L, 0L), each = n / 2L); S_o <- 1L - S_e
  Y <- rbinom(n, 1, plogis(R[, 1])); secondary <- rbinom(n, 1, plogis(R[, 2] + .4 * Y))
  D <- rbinom(n, 1, .5)
  Y[!S_o] <- secondary[!S_o] <- NA; D[!S_e] <- NA
  rf <- list(model = "rf", num.trees = 25L, min.node.size = 8L, max.depth = 5L, verbose = FALSE)
  models <- setNames(rep(list(rf), 4L), c("Y", "D", "S_e", "S_o"))
  fit <- cv.rsv_secondary(Y, D, S_e, S_o, R, secondary, models, nfolds = 2L, seed = 42L)
  ordinary <- cv.rsv(Y, D, S_e, S_o, R, models = models,
    y_levels = c(0, 1), yK = 0, nfolds = 2L, seed = 42L)
  stopifnot(identical(fit$pooled_predictions, ordinary$pooled_predictions),
    identical(fit$fold_ids, ordinary$fold_ids),
    isTRUE(all.equal(fit$results$tau[3], unname(ordinary$coefficients), tolerance = 1e-12)),
    isTRUE(all.equal(fit$weights$uncalibrated_weighted, ordinary$weights$H_Y1, tolerance = 1e-12)),
    all(fit$results$status == "ok"), max(fit$results$balance[c(2, 4)]) < 1e-12,
    all(is.na(fit$data$Y[!S_o])), all(is.na(fit$secondary[!S_o, ])),
    all(is.na(fit$data$D[!S_e])), all(fit$q[!S_o, ] == 0))
  reused <- cv.rsv_secondary(Y, D, S_e, S_o, R, secondary, models,
    nfolds = 2L, seed = 42L, base_fit = ordinary)
  stopifnot(identical(reused$results, fit$results), identical(reused$g, fit$g),
    identical(reused$fold_ids, fit$fold_ids))
  misaligned <- R
  misaligned[1, 1] <- misaligned[1, 1] + 1
  stopifnot(inherits(tryCatch(cv.rsv_secondary(Y, D, S_e, S_o, misaligned,
    secondary, models, nfolds = 2L, seed = 42L, base_fit = ordinary), error = identity), "error"))
  cat("PASS: pooled OOF estimates/weights match ordinary CV; calibration balances and masks are retained.\n")

  # Independently reconstruct a fold's g from training labels/centers only.
  train <- fit$fold_ids != 1L; test <- !train
  train_state <- fit_secondary_targets(Y[train], secondary[train], S_o[train], S_e[train])
  q_train <- apply_secondary_targets(train_state, Y[train], S_o[train], secondary[train], S_e[train])
  for (j in seq_len(ncol(q_train))) {
    predicted <- fit_secondary_regression(R[train, , drop = FALSE], q_train[, j],
      rf, 42L + 3L + j, 1L, R[test, , drop = FALSE])$predictions
    stopifnot(identical(unname(fit$g[test, j]), predicted))
  }
  Y_changed <- Y; secondary_changed <- secondary
  observed_test <- test & S_o == 1
  Y_changed[observed_test] <- 1L - Y_changed[observed_test]
  secondary_changed[observed_test] <- 1L - secondary_changed[observed_test]
  changed <- cv.rsv_secondary(Y_changed, D, S_e, S_o, R, secondary_changed, models,
    nfolds = 2L, seed = 42L)
  stopifnot(identical(fit$g[test, , drop = FALSE], changed$g[test, , drop = FALSE]),
    identical(fit$pooled_predictions[test, , drop = FALSE], changed$pooled_predictions[test, , drop = FALSE]),
    identical(fit$training_states[[1]], changed$training_states[[1]]))
  Y_changed[!S_o] <- 999; secondary_changed[!S_o] <- 999
  D_changed <- D; D_changed[!S_e] <- 999
  masked <- cv.rsv_secondary(Y_changed, D_changed, S_e, S_o, R, secondary_changed, models,
    nfolds = 2L, seed = 42L)
  stopifnot(identical(masked$results, changed$results), identical(masked$g, changed$g))
  cat("PASS: held-out labels cannot affect their predictions; masked labels are ignored.\n")

  # No forest fitting occurs in either score bootstrap. Ordinary and secondary
  # uncalibrated stages use the same row draws and fixed preliminary theta.
  original <- fit_secondary_regression
  fit_secondary_regression <<- function(...) stop("Unexpected forest refit")
  boot <- tryCatch(add_se(fit, B = 8L, seed = 75L, level = .95),
    finally = {fit_secondary_regression <<- original})
  plain_boot <- suppressWarnings(add_se(ordinary, method = "score_bootstrap", B = 8L, seed = 75L))
  stopifnot(all(boot$inference$failed_draws == 0L), nrow(boot$bootstrap$draws) == 32L,
    isTRUE(all.equal(boot$bootstrap$draws$tau[boot$bootstrap$draws$stage == "uncalibrated_weighted"],
      unname(plain_boot$bootstrap$tau_draws), tolerance = 1e-12)),
    isTRUE(all.equal(boot$inference$ci_lower, fit$results$tau - qnorm(.975) * boot$inference$se)),
    identical(boot$bootstrap$draws, add_se(fit, B = 8L, seed = 75L)$bootstrap$draws))
  set.seed(76)
  rows <- .draw_bootstrap_rows(.bootstrap_resampling_plan(n))
  manual <- .cv_secondary_evaluate(fit$data[rows, ], fit$secondary[rows, , drop = FALSE],
    fit$g[rows, , drop = FALSE], fit$secondary_basis, fit$theta_init,
    fit$sigma2.quantile, fit$sigma2.lower)$results
  stopifnot(isTRUE(all.equal(manual, boot$bootstrap$draws[1:4, names(manual)],
    check.attributes = FALSE, tolerance = 1e-12)))
  singular <- fit; singular$g[,] <- 0
  failed <- add_se(singular, B = 3L)
  stopifnot(all(failed$inference$failed_draws[c(2, 4)] == 3L),
    all(is.na(failed$inference$se[c(2, 4)])),
    all(is.finite(failed$inference$se[c(1, 3)])))
  cat("PASS: paired score draws, 95% CIs, empirical rebuilding and visible singular-draw failures.\n")

  regression <- cv.rsv_secondary(Y, D, S_e, S_o, R, secondary, models,
    sigma2.method = "regression", nfolds = 2L, seed = 42L)
  ordinary_reg <- cv.rsv(Y, D, S_e, S_o, R, models = models, y_levels = 0:1, yK = 0,
    sigma2.method = "regression", nfolds = 2L, seed = 42L)
  stopifnot(identical(regression$pooled_predictions, ordinary_reg$pooled_predictions),
    isTRUE(all.equal(regression$results$tau[3], unname(ordinary_reg$coefficients), tolerance = 1e-12)))
  for (k in 1:2) stopifnot(all(regression$data$pred_sigma2_floor[regression$fold_ids == k] ==
    regression$variance[[k]]$floor))
  regression_boot <- add_se(regression, B = 3L)
  regression_changed <- cv.rsv_secondary(Y_changed, D_changed, S_e, S_o, R,
    secondary_changed, models, sigma2.method = "regression", nfolds = 2L, seed = 42L)
  stopifnot(all(regression_boot$inference$failed_draws == 0L),
    identical(regression$pooled_predictions[test, , drop = FALSE],
      regression_changed$pooled_predictions[test, , drop = FALSE]),
    identical(regression$variance[[1]], regression_changed$variance[[1]]))
  # Clustered folds and optional bootstrap strata use the shared resampling plan.
  clusters <- rep(seq_len(n / 4L), each = 4L)
  clustered <- cv.rsv_secondary(Y, D, S_e, S_o, R, secondary, models,
    nfolds = 2L, clusters = clusters, seed = 42L)
  stopifnot(all(vapply(split(clustered$fold_ids, clusters), function(x) length(unique(x)) == 1L, logical(1))))
  clustered_boot <- add_se(clustered, B = 3L, strata = S_e)
  stopifnot(all(clustered_boot$inference$failed_draws == 0L))
  # No variation means no secondary restrictions, not invented restrictions.
  constant <- cv.rsv_secondary(Y, D, S_e, S_o, R, rep(0, n), models,
    nfolds = 2L, seed = 42L)
  stopifnot(ncol(constant$q) == 0L, all(constant$results$status == "ok"),
    identical(constant$results$tau[1], constant$results$tau[2]),
    identical(constant$results$tau[3], constant$results$tau[4]))
  invalid_B <- tryCatch(add_se(fit, B = 1L), error = identity)
  stopifnot(inherits(invalid_B, "error"))
  fit_secondary_regression <<- function(...) stop("Synthetic secondary-only training failure")
  training_failed <- tryCatch(cv.rsv_secondary(Y, D, S_e, S_o, R, secondary,
    models, nfolds = 2L, seed = 42L), finally = {fit_secondary_regression <<- original})
  stopifnot(all(training_failed$results$status[c(1, 3)] == "ok"),
    all(training_failed$results$status[c(2, 4)] != "ok"),
    all(grepl("Synthetic", training_failed$training_errors)),
    identical(training_failed$results$tau[c(1, 3)], fit$results$tau[c(1, 3)]))
  cat("PASS: regression parity, training variance floors, clustered folds and stratified bootstrap.\n")
})
