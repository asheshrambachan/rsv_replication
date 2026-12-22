# Secondary-outcome calibration for discrete numeric Y and optional discrete X.
# Predictions use (X,R). q is centered within observational (X,Y) groups.
# Finite bases impose selected moments; population calibration also needs the
# manuscript's specification/support assumptions. No whitening or cell scaling.

calibrate_secondary <- function(q, g, H0, sigma2 = 1, verbose = FALSE) {
  q <- as.matrix(q)
  g <- as.matrix(g)
  if (is.data.frame(H0)) H0 <- as.matrix(H0)
  n <- NROW(H0)
  if (!n || !NCOL(H0) || !identical(dim(q), dim(g)) || nrow(q) != n ||
      !length(sigma2) || !length(sigma2) %in% c(1L, n) ||
      any(!is.finite(c(q, g, H0, sigma2))) || any(sigma2 <= 0)) {
    stop("Check dimensions, finite inputs and positive variance weights.")
  }
  if (!ncol(q)) {
    empty <- if (is.matrix(H0)) matrix(numeric(), 0L, ncol(H0)) else numeric()
    return(list(H = H0, beta = empty, M = matrix(numeric(), 0L, 0L), b = empty,
                singular_values = numeric(), condition = NA_real_, balance = 0))
  }
  adjustment <- g / sigma2
  M <- crossprod(q, adjustment) / n
  b <- crossprod(q, H0) / n
  singular_values <- svd(M, nu = 0, nv = 0)$d
  if (verbose) cat("  M singular values:", format(singular_values, digits = 5), "\n")
  if (min(singular_values) <= .Machine$double.eps * max(singular_values) * max(dim(M))) {
    stop("Calibration matrix is numerically singular; no regularization applied.")
  }
  beta <- solve(M, b)
  # Each non-reference contrast is a separate right-hand side for the same M.
  H <- H0 - adjustment %*% beta
  if (is.null(dim(H0))) H <- as.numeric(H)
  list(H = H, beta = beta, M = M, b = b, singular_values = singular_values,
       condition = max(singular_values) / min(singular_values),
       balance = max(abs(crossprod(q, H) / n)))
}

.secondary_reference <- function(y_levels, yK) {
  if (!is.numeric(y_levels) || !is.null(dim(y_levels)) || length(y_levels) < 2L ||
      any(!is.finite(y_levels)) || anyDuplicated(as.character(y_levels))) {
    stop("Supply at least two distinct finite numeric y_levels with unique labels.")
  }
  if (is.null(yK)) return(y_levels[[1L]])
  if (!is.numeric(yK) || length(yK) != 1L || !yK %in% y_levels) {
    stop("yK must be a single reference category in y_levels.")
  }
  unname(yK)
}

# Solve J theta = N for the non-reference probability effects. The scalar
# ATE uses the actual numeric spacings, including when there are two levels.
compute_secondary_effect <- function(H, deltas, S_o, y_levels = c(0, 1), yK = y_levels[1L]) {
  levels <- setdiff(y_levels, yK)
  lambda <- levels - yK
  columns <- paste0("delta_o_Y", levels)
  if (NROW(H) != length(S_o) || NCOL(H) != length(levels) ||
      !all(columns %in% names(deltas))) stop("Primary contrasts do not match y_levels and yK.")
  obs <- as.logical(S_o)
  if (length(levels) == 1L) {
    # Retain the binary estimator's arithmetic and near-zero guard.
    h <- as.numeric(H)
    N <- mean(h * deltas$delta_e)
    J <- mean(h * deltas[[columns]])
    sd_o <- stats::sd(h[obs])
    zero <- abs(J) <= .Machine$double.eps * max(1, sd_o) * 16
    theta <- if (zero) NA_real_ else N / J
    numerator <- N / lambda
    denominator <- J / lambda^2
    separation <- if (is.finite(sd_o) && sd_o > 0) abs(J / lambda) / sd_o else NA_real_
  } else {
    H <- as.matrix(H)
    N <- crossprod(H, deltas$delta_e) / nrow(H)
    J <- crossprod(H, as.matrix(deltas[columns])) / nrow(H)
    theta <- as.numeric(solve_ls(N, J))
    if (any(!is.finite(theta))) stop("Primary contrast matrix is rank deficient.")
    # Use ordinary RSV's ATE-specific relevance as the scalar denominator.
    # a = J^{-T} lambda projects the vector score onto the ATE. The ratio
    # uses a'N times the denominator, and separation is 1 / sd(H a | S_o).
    a <- solve(t(J), lambda)
    denominator <- compute_relevance_ate(list(J), y_levels, yK)
    numerator <- sum(a * N) * denominator
    sd_o <- stats::sd(drop(H[obs, , drop = FALSE] %*% a))
    separation <- if (is.finite(sd_o) && sd_o > 0) 1 / sd_o else NA_real_
  }
  names(theta) <- paste0("theta_Y", levels)
  list(numerator = numerator, denominator = denominator, tau = sum(lambda * theta),
       standardized_relevance = separation, N = N, J = J,
       theta = as.data.frame(as.list(theta), check.names = FALSE))
}

# Compatibility names for the shared numeric-response/variance helpers.
fit_secondary_regression <- function(R, response, rf_spec, seed, num_threads,
                                     R_predict = R) {
  fit_numeric_regression(R, response, rf_spec, seed, num_threads, R_predict)
}

.secondary_variance_floor <- function(raw, sigma2.quantile, sigma2.lower = NULL) {
  .variance_prediction_floor(raw, sigma2.quantile, sigma2.lower)
}

fit_secondary_variance <- function(R, squared_residual, rf_spec, seed, num_threads,
                                   R_predict = R, sigma2.quantile = 0.01,
                                   sigma2.lower = NULL) {
  fit_variance_regression(R, squared_residual, rf_spec, seed, num_threads,
                          R_predict, sigma2.quantile, sigma2.lower)
}

.secondary_stage_names <- function() {
  c("uncalibrated_unit", "calibrated_unit", "calibrated_updated")
}

# Rows follow results$stage, columns follow y_levels. Recover the omitted
# effect inside each draw so its SE includes the covariance of all contrasts.
.secondary_level_matrix <- function(fit) {
  levels <- fit$y_levels
  keep <- levels != fit$yK
  stages <- fit$results$stage
  out <- matrix(NA_real_, length(stages), length(levels),
                dimnames = list(stages, paste0("Y", levels)))
  for (stage in stages[fit$results$status == "ok"]) {
    theta <- fit$effects[[stage]]$theta
    out[stage, keep] <- as.numeric(theta[paste0("theta_Y", levels[keep])])
    out[stage, !keep] <- -sum(out[stage, keep])
  }
  out
}

.secondary_level_inference <- function(object, level) {
  draws <- object$bootstrap$level_draws
  if (is.null(draws)) return(NULL)
  point <- .secondary_level_matrix(object)
  z <- stats::qnorm((1 + level) / 2)
  do.call(rbind, lapply(rownames(point), function(stage) {
    d <- draws[object$bootstrap$draws$stage == stage, , drop = FALSE]
    stopifnot(nrow(d) == object$bootstrap$B, identical(colnames(d), colnames(point)))
    failed <- sum(!is.finite(rowSums(d)))
    estimate <- unname(point[stage, ])
    se <- if (!failed && all(is.finite(estimate))) unname(apply(d, 2L, stats::sd)) else NA_real_
    data.frame(stage = stage, y_level = object$y_levels, estimate = estimate, se = se,
               ci_lower = estimate - z * se, ci_upper = estimate + z * se,
               failed_draws = failed)
  }))
}

.secondary_score_row <- function(stage, H, effect, calibration = NULL,
                                 lower = NA_real_, floored_share = NA_real_) {
  data.frame(stage = stage, tau = effect$tau, numerator = effect$numerator,
             denominator = effect$denominator, separation = effect$standardized_relevance,
             M_condition = if (is.null(calibration)) NA_real_ else calibration$condition,
             balance = if (is.null(calibration)) NA_real_ else calibration$balance,
             H_min = min(H), H_max = max(H), variance_floor = lower,
             floored_share = floored_share,
             status = if (all(is.finite(c(effect$tau, effect$standardized_relevance,
                                          effect$numerator, effect$denominator)))) "ok"
                      else "Undefined effect or separation")
}

# Calibration and the primary moment system are both conditional on X.
# Keep the conditional estimates for the variance regression. Average effects,
# never moment matrices, to obtain the marginal probability contrasts.
.secondary_stratified_stage <- function(H, q, g, v, calibrated, deltas, df, state,
                                        indices, shares, yK) {
  pieces <- adjustments <- vector("list", length(indices))
  for (s in seq_along(indices)) {
    rows <- indices[[s]]
    h <- if (is.matrix(H)) H[rows, , drop = FALSE] else H[rows]
    if (calibrated) {
      # A secondary measurement may be constant in some (X,Y) cells only.
      active <- colSums(abs(q[rows, , drop = FALSE])) > 0
      a <- calibrate_secondary(q[rows, active, drop = FALSE],
                               g[rows, active, drop = FALSE], h,
                               if (length(v) == 1L) v else v[rows])
      h <- a$H
      if (is.matrix(H)) H[rows, ] <- h else H[rows] <- h
      adjustments[[s]] <- a
    }
    pieces[[s]] <- compute_secondary_effect(h, deltas[rows, , drop = FALSE],
                                             df$S_o[rows], state$y_levels, yK)
  }
  field <- function(key) vapply(pieces, "[[", numeric(1), key)
  params <- do.call(rbind, lapply(pieces, "[[", "theta"))
  theta <- as.data.frame(as.list(drop(crossprod(shares, as.matrix(params)))),
                         check.names = FALSE)
  names(theta) <- names(params)
  # Numerator and relevance are marginal diagnostics. Their ratio generally
  # differs from the average effect. Report the weakest stratum's separation.
  by_x <- cbind(state$strata, data.frame(weight = shares, tau = field("tau"),
    numerator = field("numerator"), denominator = field("denominator"),
    separation = field("standardized_relevance")))
  correction <- NULL
  if (calibrated) {
    by_x$balance <- vapply(adjustments, "[[", numeric(1), "balance")
    by_x$M_condition <- vapply(adjustments, "[[", numeric(1), "condition")
    condition <- by_x$M_condition[!is.na(by_x$M_condition)]
    correction <- list(H = H, balance = max(by_x$balance), by_x = adjustments,
                       condition = if (length(condition)) max(condition) else NA_real_)
  }
  effect <- list(theta = theta, theta_by_x = cbind(state$strata, params), by_x = by_x,
                 tau = sum(shares * by_x$tau), numerator = sum(shares * by_x$numerator),
                 denominator = sum(shares * by_x$denominator),
                 standardized_relevance = min(by_x$separation),
                 N = lapply(pieces, "[[", "N"), J = lapply(pieces, "[[", "J"))
  list(H = H, effect = effect, correction = correction)
}

# A lost joint category can change the reference even if the number of
# columns stays the same. Never pair such a target with the wrong prediction.
.secondary_check_support <- function(state, reference) {
  if (is.null(reference)) return(invisible(NULL))
  if (!identical(state$strata, reference$strata)) stop("X strata changed or are missing.")
  if (!is.null(state$strata) &&
      !identical(state$diagnostics$basis_dimension, reference$diagnostics$basis_dimension)) {
    stop("Secondary variation changed within an (X,Y) cell.")
  }
  if (state$basis_type == "joint_categories" &&
      !identical(lapply(state$groups, "[[", "support"), lapply(reference$groups, "[[", "support"))) {
    stop("Joint secondary category support changed.")
  }
}

.secondary_check_cells <- function(id, Y, D, S_o, S_e, y_levels, label) {
  check <- function(role, value, level, name) {
    missing <- which(tabulate(id[role & value == level], nbins = max(id)) == 0L)
    if (length(missing)) stop("Missing ", name, "=", level, " in ", label,
                              " for X stratum ", paste(missing, collapse = ", "))
  }
  for (y in y_levels) check(S_o, Y, y, "observational Y")
  for (d in 0:1) check(S_e, D, d, "experimental D")
}

# Rebuild the same pooled score system for full-sample fits, cross-fits and
# bootstrap draws. CV uses ordinary RSV's shared variance weights for each pair.
.secondary_evaluate_predictions <- function(df, secondary, g, secondary_basis,
    raw_sigma = NULL, sigma2.quantile = 0.01, sigma2.lower = NULL,
    target_names = colnames(g), y_levels = c(0, 1), yK = y_levels[1L],
    cv_theta_init = NULL, raw_without = NULL, X_cols = character(),
    reference_state = NULL) {
  X <- if (length(X_cols)) df[X_cols]
  # A draw that loses a secondary category can still estimate ordinary RSV.
  # Losing a primary cell, treatment arm or entire X group invalidates both.
  if (length(X_cols)) {
    strata <- reference_state$strata %||% .secondary_joint_support(X)
    id <- .secondary_x_index(X, strata)
    indices <- split(seq_along(id), factor(id, levels = seq_len(nrow(strata))))
    if (any(!lengths(indices))) stop("X strata changed or are missing.")
    shares <- .experimental_shares(df$S_e, id, length(indices))
  }
  target_error <- tryCatch({
    state <- fit_secondary_targets(df$Y, secondary, df$S_o, df$S_e,
                                   y_levels = y_levels, basis = secondary_basis, X = X)
    .secondary_check_support(state, reference_state)
    fitted_q <- apply_secondary_targets(state, df$Y, df$S_o, secondary, df$S_e, X = X)
    if (any(!colnames(fitted_q) %in% target_names) ||
        !identical(colnames(g), target_names)) stop("Calibration target coordinates changed.")
    q <- matrix(0, nrow(df), length(target_names), dimnames = list(NULL, target_names))
    q[, colnames(fitted_q)] <- fitted_q
    NULL
  }, error = function(e) {
    if (is.null(reference_state)) stop(e)
    conditionMessage(e)
  })
  if (!is.null(target_error)) {
    state <- reference_state
    q <- NULL
  }
  counts <- compute_counts(df, y_levels, X_cols)
  deltas <- compute_deltas(df, y_levels, yK, X_cols, use_pred = FALSE, counts = counts)
  if (any(!is.finite(as.matrix(deltas[setdiff(names(deltas), X_cols)])))) {
    stop("Absent outcome/treatment cell or nonfinite deltas.")
  }
  H0 <- compute_H(df, y_levels = y_levels, yK = yK, X_cols = X_cols,
                  sigma2 = 1, counts = counts)
  H0 <- if (ncol(H0) == 1L) H0[[1L]] else as.matrix(H0)
  cv <- !is.null(cv_theta_init)
  stages <- if (cv) c("uncalibrated_unit", "calibrated_unit",
                      "uncalibrated_weighted", "calibrated_weighted") else .secondary_stage_names()
  if (!is.null(raw_without)) stages <- c(stages, "uncalibrated_updated")
  weights <- setNames(rep(list(H0 * NA_real_), length(stages)), stages)
  rows <- effects <- calibrations <- list()
  lower <- floored <- NA_real_
  sigma2 <- NULL
  variance_error <- tryCatch({
    if (cv) {
      sigma2 <- if ("pred_sigma2" %in% names(df)) {
        .variance_from_predictions(df, sigma2.quantile, sigma2.lower)
      } else compute_sigma2(df, cv_theta_init, y_levels, sigma2.lower, sigma2.quantile)
    } else {
      if (is.null(raw_sigma)) stop("Variance model not fitted.")
      lower <- .secondary_variance_floor(raw_sigma, sigma2.quantile, sigma2.lower)
      sigma2 <- pmax(raw_sigma, lower)
      floored <- mean(raw_sigma < lower)
    }
    if (any(!is.finite(sigma2)) || any(sigma2 <= 0)) stop("Variance weights must be finite and positive.")
    NULL
  }, error = function(e) conditionMessage(e))
  if (is.null(sigma2) && !cv) sigma2 <- rep(NA_real_, nrow(df))
  for (stage in stages) {
    rows[[stage]] <- tryCatch({
      weighted <- !endsWith(stage, "_unit")
      if (stage == "uncalibrated_updated") {
        # The comparison has its own preliminary effect, RF and variance floor.
        lower <- .secondary_variance_floor(raw_without, sigma2.quantile, sigma2.lower)
        floored <- mean(raw_without < lower)
        v <- pmax(raw_without, lower)
      } else {
        if (weighted && !is.null(variance_error)) stop(variance_error)
        v <- if (weighted) sigma2 else 1
      }
      H <- H0 / v
      correction <- NULL
      calibrated <- startsWith(stage, "calibrated_")
      if (calibrated && !is.null(target_error)) stop(target_error)
      if (length(X_cols)) {
        ans <- .secondary_stratified_stage(H, q, g, v, calibrated, deltas, df,
                                           state, indices, shares, yK)
        H <- ans$H
        correction <- ans$correction
        effect <- ans$effect
      } else {
        if (calibrated) {
          correction <- calibrate_secondary(q, g, H, v)
          H <- correction$H
        }
        effect <- compute_secondary_effect(H, deltas, df$S_o, y_levels, yK)
      }
      if (calibrated) calibrations[[stage]] <- correction
      weights[[stage]] <- H
      effects[[stage]] <- effect
      .secondary_score_row(stage, H, effect, correction,
                           if (weighted) lower else NA_real_, if (weighted) floored else NA_real_)
    }, error = function(e) {
      data.frame(stage = stage, tau = NA_real_, numerator = NA_real_, denominator = NA_real_,
                 separation = NA_real_, M_condition = NA_real_, balance = NA_real_,
                 H_min = NA_real_, H_max = NA_real_, variance_floor = NA_real_,
                 floored_share = NA_real_, status = conditionMessage(e))
    })
  }
  if (length(y_levels) == 2L) weights <- as.data.frame(weights)
  list(results = do.call(rbind, unname(rows)), weights = weights, state = state,
       q = q, deltas = deltas, counts = counts, calibrations = calibrations, sigma2 = sigma2,
       effects = effects, y_levels = y_levels, yK = yK)
}

#' Full-sample secondary-calibrated RSV, using random forests.
#'
#' Set y_levels to the numeric support of Y. yK defaults to its first level.
#' With K > 2, weights[[stage]] has K-1 columns and effects[[stage]] stores
#' the probability effects (theta) and raw moment system (N, J). tau is the
#' mean effect in the supplied outcome units. With discrete X, fit forests
#' on (X,R) and solve separately for each X. Average the stratum effects
#' using the distribution of X among experimental observations.
#' secondary_basis is a fixed numeric transformation or a specification
#' accepted by fit_secondary_targets().
#' compare_without adds ordinary, regression-weighted RSV on the same rows.
#' It shares the primary forecasts and fits a separate variance regression.
#' All forests fit and predict on the same full sample (resubstitution).
#' add_se() provides a separate, explicitly fixed-prediction bootstrap method.
rsv_secondary <- function(Y, D, S_e, S_o, R, secondary, models,
                          secondary_basis = NULL, q_model = models$Y,
                          sigma2_model = q_model, sigma2.quantile = 0.01,
                          sigma2.lower = NULL, seed = 42L, num.threads = 1L,
                          keep_fits = FALSE, X = NULL,
                          y_levels = c(0, 1), yK = NULL, compare_without = FALSE) {
  cl <- match.call()
  validate_required_inputs(Y, D, S_e, S_o)
  if (!is.logical(compare_without) || length(compare_without) != 1L || is.na(compare_without)) {
    stop("compare_without must be TRUE or FALSE.")
  }
  yK <- .secondary_reference(y_levels, yK)
  roles <- .secondary_target_roles(Y, S_o, S_e, y_levels, X)
  S_e <- roles$S_e
  S_o <- roles$S_o
  if (!is.numeric(D) && !is.logical(D)) stop("D must be numeric or logical.")
  if (anyNA(D[S_e]) || any(!D[S_e] %in% c(0, 1))) stop("Experimental D must be observed and binary.")
  Y[!S_o] <- NA_real_
  D[!S_e] <- NA_real_
  R <- validate_R(R, length(Y))
  X <- .secondary_X(roles$X, length(Y), R)
  X_cols <- if (is.null(X)) character() else names(X)
  XR <- if (is.null(X)) R else cbind(X, R)
  if (!is.numeric(R) || any(!is.finite(R))) stop("R must contain finite numeric predictors.")
  .secondary_variance_floor(1, sigma2.quantile, sigma2.lower)
  specs <- resolve_models(models)
  validate_models(specs)
  if (any(vapply(specs, function(x) x$model != "rf", logical(1))) ||
      !identical(q_model$model, "rf") || !identical(sigma2_model$model, "rf")) {
    stop("rsv_secondary() currently supports random forests only.")
  }
  if (is.atomic(secondary) && is.null(dim(secondary))) secondary <- data.frame(secondary = secondary)
  secondary <- as.data.frame(secondary)
  if (nrow(secondary) != length(Y)) stop("secondary must have one row per observation.")
  secondary[!S_o, ] <- NA
  state <- fit_secondary_targets(Y, secondary, S_o, S_e, y_levels, basis = secondary_basis, X = X)
  if (length(X_cols)) {
    .secondary_check_cells(.secondary_x_index(X, state$strata), Y, D, S_o, S_e,
                           y_levels, "full sample")
  }
  q <- apply_secondary_targets(state, Y, S_o, secondary, S_e, X = X)
  initial <- fit_all_models(R_train = R, Y = Y, D = D, S_e = S_e, S_o = S_o,
                            R_test = R, X_train = X, X_test = X, X_cols = X_cols, y_levels = y_levels,
                            yK = yK, models = specs, seed = seed,
                            num.threads = num.threads, keep_fits = TRUE)
  df <- initial$training_data
  g <- matrix(0, nrow(R), ncol(q), dimnames = list(NULL, colnames(q)))
  fits <- list()
  for (j in seq_len(ncol(q))) {
    if (length(unique(q[, j])) < 2L) stop("Target has no variation: ", colnames(q)[j])
    fit <- fit_secondary_regression(XR, q[, j], q_model,
                                    if (is.null(seed)) NULL else seed + 3L + j, num.threads)
    g[, j] <- fit$predictions
    if (keep_fits) fits[[colnames(q)[j]]] <- fit$model
  }
  evaluated <- .secondary_evaluate_predictions(df, secondary, g, secondary_basis,
                                                 y_levels = y_levels, yK = yK,
                                                 X_cols = X_cols)
  variance_error <- evaluated$results$status[2]
  raw_sigma <- NULL
  variance_fit <- NULL
  if (variance_error == "ok") {
    variance_error <- tryCatch({
      e <- evaluated$effects$calibrated_unit
      residual2 <- .squared_full_residual(df, e$theta_by_x %||% e$theta, y_levels, yK, X_cols)
      variance_fit <- fit_secondary_variance(XR, residual2, sigma2_model,
        if (is.null(seed)) NULL else seed + 5L, num.threads,
        sigma2.quantile = sigma2.quantile, sigma2.lower = sigma2.lower)
      raw_sigma <- variance_fit$raw
      NULL
    }, error = function(e) conditionMessage(e))
  }
  raw_without <- NULL
  if (compare_without) {
    e <- evaluated$effects$uncalibrated_unit
    theta <- e$theta_by_x %||% e$theta
    if (is.null(theta)) stop("Uncalibrated unit estimation failed.")
    residual2 <- .squared_full_residual(df, theta, y_levels, yK, X_cols)
    without <- fit_secondary_variance(XR, residual2, sigma2_model,
      if (is.null(seed)) NULL else seed + 5L, num.threads,
      sigma2.quantile = sigma2.quantile, sigma2.lower = sigma2.lower)
    raw_without <- without$raw
  }
  if (!is.null(raw_sigma) || compare_without) {
    evaluated <- .secondary_evaluate_predictions(df, secondary, g, secondary_basis,
                                                 raw_sigma, sigma2.quantile, sigma2.lower,
                                                 y_levels = y_levels, yK = yK,
                                                 raw_without = raw_without, X_cols = X_cols)
  }
  if (is.null(raw_sigma)) {
    evaluated$results$status[3] <- paste("Variance update unavailable:", variance_error)
  }
  final <- evaluated$results[3, ]
  result <- c(evaluated, list(
    coefficients = final$tau, relevance = final$denominator, data = df,
    X = X, X_cols = X_cols,
    secondary = secondary, g = g, raw_sigma = raw_sigma,
    secondary_basis = secondary_basis, models = c(specs, list(q = q_model, sigma2 = sigma2_model)),
    sigma2.quantile = sigma2.quantile, sigma2.lower = sigma2.lower,
    seed = seed, num.threads = num.threads, split = "none",
    n.obs = sum(S_o), n.exp = sum(S_e), n.both = sum(S_e & S_o), call = cl))
  if (keep_fits) result$fitted_models <- c(initial$fitted_models, list(q = fits,
    sigma2 = if (is.null(variance_fit)) NULL else variance_fit$model))
  if (compare_without) {
    result$raw_without <- raw_without
    if (keep_fits) result$fitted_models$sigma2_without <- without$model
  }
  class(result) <- "rsv_secondary"
  result
}

# Change the variance floor while reusing the SAME prediction functions,
# including the variance forest. Inference is cleared because the score changed.
recalibrate_secondary <- function(object, sigma2.quantile = object$sigma2.quantile,
                                  sigma2.lower = object$sigma2.lower) {
  if (!inherits(object, "rsv_secondary")) stop("Expected an rsv_secondary object.")
  .secondary_variance_floor(1, sigma2.quantile, sigma2.lower)
  evaluated <- .secondary_evaluate_predictions(object$data, object$secondary,
    object$g, object$secondary_basis, object$raw_sigma,
    sigma2.quantile, sigma2.lower, colnames(object$q),
    object$state$y_levels, object$yK %||% object$state$y_levels[1L],
    raw_without = object$raw_without, X_cols = object$X_cols %||% character(),
    reference_state = object$state)
  object[names(evaluated)] <- evaluated
  object$sigma2.quantile <- sigma2.quantile
  object$sigma2.lower <- sigma2.lower
  object$coefficients <- object$results$tau[3]
  object$relevance <- object$results$denominator[3]
  for (name in c("inference", "level_effects", "bootstrap", "confidence_sets", "confidence_intervals",
                 "benchmark", "se", "relevance_se", "vcov", "se.method")) object[[name]] <- NULL
  object
}

print.rsv_secondary <- function(x, ...) {
  cat("Full-sample secondary-calibrated RSV (RF; selected-moment calibration)\n")
  print(x$results, row.names = FALSE, ...)
  if (!is.null(x$inference)) print(x$inference, row.names = FALSE)
  invisible(x)
}

coef.rsv_secondary <- function(object, ...) object$coefficients
