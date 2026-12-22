# Cross-fitted secondary calibration for discrete numeric outcomes and optional discrete X.
# Prediction models and training target centers are learned outside each fold.
# Analysis q is centered on pooled observational records; g is never recentered.
# The same variance weights are used for each with/without calibration pair.

.cv_secondary_evaluate <- function(df, secondary, g, basis, theta_init,
                                   sigma2.quantile, sigma2.lower,
                                   target_names = colnames(g),
                                   y_levels = c(0, 1), yK = y_levels[1L],
                                   X_cols = character(),
                                   reference_state = NULL) {
  .secondary_evaluate_predictions(df, secondary, g, basis,
    sigma2.quantile = sigma2.quantile, sigma2.lower = sigma2.lower,
    target_names = target_names, y_levels = y_levels, yK = yK, cv_theta_init = theta_init,
    X_cols = X_cols, reference_state = reference_state)
}

#' Cross-fitted RSV with and without secondary-outcome calibration.
#'
#' Set y_levels to the numeric support of Y. yK defaults to its first level.
#' For K > 2, weights[[stage]] has K-1 columns and effects[[stage]] stores
#' the raw moment system and probability effects. tau is in the supplied units.
#' Discrete X defines separate calibration and effect systems. Average the
#' stratum effects using the experimental distribution of X. Uses cv.rsv()
#' for primary nuisance and variance fits. Plugin is the default; regression
#' uses cv.rsv()'s training-only preliminary effects, regressions and floors.
#' Returns paired unit and variance-weighted stages on shared predictions.
#' Within each stratum a single moment system pools out-of-fold predictions.
#' Training-centered g and pooled analysis-centered q are stored separately.
cv.rsv_secondary <- function(Y, D, S_e, S_o, R, secondary, models,
                             secondary_basis = NULL, q_model = models$Y,
                             nfolds = 5L, clusters = NULL,
                             sigma2.method = c("plugin", "regression"),
                             sigma2_model = NULL, sigma2.quantile = .01,
                             sigma2.lower = NULL, seed = 42L,
                             num.threads = 1L, keep_fits = FALSE, X = NULL,
                             base_fit = NULL, y_levels = c(0, 1), yK = NULL) {
  cl <- match.call()
  validate_required_inputs(Y, D, S_e, S_o)
  yK <- .secondary_reference(y_levels, yK)
  roles <- .secondary_target_roles(Y, S_o, S_e, y_levels, X)
  S_e <- roles$S_e; S_o <- roles$S_o
  if (!(is.numeric(D) || is.logical(D)) || anyNA(D[S_e]) || any(!D[S_e] %in% 0:1)) {
    stop("Experimental D must be observed and binary.")
  }
  Y[!S_o] <- NA_real_; D[!S_e] <- NA_real_
  R <- validate_R(R, length(Y))
  X <- .secondary_X(roles$X, length(Y), R)
  X_cols <- if (is.null(X)) character() else names(X)
  XR <- if (is.null(X)) R else cbind(X, R)
  if (!is.numeric(R) || any(!is.finite(R))) stop("R must contain finite numeric predictors.")
  if (is.atomic(secondary) && is.null(dim(secondary))) secondary <- data.frame(secondary = secondary)
  secondary <- as.data.frame(secondary)
  if (nrow(secondary) != length(Y)) stop("secondary must have one row per observation.")
  secondary[!S_o, ] <- NA
  specs <- resolve_models(models)
  validate_models(specs)
  if (any(vapply(specs, function(x) x$model != "rf", logical(1))) ||
      !identical(q_model$model, "rf") ||
      (!is.null(sigma2_model) && !identical(sigma2_model$model, "rf"))) {
    stop("cv.rsv_secondary() currently supports random forests only.")
  }
  sigma2.method <- match.arg(sigma2.method)
  .variance_prediction_floor(1, sigma2.quantile, sigma2.lower)
  state <- fit_secondary_targets(Y, secondary, S_o, S_e, y_levels, basis = secondary_basis, X = X)
  check_folds <- function(folds) {
    id <- .secondary_x_index(X, state$strata)
    for (k in seq_len(nfolds)) {
      .secondary_check_cells(id, Y, D, S_o & folds != k, S_e & folds != k, y_levels,
                             paste("training fold", k))
    }
  }
  if (!is.null(X) && !is.null(seed)) check_folds(make_folds(length(Y), nfolds, seed, clusters))
  target_names <- state$target_names
  if (is.null(base_fit)) {
    base <- cv.rsv(Y, D, S_e, S_o, R, models = models, nfolds = nfolds,
      clusters = clusters, y_levels = y_levels, yK = yK, seed = seed, X = X,
      num.threads = num.threads, sigma2.method = sigma2.method,
      sigma2_model = sigma2_model, sigma2.quantile = sigma2.quantile,
      sigma2.lower = sigma2.lower)
  } else {
    # Compare alternative secondary bases on the SAME primary nuisance
    # predictions. Check the covariates and their order as well as the masks.
    # The caller must have fitted it with the indicated seed/model settings.
    same <- function(a, b) isTRUE(all.equal(a, b, tolerance = 0, check.attributes = FALSE))
    if (!inherits(base_fit, "cv.rsv") || is.null(seed) ||
        !identical(.secondary_X(base_fit$X, length(Y)), X) || !same(base_fit$y_levels, y_levels) ||
        !same(base_fit$yK %||% base_fit$y_levels[1L], yK) ||
        !same(base_fit$Y, Y) || !same(base_fit$D, D) ||
        !identical(as.logical(base_fit$S_e), S_e) ||
        !identical(as.logical(base_fit$S_o), S_o) ||
        !identical(base_fit$R, R) || !same(base_fit$nfolds, nfolds) ||
        !same(base_fit$clusters, clusters) || !identical(base_fit$models, specs) ||
        !identical(base_fit$sigma2.method, sigma2.method) ||
        !same(base_fit$sigma2.quantile, sigma2.quantile) ||
        !same(base_fit$sigma2.lower, sigma2.lower) ||
        !identical(base_fit$sigma2_model, .resolve_variance_model(sigma2.method, sigma2_model, specs)) ||
        !identical(base_fit$fold_ids, make_folds(length(Y), nfolds, seed, clusters))) {
      stop("base_fit must use the same masked data, imagery, folds and primary nuisance/variance settings.")
    }
    base <- base_fit
  }
  if (!is.null(X) && is.null(seed)) check_folds(base$fold_ids)
  g <- matrix(0, length(Y), length(target_names), dimnames = list(NULL, target_names))
  training_states <- vector("list", nfolds)
  training_errors <- rep(NA_character_, nfolds)
  fitted_g <- if (keep_fits) vector("list", nfolds) else NULL
  for (k in seq_len(nfolds)) {
    train <- base$fold_ids != k; test <- base$fold_ids == k
    error <- tryCatch({
      train_state <- fit_secondary_targets(Y[train], secondary[train, , drop = FALSE],
        S_o[train], S_e[train], y_levels, basis = secondary_basis,
        X = if (!is.null(X)) X[train, , drop = FALSE])
      .secondary_check_support(train_state, state)
      if (!identical(train_state$target_names, target_names)) {
        stop("Training support changes calibration targets; use adequate cell support.")
      }
      q_train <- apply_secondary_targets(train_state, Y[train], S_o[train],
        secondary[train, , drop = FALSE], S_e[train],
        X = if (!is.null(X)) X[train, , drop = FALSE])
      fits <- vector("list", ncol(q_train))
      for (j in seq_len(ncol(q_train))) {
        fitted <- fit_secondary_regression(XR[train, , drop = FALSE], q_train[, j],
          q_model, if (is.null(seed)) NULL else seed + 3L + j, num.threads,
          R_predict = XR[test, , drop = FALSE])
        g[test, j] <- fitted$predictions
        if (keep_fits) fits[[j]] <- fitted$model
      }
      training_states[[k]] <- train_state
      if (keep_fits) fitted_g[[k]] <- fits
      NULL
    }, error = function(e) conditionMessage(e))
    if (!is.null(error)) {
      g[test, ] <- NA_real_
      training_errors[k] <- error
    }
  }
  df <- .ensure_numeric_indicators(cbind(data.frame(Y, D, S_e, S_o), base$pooled_predictions))
  theta_init <- compute_theta_init(df, y_levels, yK = yK, X_cols = X_cols)
  evaluated <- .cv_secondary_evaluate(df, secondary, g, secondary_basis,
    theta_init, sigma2.quantile, sigma2.lower, y_levels = y_levels, yK = yK,
    X_cols = X_cols)
  if (any(!is.na(training_errors))) {
    evaluated$results$status[c(2, 4)] <- paste("Secondary training failed:", paste(
      paste0("fold ", which(!is.na(training_errors)), ": ", training_errors[!is.na(training_errors)]),
      collapse = "; "))
  }
  final <- evaluated$results[evaluated$results$stage == "calibrated_weighted", ]
  result <- c(evaluated, list(coefficients = final$tau, relevance = final$denominator,
    data = df, secondary = secondary, g = g, secondary_basis = secondary_basis,
    X = X, X_cols = X_cols,
    theta_init = theta_init, training_states = training_states, training_errors = training_errors,
    fold_ids = base$fold_ids,
    nfolds = nfolds, clusters = clusters, pooled_predictions = base$pooled_predictions,
    models = specs, q_model = q_model, sigma2.method = sigma2.method,
    sigma2_model = base$sigma2_model, sigma2.quantile = sigma2.quantile,
    sigma2.lower = sigma2.lower, variance = base$variance,
    seed = seed, n.obs = sum(S_o), n.exp = sum(S_e), n.both = sum(S_e & S_o),
    call = cl, split = "cv"))
  if (keep_fits) result$fitted_g <- fitted_g
  class(result) <- "cv.rsv_secondary"
  result
}

# Fixed out-of-fold predictions; rebuild analysis centering and beta per draw.
# The plugin preliminary theta stays fixed, matching ordinary CV score bootstrap.
# Regression predictions and their training-sample floors remain fixed too.
add_se.cv.rsv_secondary <- function(object, method = "score_bootstrap", B = 1000L,
                                    clusters = object$clusters, strata = NULL,
                                    level = .95, seed = 42L, num.threads = 1L,
                                    progress = FALSE, by_level = length(object$y_levels) > 2L) {
  if (!identical(method, "score_bootstrap")) stop("Use method = 'score_bootstrap'.")
  if (length(B) != 1L || !is.numeric(B) || !is.finite(B) || B < 2 || B != as.integer(B)) {
    stop("B must be an integer of at least two.")
  }
  if (length(num.threads) != 1L || !is.finite(num.threads) || num.threads < 1 ||
      num.threads != as.integer(num.threads)) stop("Invalid num.threads.")
  validate_bootstrap_params(B, clusters, nrow(object$data))
  if (length(level) != 1L || !is.finite(level) || level <= 0 || level >= 1) stop("Invalid CI level.")
  if (length(seed) != 1L || !is.finite(seed) || seed < 0 || seed != as.integer(seed) ||
      seed + B > .Machine$integer.max) stop("Invalid bootstrap seed.")
  plan <- .bootstrap_resampling_plan(nrow(object$data), clusters, strata)
  if (by_level) missing_levels <- .secondary_level_matrix(object) * NA_real_
  run_one <- function(b) {
    set.seed(seed + b)
    rows <- .draw_bootstrap_rows(plan)
    evaluated <- tryCatch(.cv_secondary_evaluate(object$data[rows, , drop = FALSE],
      object$secondary[rows, , drop = FALSE], object$g[rows, , drop = FALSE],
      object$secondary_basis, object$theta_init, object$sigma2.quantile,
      object$sigma2.lower, colnames(object$q), object$state$y_levels,
      object$yK %||% object$state$y_levels[1L],
      X_cols = object$X_cols %||% character(),
      reference_state = object$state), error = function(e) {
        out <- object$results
        out[setdiff(names(out), c("stage", "status"))] <- NA_real_
        out$status <- conditionMessage(e)
        list(results = out)
      })
    draw <- evaluated$results
    draw$draw <- b
    if (progress && (b %% 200L == 0L || b == B)) cat("  Bootstrap", b, "/", B, "\n")
    if (!by_level) return(draw)
    list(draw = draw, levels = if (is.null(evaluated$effects)) missing_levels else
      .secondary_level_matrix(evaluated))
  }
  runs <- parallel::mclapply(seq_len(B), run_one, mc.cores = num.threads)
  draws <- do.call(rbind, if (by_level) lapply(runs, "[[", "draw") else runs)
  z <- stats::qnorm(1 - (1 - level) / 2)
  inference <- lapply(seq_len(nrow(object$results)), function(j) {
    point <- object$results[j, ]; d <- draws[draws$stage == point$stage, ]
    failed <- d$status != "ok" | !is.finite(d$tau) |
      !is.finite(d$numerator) | !is.finite(d$denominator)
    se <- if (point$status == "ok" && !any(failed)) stats::sd(d$tau) else NA_real_
    data.frame(stage = point$stage, se = se, ci_lower = point$tau - z * se,
      ci_upper = point$tau + z * se, failed_draws = sum(failed),
      status = if (is.finite(se)) "Score-bootstrap SE and normal confidence interval." else {
        "Point/draw failures retained; inference unavailable."
      })
  })
  object$inference <- do.call(rbind, inference)
  object$bootstrap <- list(B = B, seed = seed, level = level, draws = draws,
    method = method, clusters = clusters, strata = strata,
    tau_draws = draws$tau[draws$stage == "calibrated_weighted"],
    n_failed = object$inference$failed_draws[object$inference$stage == "calibrated_weighted"],
    seed_draws = seed + seq_len(B),
    limitation = "Out-of-fold predictions fixed; prediction-learning uncertainty excluded.")
  if (by_level) object$bootstrap$level_draws <- do.call(rbind, lapply(runs, "[[", "levels"))
  object$level_effects <- .secondary_level_inference(object, level)
  object$se <- object$inference$se[object$inference$stage == "calibrated_weighted"]
  object$vcov <- matrix(object$se^2, 1, 1, dimnames = list("D", "D"))
  object$se.method <- method
  object
}

coef.cv.rsv_secondary <- function(object, ...) object$coefficients

confint.cv.rsv_secondary <- function(object, parm, level = .95, ...) {
  if (is.null(object$inference)) stop("Call add_se() first.")
  if (length(level) != 1L || !is.finite(level) || level <= 0 || level >= 1) stop("Invalid CI level.")
  stages <- if (missing(parm)) object$results$stage else parm
  if (any(!stages %in% object$results$stage)) stop("Unknown stage.")
  j <- match(stages, object$results$stage)
  z <- stats::qnorm(1 - (1 - level) / 2)
  data.frame(stage = stages, lower = object$results$tau[j] - z * object$inference$se[j],
             upper = object$results$tau[j] + z * object$inference$se[j])
}

print.cv.rsv_secondary <- function(x, ...) {
  cat("Cross-fitted secondary RSV:", x$nfolds, "folds;", x$sigma2.method, "variance\n")
  print(x$results, row.names = FALSE, ...)
  if (!is.null(x$inference)) print(x$inference, row.names = FALSE)
  invisible(x)
}
