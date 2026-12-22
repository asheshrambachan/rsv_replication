# Fixed-prediction cluster bootstrap for rsv_secondary(). No forests are refit.
# Rebuilds q centering, delta frequencies, the variance floor, calibration and
# effect moments. g stays the prediction of the original fitted targets.
# Learning uncertainty is excluded. Full-sample RF resubstitution is not
# independent-training inference; uniform validity under weak M is unestablished.

# Never unmask outcomes or assignment to create a benchmark. Smartcards'
# control-only overlap cannot identify an observable-case Y-on-D coefficient.
secondary_benchmark <- function(df) {
  ok <- is.finite(df$Y) & is.finite(df$D)
  if (sum(ok) < 3L || length(unique(df$D[ok])) != 2L) {
    return(list(estimate = NA_real_, n = sum(ok),
                status = "Treatment does not vary among jointly observed Y/D cases."))
  }
  y <- df$Y[ok]
  d <- df$D[ok]
  list(estimate = mean(y[d == 1]) - mean(y[d == 0]), n = sum(ok), status = "ok")
}

# Draw whole clusters in a reproducible order. External benchmarks can replay
# these indices without passing their unmasked outcomes to either RSV fit.
.secondary_cluster_sampler <- function(clusters, strata) {
  clusters <- as.character(clusters)
  strata <- as.character(strata)
  groups <- unique(data.frame(cluster = clusters, stratum = strata))
  if (anyDuplicated(groups$cluster)) stop("Each cluster must belong to one stratum.")
  cluster_strata <- split(groups$cluster, groups$stratum)
  if (any(lengths(cluster_strata) < 2L)) stop("Each bootstrap stratum needs at least two clusters.")
  cluster_rows <- split(seq_along(clusters), clusters)
  function(seed) {
    set.seed(seed)
    sampled <- unlist(lapply(cluster_strata, function(ids) {
      ids[sample.int(length(ids), length(ids), replace = TRUE)]
    }), use.names = FALSE)
    unlist(cluster_rows[sampled], use.names = FALSE)
  }
}

#' Score bootstrap with secondary calibration and normal confidence intervals.
#' Fitted predictions remain fixed; all empirical calibration quantities are
#' rebuilt. Failed draws are retained and disable inference for their stage.
#' by_level retains each probability effect and pointwise CI in level_effects.
add_se.rsv_secondary <- function(object, method = "score_bootstrap", B = 1000L,
                                 clusters = NULL, strata = NULL, level = 0.90,
                                 seed = 42L, progress = TRUE,
                                 by_level = length(object$y_levels) > 2L) {
  if (!identical(method, "score_bootstrap")) stop("Use method = 'score_bootstrap'.")
  n <- nrow(object$data)
  if (length(B) != 1L || !is.numeric(B) || !is.finite(B) || B < 2 || B != as.integer(B)) {
    stop("B must be an integer of at least two.")
  }
  if (length(level) != 1L || !is.finite(level) || level <= 0 || level >= 1) {
    stop("level must lie strictly between zero and one.")
  }
  if (length(seed) != 1L || !is.finite(seed) || seed < 0 ||
      seed != as.integer(seed) || seed + B > .Machine$integer.max) stop("Invalid seed.")
  if (is.null(clusters)) clusters <- seq_len(n)
  if (is.null(strata)) strata <- rep("all", n)
  if (length(clusters) != n || length(strata) != n || anyNA(clusters) || anyNA(strata)) {
    stop("clusters/strata must be nonmissing and aligned with fitted records.")
  }
  clusters <- as.character(clusters)
  strata <- as.character(strata)
  sample_rows <- .secondary_cluster_sampler(clusters, strata)
  draws <- vector("list", B)
  if (by_level) {
    missing_levels <- .secondary_level_matrix(object) * NA_real_
    level_draws <- rep(list(missing_levels), B)
  }
  benchmark_draws <- rep(NA_real_, B)
  for (b in seq_len(B)) {
    rows <- sample_rows(seed + b)
    df <- object$data[rows, , drop = FALSE]
    benchmark_draws[b] <- secondary_benchmark(df)$estimate
    draw <- tryCatch({
      evaluated <- .secondary_evaluate_predictions(
        df, object$secondary[rows, , drop = FALSE], object$g[rows, , drop = FALSE],
        object$secondary_basis,
        if (is.null(object$raw_sigma)) NULL else object$raw_sigma[rows],
        object$sigma2.quantile, object$sigma2.lower, colnames(object$q),
        object$state$y_levels, object$yK %||% object$state$y_levels[1L],
        raw_without = object$raw_without[rows],
        X_cols = object$X_cols %||% character(),
        reference_state = object$state)
      if (by_level) level_draws[[b]] <- .secondary_level_matrix(evaluated)
      evaluated$results
    }, error = function(e) {
      out <- object$results
      out[setdiff(names(out), c("stage", "status"))] <- NA_real_
      out$status <- conditionMessage(e)
      out
    })
    draw$draw <- b
    draws[[b]] <- draw
    if (progress && (b %% 200L == 0L || b == B)) cat("  Bootstrap", b, "/", B, "\n")
  }
  draws <- do.call(rbind, draws)
  object$bootstrap <- list(B = B, seed = seed, level = level, method = method,
    draws = draws, benchmark_draws = benchmark_draws, clusters = clusters, strata = strata,
    limitation = paste("Predictions fixed; prediction-learning uncertainty excluded.",
      "Normal intervals use a regular approximation; calibration sensitivity remains."))
  if (by_level) object$bootstrap$level_draws <- do.call(rbind, level_draws)
  refresh_secondary_inference(object, level = level)
}

# Reuse saved draws: this does not fit models, resample data, or write files.
# Also converts earlier saved summaries to score-bootstrap normal intervals.
refresh_secondary_inference <- function(object, level = object$bootstrap$level) {
  if (is.null(object$bootstrap$draws)) stop("No saved bootstrap draws; call add_se() first.")
  if (length(level) != 1L || !is.finite(level) || level <= 0 || level >= 1) {
    stop("level must lie strictly between zero and one.")
  }
  draws <- object$bootstrap$draws
  B <- object$bootstrap$B
  if (any(!c("stage", "tau", "numerator", "denominator", "status") %in% names(draws))) {
    stop("Saved bootstrap draws lack required secondary-estimation columns.")
  }
  z <- stats::qnorm(1 - (1 - level) / 2)
  inference <- lapply(seq_len(nrow(object$results)), function(j) {
    point <- object$results[j, ]
    d <- draws[draws$stage == point$stage, ]
    if (nrow(d) != B) stop("Saved bootstrap draw count differs from B for ", point$stage)
    failed <- d$status != "ok" | !is.finite(d$tau) | !is.finite(d$numerator) |
      !is.finite(d$denominator)
    row <- data.frame(stage = point$stage, se = NA_real_, numerator_se = NA_real_,
      denominator_se = NA_real_, denom_ci_lower = NA_real_, denom_ci_upper = NA_real_,
      ci_lower = NA_real_, ci_upper = NA_real_, ci_type = "unavailable",
      failed_draws = sum(failed),
      denominator_sign_reversals = sum(sign(d$denominator) != sign(point$denominator), na.rm = TRUE),
      status = "unavailable")
    if (point$status != "ok" || any(failed)) {
      row$status <- if (point$status != "ok") paste("Point estimate:", point$status) else {
        "Failed draws retained; inference unavailable (no draws discarded)."
      }
      return(row)
    }
    row$se <- stats::sd(d$tau)
    row$numerator_se <- stats::sd(d$numerator)
    row$denominator_se <- stats::sd(d$denominator)
    row$denom_ci_lower <- point$denominator - z * row$denominator_se
    row$denom_ci_upper <- point$denominator + z * row$denominator_se
    row$ci_lower <- point$tau - z * row$se
    row$ci_upper <- point$tau + z * row$se
    row$ci_type <- "normal"
    row$status <- "Score-bootstrap SE and normal confidence interval."
    row
  })
  object$inference <- do.call(rbind, inference)
  object$level_effects <- .secondary_level_inference(object, level)
  object$confidence_sets <- NULL
  object$confidence_intervals <- data.frame(stage = object$inference$stage,
    lower = object$inference$ci_lower, upper = object$inference$ci_upper,
    ci_type = object$inference$ci_type)
  benchmark_draws <- object$bootstrap$benchmark_draws
  object$benchmark <- secondary_benchmark(object$data)
  object$benchmark$se <- if (length(benchmark_draws) == B && all(is.finite(benchmark_draws))) {
    stats::sd(benchmark_draws)
  } else NA_real_
  object$benchmark$ci_lower <- object$benchmark$estimate - z * object$benchmark$se
  object$benchmark$ci_upper <- object$benchmark$estimate + z * object$benchmark$se
  object$inference$benchmark_difference <- object$benchmark$estimate - object$results$tau
  object$inference$difference_se <- vapply(object$results$stage, function(stage) {
    d <- draws[draws$stage == stage, ]
    if (length(benchmark_draws) == B && all(d$status == "ok") &&
        all(is.finite(c(benchmark_draws, d$tau)))) {
      stats::sd(benchmark_draws - d$tau)
    } else NA_real_
  }, numeric(1))
  object$se <- object$inference$se[3]
  object$relevance_se <- object$inference$denominator_se[3]
  object$vcov <- matrix(object$se^2, 1L, 1L, dimnames = list("D", "D"))
  object$bootstrap$level <- level
  object$bootstrap$method <- object$se.method <- "score_bootstrap"
  object$bootstrap$ci_method <- "normal"
  object$bootstrap$limitation <- paste("Predictions fixed; prediction-learning uncertainty excluded.",
    "Normal intervals use a regular approximation; calibration sensitivity remains.")
  object$bootstrap$tau_draws <- draws$tau[draws$stage == "calibrated_updated"]
  object$bootstrap$n_failed <- object$inference$failed_draws[3]
  object
}

confint.rsv_secondary <- function(object, parm, level = object$bootstrap$level, ...) {
  if (is.null(object$inference)) stop("Call add_se() first.")
  if (length(level) != 1L || !is.finite(level) || level <= 0 || level >= 1) {
    stop("level must lie strictly between zero and one.")
  }
  stages <- if (missing(parm)) object$results$stage else parm
  if (any(!stages %in% object$results$stage)) stop("Unknown estimation stage.")
  point <- object$results[match(stages, object$results$stage), ]
  se <- object$inference$se[match(stages, object$inference$stage)]
  z <- stats::qnorm(1 - (1 - level) / 2)
  data.frame(stage = stages, lower = point$tau - z * se, upper = point$tau + z * se,
             ci_type = ifelse(is.finite(se), "normal", "unavailable"), row.names = NULL)
}

relevance.rsv_secondary <- function(object, level = object$bootstrap$level, ...) {
  if (is.null(object$inference)) stop("Call add_se() first.")
  if (length(level) != 1L || !is.finite(level) || level <= 0 || level >= 1) {
    stop("level must lie strictly between zero and one.")
  }
  z <- stats::qnorm(1 - (1 - level) / 2)
  se <- object$inference$denominator_se
  data.frame(estimator = object$results$stage, estimate = object$results$denominator,
    separation = object$results$separation, se = se,
    ci_lower = object$results$denominator - z * se,
    ci_upper = object$results$denominator + z * se, status = object$inference$status)
}
