# =============================================================================
# Empirical RSV Estimation
#
# Fits the RSV estimator and an OLS benchmark for each outcome (Ycons,
# Ylowinc, Ymidinc). Reports two variants of RSV: efficient weights and simple
# (naive) weights — the simple-weights estimate reuses the same fitted random
# forests without refitting. Only the benchmark sees outcomes for all three
# randomized waves. Both estimators use the same whole-mandal bootstrap draws.
#
# Runs twice:
#   full        — all villages in the analysis sample
#   nospillover — restricted to villages not flagged by the 20 km spillover rule
#
# Output: data/interim/smartcards/empirical/{full,nospillover}/{Y_var}.Rds
# =============================================================================

rm(list = ls())

suppressPackageStartupMessages({
  library(dplyr)
  library(data.table)
  library(parallel)
  library(fixest)
})
for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(f)

# Allow small test runs with separate inputs and output directories.
settings <- getOption("smartcards.empirical.settings", list())
input_csv <- settings$input_csv %||% "data/clean/smartcards/data.csv"
interim_dir <- settings$interim_dir %||% "data/interim/smartcards/empirical"
Y_vars <- c("Ycons", "Ylowinc", "Ymidinc")
B      <- settings$B %||% 1000L
cores  <- settings$num.threads %||% max(1L, min(detectCores() - 1L, 100L), na.rm = TRUE)
seed   <- 42L


# =============================================================================
# Estimation
# =============================================================================

run_benchmark <- function(Y_var, df, B, seed) {
  # The oracle observes village outcomes in the treated, buffer and late waves.
  # Keep full row indices so RSV and OLS resample exactly the same mandals.
  experimental <- df$S %in% c("e", "both")
  D <- df$D
  Y <- df[[Y_var]]
  if (!all(Y[experimental] %in% 0:1) || !setequal(D[experimental], 0:1)) {
    stop("The benchmark requires unmasked ", Y_var, " and both experimental arms.")
  }
  bench_data <- data.frame(D = D, clusters = df$clusters)
  bench_data[[Y_var]] <- Y
  # Avoid serializing the entire imagery data through fixest's call environment.
  fit <- feols(as.formula(paste0(Y_var, " ~ D")),
               data = bench_data[experimental, , drop = FALSE],
               cluster = ~clusters, notes = FALSE, lean = TRUE)

  # With binary D and an intercept, the OLS slope is the difference in means.
  plan <- .bootstrap_resampling_plan(nrow(df), df$clusters)
  draws <- vapply(seq_len(B), function(b) {
    set.seed(seed + b)
    rows <- .draw_bootstrap_rows(plan)
    i <- rows[experimental[rows]]
    mean(Y[i[D[i] == 1]]) - mean(Y[i[D[i] == 0]])
  }, numeric(1))
  list(fit = fit, draws = draws)
}

run_outcome <- function(Y_var, df) {
  # Keep df unmasked for the oracle. RSV sees Y only for buffer and non-study
  # villages, and sees D only for villages in the three randomized waves.
  benchmark <- run_benchmark(Y_var, df, B, seed)
  Y        <- if_else(df$S %in% c("both", "o"), df[[Y_var]], NA_real_)
  y_levels <- sort(unique(na.omit(Y)))
  yK       <- y_levels[1]   # reference outcome level (dropped from multiclass model)
  D        <- df$D
  R        <- df %>% select(starts_with("luminosity_"), starts_with("satellite_"))
  S_e      <- !is.na(D) & (rowSums(is.na(R)) == 0)
  S_o      <- !is.na(Y) & (rowSums(is.na(R)) == 0)
  clusters <- df$clusters   # geographic clusters for cluster-robust bootstrap

  # Fit RSV (efficient + naive weights; stores predictions in fit$data)
  rf_spec <- list(model = "rf", num.trees = settings$num.trees %||% 1000L,
                  min.node.size = 20, max.depth = 10, verbose = FALSE)
  models  <- list(Y = rf_spec, D = rf_spec, S_e = rf_spec, S_o = rf_spec)
  fit <- rsv(Y = Y, D = D, S_e = S_e, S_o = S_o, R = R,
             y_levels = y_levels, yK = yK, models = models,
             seed = seed, num.threads = cores)

  # Score bootstrap for RSV (draws stored in fit$bootstrap$tau_draws)
  fit <- add_se(fit, clusters = clusters, method = "score_bootstrap",
                B = B, seed = seed, num.threads = cores)

  bench_coef <- coef(benchmark$fit)[["D"]]
  bench_se <- sd(benchmark$draws, na.rm = TRUE)
  diff_se  <- sd(benchmark$draws - fit$bootstrap$tau_draws, na.rm = TRUE)

  result <- data.frame(
    Y_var             = Y_var,
    rsv_coef          = fit$coefficients,
    rsv_se            = fit$se,
    denom_coef        = fit$relevance,
    denom_se          = fit$relevance_se,
    simple_coef       = fit$coefficients_naive,
    simple_se         = fit$se_naive,
    simple_denom_coef = fit$relevance_naive,
    simple_denom_se   = fit$relevance_naive_se,
    bench_coef        = bench_coef,
    bench_se          = bench_se,
    diff_coef         = bench_coef - fit$coefficients,
    diff_se           = diff_se,
    B                 = B
  )

  list(fit = fit, fit_benchmark = benchmark$fit, result = result)
}


data <- fread(input_csv) %>%
  mutate(
    S = case_when(
      wave == "Experimental: Treated (2010)"   ~ "e",
      wave == "Experimental: Untreated (2011)" ~ "both",
      wave == "Experimental: Untreated (2012)" ~ "e",
      wave == "Observational (N/A)"            ~ "o"
    ),
    D = if_else(S %in% c("both", "e"), D, NA_real_)
  ) %>%
  filter(!is.na(S))

# Main estimates on the full analysis sample
out_dir <- file.path(interim_dir, "full")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
results <- list()
for (Y_var in Y_vars) {
  out_path         <- file.path(out_dir, paste0(Y_var, ".Rds"))
  results[[Y_var]] <- run_outcome(Y_var, df = data)
  saveRDS(results[[Y_var]], out_path)
  cat(sprintf("Saved: %s\n", out_path))
}

# Robustness: exclude villages within 20 km of a treated unit (spillover check)
out_dir <- file.path(interim_dir, "nospillover")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

data_nospillover <- data %>%
  filter(spillover_20km == FALSE)

results <- list()
for (Y_var in Y_vars) {
  out_path         <- file.path(out_dir, paste0(Y_var, ".Rds"))
  results[[Y_var]] <- run_outcome(Y_var, df = data_nospillover)
  saveRDS(results[[Y_var]], out_path)
  cat(sprintf("Saved: %s\n", out_path))
}
