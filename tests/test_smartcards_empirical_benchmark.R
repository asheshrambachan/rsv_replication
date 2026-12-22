# Run from the repository root. The fixture and all six fits live in a tempdir.
local({
  tmp <- tempfile("smartcards-benchmark-")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  old <- options(smartcards.empirical.settings = list(
    input_csv = file.path(tmp, "data.csv"), interim_dir = tmp,
    B = 12L, num.trees = 20L, num.threads = 1L))
  on.exit(options(old), add = TRUE)

  set.seed(39)
  waves <- c("Experimental: Treated (2010)", "Experimental: Untreated (2011)",
             "Experimental: Untreated (2012)", "Observational (N/A)")
  mandal <- rep(1:64, each = 10)
  arm <- rep(1:4, each = 160)
  z <- rnorm(length(arm))
  outcome <- function() rbinom(length(z), 1, plogis(z + c(-1, 0, 1, 2)[arm]))
  fixture <- data.frame(wave = waves[arm], clusters = paste0("m", mandal),
    D = as.integer(arm == 1), spillover_20km = mandal %% 5 == 0,
    Ycons = outcome(), Ylowinc = outcome(), Ymidinc = outcome(),
    luminosity_1 = z, satellite_1 = rnorm(length(z)))
  data.table::fwrite(fixture, file.path(tmp, "data.csv"))
  env <- new.env(parent = globalenv())
  sys.source("code/smartcards/04_empirical/01_empirical.R", envir = env)

  for (sample in c("full", "nospillover")) {
    d <- if (sample == "full") fixture else fixture[!fixture$spillover_20km, ]
    exp_rows <- d$wave %in% waves[1:3]
    obs_rows <- d$wave %in% waves[c(2, 4)]
    for (y in c("Ycons", "Ylowinc", "Ymidinc")) {
      saved <- readRDS(file.path(tmp, sample, paste0(y, ".Rds")))
      rsv_data <- saved$fit$data
      stopifnot(identical(rsv_data$S_e, exp_rows), identical(rsv_data$S_o, obs_rows),
                all(is.na(rsv_data$D[!exp_rows])), all(is.na(rsv_data$Y[!obs_rows])),
                all(rsv_data$D[exp_rows] == d$D[exp_rows]),
                all(rsv_data$Y[obs_rows] == d[[y]][obs_rows]),
                nobs(saved$fit_benchmark) == sum(exp_rows))

      # Independent OLS check. Draw mandals from the entire sample, then
      # restrict to the experiment without dropping repeated villages.
      slope <- function(rows) {
        idx <- rows[exp_rows[rows]]
        coef(lm(reformulate("D", y), data = d[idx, ]))[["D"]]
      }
      ids <- unique(d$clusters)
      draws <- vapply(seq_len(12L), function(b) {
        set.seed(42L + b)
        sampled <- sample(ids, length(ids), replace = TRUE)
        slope(unlist(lapply(sampled, function(id) which(d$clusters == id))))
      }, numeric(1))
      ref <- slope(seq_len(nrow(d)))
      result <- saved$result
      stopifnot(abs(result$bench_coef - ref) < 1e-12,
                abs(result$bench_se - sd(draws)) < 1e-12,
                abs(result$diff_coef - (ref - result$rsv_coef)) < 1e-12,
                abs(result$diff_se - sd(draws - saved$fit$bootstrap$tau_draws)) < 1e-12)
    }
  }
  cat("PASS: masked RSV, unmasked experimental OLS and paired mandal draws for all six fits.\n")
})
