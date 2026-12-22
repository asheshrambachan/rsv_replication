# First source code/smartcards/01_data_construction/05_baseline_covariates.R.
# By default fit the original no-X benchmark and three separate adjustments.
# Restrict to selected runs with options(rsv.secondary.x.runs = c("district")).
# Use rsv.secondary.consumption.settings for forest and bootstrap settings.
# Short runs go in separate folders so they cannot replace default results.
# To rebuild only the paired report from completed default checkpoints, run
# source("code/smartcards/05_figures/12_consumption_covariates.R").
local({
  settings <- getOption("rsv.secondary.consumption.settings")
  on.exit(options(rsv.secondary.consumption.settings = settings))
  if (is.null(settings)) settings <- list()
  cfg <- utils::modifyList(list(num.trees = 1000L, B = 1000L, seed = 42L,
                                level = .9, bins = 4L), settings)
  stopifnot(cfg$bins == 4L)
  covars <- as.data.frame(data.table::fread("data/clean/smartcards/baseline_covariates/covariates.csv"))
  choices <- list(none = character(), district = "district", density = "density_2001_high",
    banking = "mandal_banking_2001_high", village_bank = "village_bank_2001",
    population = "population_2001_high", paved = "mandal_paved_2001_high",
    density_banking = c("density_2001_high", "mandal_banking_2001_high"))
  labels <- c(none = "None", district = "district", density = "2001 village population density",
    banking = "2001 mandal banking coverage", village_bank = "2001 village banking facility",
    population = "2001 village population", paved = "2001 mandal paved road coverage",
    density_banking = "2001 village density and mandal banking coverage")
  runs <- getOption("rsv.secondary.x.runs", c("none", "district", "density", "banking"))
  if (!length(runs) || !all(runs %in% names(choices))) stop("Unknown or empty selection of X runs.")
  folder <- if (cfg$num.trees == 1000 && cfg$B == 1000 && cfg$seed == 42 && cfg$level == .9) "" else
    sprintf("trees%d_B%d_seed%d_level%g_", cfg$num.trees, cfg$B, cfg$seed, cfg$level)
  for (name in runs) {
    cat("\nRunning", name, "\n")
    fields <- choices[[name]]
    cfg$covariates <- if (length(fields)) covars[c("shrid2", fields)]
    cfg$x_label <- labels[[name]]
    cfg$output_dir <- file.path("figures/smartcards/discrete_consumption_x", paste0(folder, name))
    cfg$checkpoint_dir <- file.path("data/interim/smartcards/empirical_discrete_consumption_x",
                                     paste0(folder, name))
    options(rsv.secondary.consumption.settings = cfg)
    source("tests/secondary_discrete_consumption_experiment.R", local = new.env())
    gc()
  }
  if (!nzchar(folder) && "none" %in% runs && length(runs) > 1L) {
    source("code/smartcards/05_figures/12_consumption_covariates.R", local = TRUE)
  }
})
