# Optional baseline covariates for discrete-X analyses. Source from the project
# root after creating the village data and the mandal crosswalk.
smartcards_baseline <- local({
  out <- "data/clean/smartcards/baseline_covariates"
  read_fields <- function(path, fields) {
    as.data.frame(haven::read_dta(file.path("data/raw/smartcards", path),
                                  col_select = tidyselect::all_of(fields)))
  }
  df <- as.data.frame(data.table::fread("data/clean/smartcards/data.csv",
    select = c("shrid2", "clusters")))
  key <- df$shrid2
  stopifnot(!anyNA(key), !anyDuplicated(key))
  align <- function(x, k, ids) {
    if (anyNA(x[[k]]) || anyDuplicated(x[[k]])) stop("Missing or duplicate source key ", k)
    x[match(ids, x[[k]]), , drop = FALSE]
  }
  census <- function(module, fields) {
    path <- sprintf("shrug-%s01-dta/pc01_%s_clean_shrid.dta", module, module)
    x <- read_fields(path, c("shrid2", paste0("pc01_", module, "_", fields)))
    x <- x[x$shrid2 %in% key, , drop = FALSE]
    names(x) <- c("shrid2", fields)
    align(x, "shrid2", key)
  }
  p <- census("pca", c("tot_p", "p_06", "p_lit", "p_sc", "p_st", "tot_work_p"))
  v <- census("vd", c("bank_fac", "app_pr"))
  # Sum constituent areas from the rural and urban Census keys before
  # computing density at the SHRUG level. Keep PCA population as the numerator.
  land <- do.call(rbind, lapply(c("r", "u"), function(type) {
    path <- sprintf("shrug_keys/shrug-pc-keys-dta/pc01%s_shrid_key.dta", type)
    x <- read_fields(path, c("shrid2", "pc01_land_area"))
    x[x$shrid2 %in% key, , drop = FALSE]
  }))
  area <- tapply(land$pc01_land_area, land$shrid2, function(x) {
    if (any(!is.finite(x) | x <= 0)) NA_real_ else sum(x)
  })
  area <- as.numeric(area[as.character(key)])
  cw <- align(as.data.frame(data.table::fread("data/clean/smartcards/mandal/mandal_crosswalk.csv",
    select = c("clusters", "district_name", "uniqueM"))), "clusters", df$clusters)
  if (anyNA(cw)) stop("Incomplete mandal crosswalk.")
  mandal <- align(read_fields(paste0("113012-V1/20141346_data/data/",
    "balance-for-ap-mandal-comparison-from-01-village-directory.dta"),
    c("uniqueM", "banking", "pavedRoad")), "uniqueM", cw$uniqueM)
  binary <- function(x) ifelse(x %in% 0:1, as.integer(x), NA_integer_)
  share <- function(x, n = 1) {
    x <- as.numeric(x)
    ifelse(is.finite(x) & is.finite(n) & n > 0 & x >= 0 & x <= n, x / n, NA_real_)
  }
  pop <- ifelse(is.finite(p$tot_p) & p$tot_p > 0, p$tot_p, NA_real_)
  z <- data.frame(shrid2 = key, district = cw$district_name,
    population_2001 = pop, land_km2_2001 = area, density_2001 = pop / area,
    literacy_2001 = share(p$p_lit, pop - p$p_06), sc_share_2001 = share(p$p_sc, pop),
    st_share_2001 = share(p$p_st, pop), worker_share_2001 = share(p$tot_work_p, pop),
    village_bank_2001 = binary(v$bank_fac), village_paved_2001 = binary(v$app_pr),
    mandal_banking_2001 = share(mandal$banking), mandal_paved_2001 = share(mandal$pavedRoad))
  # Fix cutoffs before any outcome or employment exclusions. Each mandal
  # enters its own median once. Village medians use all available village IDs.
  vars <- c("density_2001", "population_2001", "mandal_banking_2001", "mandal_paved_2001")
  thresholds <- do.call(rbind, lapply(vars, function(name) {
    is_mandal <- startsWith(name, "mandal_")
    x <- z[[name]]
    if (is_mandal) x <- x[!duplicated(df$clusters)]
    data.frame(variable = name, unit = if (is_mandal) "mandal" else "village",
               n = sum(is.finite(x)), median = median(x, na.rm = TRUE))
  }))
  for (i in seq_along(vars)) {
    z[[paste0(vars[i], "_high")]] <- as.integer(z[[vars[i]]] > thresholds$median[i])
  }
  coverage <- data.frame(variable = names(z), n = nrow(z),
    missing = vapply(z, function(x) sum(is.na(x)), integer(1)), row.names = NULL)
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  data.table::fwrite(z, file.path(out, "covariates.csv"))
  data.table::fwrite(coverage, file.path(out, "coverage.csv"))
  data.table::fwrite(thresholds, file.path(out, "thresholds.csv"))
  print(coverage, row.names = FALSE)
  print(thresholds, row.names = FALSE)
  z
})
