
library("data.table")
library("Matrix")
source("R/01_tidy_functions.R")



# BTD ---------------------------------------------------------------------

cat("\nEstimating BTD from FBS.\n")

# Read file
fbs <- readRDS("data/fbs.rds")
years <- 1997:2017

# Cast import and export columns
fbs_imp <- data.table::dcast(fbs[year %in% years, c("area_code", "year", "com_code", "imports")],
  year + com_code ~ area_code, value.var = "imports", fun.aggregate = na_sum,
  fill = 0)
fbs_exp <- data.table::dcast(fbs[year %in% years, c("area_code", "year", "com_code", "exports")],
  year + com_code ~ area_code, value.var = "exports", fun.aggregate = na_sum,
  fill = 0)

rm(fbs); gc()

# Check equivalence of year, com_code and areas.
stopifnot(all(fbs_exp[, c(1, 2)] == fbs_imp[, c(1, 2)]),
  all(names(fbs_exp) == names(fbs_imp)))
fbs_ids <- fbs_imp[, c("year", "com_code")]

# Use the Matrix package for efficient operations
fbs_imp <- as(fbs_imp[, c(-1, -2)], "Matrix")
fbs_exp <- as(fbs_exp[, c(-1, -2)], "Matrix")


spread_trade <- function(x, split_matr, inp_matr) {
  split_matr[, x] <- 0 # No internal "exports" / "imports"
  split_sums <- rowSums(split_matr, na.rm = TRUE)
  split_sums <- ifelse(split_sums == 0, NA, split_sums) # Avoid NaN
  split_matr / split_sums * inp_matr[, x]
}

build_estimates <- function(name, list, ids, kick_0 = TRUE) {
  x <- list[[name]]
  out <- melt(cbind(ids, as.matrix(x)),
              id.vars = c("year", "com_code"), na.rm = TRUE,
              variable.name = "area_code", variable.factor = FALSE)
  if(nrow(out) == 0) {return(NULL)}
  # Make sure encoding is right, to reduce memory load
  out[, `:=`(year = as.integer(year), com_code = as.character(com_code),
    area_code = as.integer(area_code), inp_code = as.integer(name))]
  # Consider not carrying over 0 values
  if(kick_0) {out[value != 0, ]} else{out}
}


cat("\nPreparing to estimate trade shares.\n")

# Spread exports according to import shares
est_exp <- lapply(colnames(fbs_imp), spread_trade, fbs_imp, fbs_exp)
names(est_exp) <- colnames(fbs_imp)
est_exp <- lapply(colnames(fbs_imp), build_estimates, est_exp, fbs_ids)
est_exp <- rbindlist(est_exp)
est_exp <- est_exp[, .(year, com_code,
  to_code = area_code, from_code = inp_code, exp_spread = value)]

# Spread imports according to export shares
est_imp <- lapply(colnames(fbs_exp), spread_trade, fbs_exp, fbs_imp)
names(est_imp) <- colnames(fbs_exp)
est_imp <- lapply(colnames(fbs_exp), build_estimates, est_imp, fbs_ids)
est_imp <- rbindlist(est_imp)
est_imp <- est_imp[, .(year, com_code,
  from_code = area_code, to_code = inp_code, imp_spread = value)]

rm(fbs_exp, fbs_imp, fbs_ids); gc()

# Merge import-share and export-share based estimates
btd_est <- merge(est_exp, est_imp,
  by = c("year", "com_code", "from_code", "to_code"), all = TRUE)

rm(est_exp, est_imp); gc()

# Average the estimates - note that 0 estimates may be considered NA
btd_est[, `:=`(value = na_sum(imp_spread, exp_spread) / 2,
  exp_spread = NULL, imp_spread = NULL)]


# Store result ------------------------------------------------------------

saveRDS(btd_est, "data/btd_est.rds")

