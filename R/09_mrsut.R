
library("data.table")
library("Matrix")
library("parallel")
library("future.apply")
source("R/01_tidy_functions.R")

regions <- fread("inst/regions.csv")

sup <- readRDS("data/sup_final.rds")
btd <- readRDS("data/btd_final.rds")
use <- readRDS("data/use_final.rds")
use_fd <- readRDS("data/use_fd_final.rds")

years <- seq(1995, 2024)
areas <- sort(regions$area_code[regions$forbio==T])
processes <- sort(unique(sup$proc_code))
commodities <- sort(unique(sup$com_code))[1:23]
items <- fread("inst/items.csv")[1:23]



# Supply ------------------------------

# Template to always get full tables
template <- data.table(expand.grid(
  proc_code = processes, com_code = commodities, stringsAsFactors = FALSE))
setkey(template, proc_code, com_code)

# List with block-diagonal supply matrices, per year
mr_sup <- mclapply(years, function(x) {

  matrices <- lapply(areas, function(y, sup_y) {
    # Get supply for area y and merge with the template
    sup_x <- sup_y[area_code == y, .(proc_code, com_code, production)]
    out <- if(nrow(sup_x) == 0) {
      template[, .(proc_code, com_code, production = 0)]
    } else {merge(template, sup_x, all.x = TRUE)}

    # Cast the datatable to convert into a matrix
    out <- tryCatch(data.table::dcast(out, proc_code ~ com_code,
                                      value.var = "production", fun.aggregate = sum, na.rm = TRUE, fill = 0),
                    error = function(e) {stop("Issue at ", x, "-", y, ": ", e)})

    # Return a (sparse) matrix of supply for region y and year x
    return(Matrix(data.matrix(out[, c(-1)]), sparse = TRUE,
                  dimnames = list(out$proc_code, colnames(out)[-1])))

  }, sup_y = sup[year == x, .(area_code, proc_code, com_code, production)])

  # Return a block-diagonal matrix with all countries for year x
  return(bdiag(matrices))
}, mc.cores = detectCores() - 2)

names(mr_sup) <- years

saveRDS(mr_sup, "/mnt/nfs_fineprint/tmp/forbio/mr_sup.rds")


# Convert Supply matrix to tonnes of Carbon -------------------------------------
# in order to allocate process inputs to outputs proportional to their C weight
cf <- fread("inst/cf_carbon_tidy.csv")
cf <- unique(cf[subcom_code=="", .(area_code, area, com_code, item, year, unit, cf)])
# fill gaps with average value
cf[is.na(cf), cf := 0.24]

# Calculate global averages per com_code (and year if applicable)
cf_global <- cf[, .(cf_global = mean(cf, na.rm = TRUE)), by = .(com_code, year)]

# Join Country-Specific CF (where year matches)
sup[cf[!is.na(year)], cf_final := i.cf, on = .(area_code, com_code, year)]
# Fill remaining with Country-General CF (where year is NA in cf)
sup[cf[is.na(year)], cf_final := fcoalesce(cf_final, i.cf), on = .(area_code, com_code)]
# Fill remaining with Global Average (matching year)
sup[cf_global[!is.na(year)], cf_final := fcoalesce(cf_final, i.cf_global), on = .(com_code, year)]
# Final Fallback: average value of 0.24 where no value available
sup[is.na(cf_final), cf_final := 0.24]
# Convert production into tonnes of Carbon
sup[, production := production * cf_final]
sup[, cf_final := NULL]


# List with block-diagonal supply matrices, per year
mr_sup <- mclapply(years, function(x) {
  
  matrices <- lapply(areas, function(y, sup_y) {
    # Get supply for area y and merge with the template
    sup_x <- sup_y[area_code == y, .(proc_code, com_code, production)]
    out <- if(nrow(sup_x) == 0) {
      template[, .(proc_code, com_code, production = 0)]
    } else {merge(template, sup_x, all.x = TRUE)}
    
    # Cast the datatable to convert into a matrix
    out <- tryCatch(data.table::dcast(out, proc_code ~ com_code,
                                      value.var = "production", fun.aggregate = sum, na.rm = TRUE, fill = 0),
                    error = function(e) {stop("Issue at ", x, "-", y, ": ", e)})
    
    # Return a (sparse) matrix of supply for region y and year x
    return(Matrix(data.matrix(out[, c(-1)]), sparse = TRUE,
                  dimnames = list(out$proc_code, colnames(out)[-1])))
    
  }, sup_y = sup[year == x, .(area_code, proc_code, com_code, production)])
  
  # Return a block-diagonal matrix with all countries for year x
  return(bdiag(matrices))
}, mc.cores = detectCores() - 2)

names(mr_sup) <- years

saveRDS(mr_sup, "/mnt/nfs_fineprint/tmp/forbio/mr_sup_c.rds")


# Bilateral supply shares ------------------------------

# Template to always get full tables
template <- data.table(expand.grid(
  from_code = areas, to_code = areas,
  com_code = commodities, stringsAsFactors = FALSE))
setkey(template, from_code, com_code, to_code)

# Yearly list of BTD in matrix format
# Note that btd_final includes not only re-export adjusted bilateral trade flows,
# but also domestic production for domestic use, i.e. it gives the sources
# (domestic and imported) of each country's domestic use of any item.
btd_cast <- mclapply(years, function(x, btd_x) {
  # Cast to convert to matrix
  out <- data.table::dcast(merge(template,
                                 btd_x[year == x, .(from_code, to_code, com_code, value)],
                                 by = c("from_code", "to_code", "com_code"), all.x = TRUE),
                           to_code + com_code ~ from_code,
                           value.var = "value", fun.aggregate = sum, na.rm = TRUE, fill = 0)

  return(Matrix(data.matrix(out[, c(-1, -2)]), sparse = TRUE,
                dimnames = list(paste0(out$to_code, "-", out$com_code),
                                colnames(out)[c(-1, -2)])))

}, btd_x = btd[, .(year, from_code, to_code, com_code, value)], mc.cores = detectCores() - 2)

names(btd_cast) <- years


# # Get commodities and their positions from total supply for domestic use
# comms <- gsub("(^[0-9]+)-(c[0-9]+)", "\\2", rownames(btd_cast[[1]]))
# is <- as.numeric(vapply(unique(comms), function(x) {which(comms == x)},
#   numeric(length(unique(areas)))))
# js <- rep(seq(unique(comms)), each = length(unique(areas)))
# # Matrix used to aggregate over commodities
# agg <- Matrix::sparseMatrix(i = is, j = js)
# 
# # Build supply shares, per year
# supply_shares <- lapply(btd_cast, function(x, agg, js) {
#   # x_agg <- colSums(crossprod(x, agg)) # Aggregate total supply (all countries)
#   x_agg <- crossprod(x, agg) # Aggregate total supply (per country)
#   denom <- data.table(as.matrix(t(x_agg)))
#   # Calculate shares (per country)
#   out <- as.matrix(x / as.matrix(denom[rep(seq(length(commodities)), length(areas)), ]))
#   out[!is.finite(out)] <- 0 # See Issue #75
# 
#   return(as(out, "Matrix"))
# }, agg = agg, js = js)


# Build use shares, per year
use_shares <- mclapply(btd_cast, function(x) {
  rs <- rowSums(x)
  rs[rs == 0] <- 1  
  # normalize each row
  shares <- x / rs
  
  # reshape shares from target-country * product (Ct–P) × source-country (Cs) to Cs-P × Ct
  n_ctry <- length(areas)
  n_prod <- length(commodities)
  
  mat <- matrix(0, nrow = n_ctry * n_prod, ncol = n_ctry)
  
  for (co in seq_len(n_ctry)) {
    v <- as.numeric(shares[, co])
    M <- matrix(v, nrow = n_ctry, ncol = n_prod, byrow = TRUE) # R × P
    block <- t(M)  # P × R
    rows <- ((co - 1) * n_prod + 1):(co * n_prod)
    mat[rows, ] <- block
  }
  
  return(as(mat, "Matrix"))
}, mc.cores = detectCores() - 2)



# Use ------------------------------------

# Template to always get full tables
template <- data.table(expand.grid(
  area_code = areas, proc_code = processes, com_code = commodities,
  stringsAsFactors = FALSE))
setkey(template, area_code, proc_code, com_code)

# List with use matrices, per year
use_cast <- mclapply(years, function(x, use_x) {
  # Cast use to convert to a matrix
  out <- data.table::dcast(merge(template[, .(area_code, proc_code, com_code)],
    use_x[year == x, .(area_code, proc_code, com_code, use)],
    by = c("area_code", "proc_code", "com_code"), all.x = TRUE),
    com_code ~ area_code + proc_code,
    value.var = "use", fun.aggregate = sum, na.rm = TRUE, fill = 0)

  return(Matrix(data.matrix(out[, c(-1)]), sparse = TRUE,
    dimnames = list(out$com_code, colnames(out)[-1])))

}, use_x = use[, .(year, area_code, proc_code, com_code, use)], mc.cores = detectCores() - 2)

# # Apply supply shares to the use matrix
# mr_use <- mapply(function(x, y) {
#   # Repeat use values, then adapted according to shares
#   mr_x <- x[rep(seq_along(commodities), length(areas)), ]
#   n_proc <- length(processes)
# 
#   for(j in seq_along(areas)) { # Per country j
#     mr_x[, seq(1 + (j - 1) * n_proc, j * n_proc)] <-
#       mr_x[, seq(1 + (j - 1) * n_proc, j * n_proc)] * y[, j]
#   }
# 
#   return(mr_x)
# }, use_cast, supply_shares)


# Apply supply shares to the use matrix
mr_use <- mcmapply(function(x, y) {
  # dimensions
  C <- nrow(x)      # number of commodities
  RP <- ncol(x)     # regions * processes
  RC <- nrow(y)     # regions * commodities
  R  <- ncol(y)     # number of regions
  P  <- RP / R      # processes
  
  # Expand x and y to dimension (R * C) × (R * P) = 5060 × 4620
  
  # Expand x: replicate each commodity row for each region
  # dim(x) = C × (R * P) = 23 × 4620
  X_expanded <- kronecker(Matrix::Matrix(1, R, 1), x)
  
  # Expand y: replicate supply shares for each process
  # dim(y) = (R * C) × R = 5060 × 220
  Y_expanded <- kronecker(y, Matrix::Matrix(1, 1, P))
  Y_expanded <- Y_expanded[, order(rep(1:ncol(y), each = P))]
  
  # Multiply elementwise
  result <- Y_expanded * X_expanded
  
  return(result)
}, use_cast, use_shares, mc.cores = detectCores() - 2)


names(mr_use) <- years
saveRDS(mr_use, "/mnt/nfs_fineprint/tmp/forbio/mr_use.rds")


# Final Demand -----------------------------

# move negatives to a balancing element
# use_fd[, `:=`(balancing = pmin(material_use, 0), material_use = pmax(material_use, 0))]
balancing <- use_fd[material_use < 0]
use_fd[, `:=`(material_use = pmax(material_use, 0))]

# Template to always get full tables
template <- data.table(expand.grid(
  area_code = areas, com_code = commodities,
  # variable = c("material_use", "energy_use", "balancing"),
  variable = c("material_use", "energy_use"),
  stringsAsFactors = FALSE))
setkey(template, area_code, com_code, variable)

use_fd <- melt(use_fd[, .(year, area_code, com_code,
  # material_use, energy_use, balancing)],
  material_use, energy_use)],
  id.vars = c("year", "area_code", "com_code"))

# List with final use matrices, per year
use_fd_cast <- mclapply(years, function(x, use_fd_x) {
  # Cast final use to convert to a matrix
  out <- data.table::dcast(merge(template[, .(area_code, com_code, variable)],
    use_fd_x[year == x, .(area_code, com_code, variable, value)],
    by = c("area_code", "com_code", "variable"), all.x = TRUE),
    com_code ~ area_code + variable,
    value.var = "value", fun.aggregate = sum, na.rm = TRUE, fill = 0)
  
  # Make sure the columns are sorted correctly 
  cols <- colnames(out)[-1]
  area_codes <- sort(unique(template$area_code))
  ordered_cols <- c("com_code",
                    unlist(lapply(area_codes, function(ac) {
                      # paste0(ac, c("_material_use", "_energy_use", "_balancing"))
                      paste0(ac, c("_material_use", "_energy_use"))
                    })))
  ordered_cols <- ordered_cols[ordered_cols %in% colnames(out)]
  out <- out[, ..ordered_cols]

  Matrix(data.matrix(out[, -1]), sparse = TRUE,
    dimnames = list(out$com_code, colnames(out)[-1]))
}, use_fd[, .(year, area_code, com_code, variable, value)], mc.cores = 6)

# # Apply supply shares to the final use matrix
# mr_use_fd <- mapply(function(x, y) {
#   mr_x <- x[rep(seq_along(commodities), length(areas)), ]
#   n_var <- length(unique(use_fd[,variable]))
#   for(j in seq_along(areas)) { # Could do this vectorised
#     mr_x[, seq(1 + (j - 1) * n_var, j * n_var)] <-
#       mr_x[, seq(1 + (j - 1) * n_var, j * n_var)] * y[, j]
#   }
#   return(mr_x)
# }, use_fd_cast, supply_shares)


# Apply use shares to the use_fd matrix
mr_use_fd <- mcmapply(function(x, y) {
  # dimensions
  C  <- nrow(x)     # number of commodities
  RD <- ncol(x)     # regions * final demand categories
  RC <- nrow(y)     # regions * commodities
  R  <- ncol(y)     # number of regions
  D  <- RD / R      # final demand categories
  
  # Expand x and y to dimension (R * C) × (R * FD) = 5280 × 440
  
  # Expand x: replicate each commodity row for each region
  # dim(x) = C × (R * D) = 23 × 440
  X_expanded <- kronecker(Matrix::Matrix(1, R, 1), x)
  
  # Expand y: replicate supply shares for each process
  # dim(y) = (R * C) × R = 5280 × 220
  Y_expanded <- kronecker(y, Matrix::Matrix(1, 1, D))
  Y_expanded <- Y_expanded[, order(rep(1:ncol(y), each = D))]
  
  # Multiply elementwise
  result <- Y_expanded * X_expanded
  
  colnames(result) <- colnames(x)
  
  return(result)
}, use_fd_cast, use_shares, mc.cores = detectCores() - 2)


mr_use_fd <- lapply(mr_use_fd, round)
names(mr_use_fd) <- years

saveRDS(mr_use_fd, "/mnt/nfs_fineprint/tmp/forbio/Y.rds")
saveRDS(balancing, "/mnt/nfs_fineprint/tmp/forbio/balancing.rds")
