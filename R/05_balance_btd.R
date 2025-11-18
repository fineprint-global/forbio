
library("data.table")
library("Matrix")
library("mipfp")
library("future.apply")

source("R/01_tidy_functions.R")

years <- 1995:2023


# BTD ---------------------------------------------------------------------

btd <- readRDS("data/btd.rds")
btd_est <- readRDS("data/btd_est.rds")
fbs <- readRDS("data/fbs.rds")

areas <- sort(unique(c(btd$from_code,btd$to_code)))
items <- sort(unique(btd$com_code))


# Prepare for creating balanced BTD sheets --------------------------------

# Subset to only keep relevant units, years and items
btd <- btd[unit %in% c("t", "m3") & com_code %in% items &
             from_code %in% areas & to_code %in% areas, ]
btd[, `:=`(value = value_max, value_fao = NULL, value_baci = NULL, value_max = NULL)]
btd_est <- btd_est[year %in% years & com_code %in% items &
                     from_code %in% areas & to_code %in% areas, ]

# Get info on target trade from FBS
target <- fbs[year %in% years, c("year", "area_code", "com_code", "exports", "imports")]

# Create a structure to map importers to exporters per item (+ targets)
mapping_templ <- data.table(
  from_code = rep(areas, each = length(areas), times = length(items)),
  to_code = rep(areas, times = length(areas) * length(items)),
  com_code = rep(items, each = length(areas) ^ 2))
constr_templ <- data.table(
  area_code = rep(areas, each = length(items)),
  com_code = rep(items, times = length(areas)))

# Fill this structure per year with (1) btd values, (2) estimated values
# Then do some iterative proportional fitting to approximate target values
# Note that we loop this over years, so memory requirements can easily be
# reduced if necessary.
btd_bal <- vector("list", length(years))
names(btd_bal) <- as.character(years)

for(i in seq_along(years)) {
  y <- years[i]
  cat("Calculating year ", y, ".\n", sep = "")
  
  # Add BTD values to the template
  mapping <- merge(mapping_templ,
    btd[year == y, c("from_code", "to_code", "com_code", "value")],
    by = c("from_code", "to_code", "com_code"), all.x = TRUE)
  # Add estimates
  mapping <- merge(mapping,
    btd_est[year == y, .(from_code, to_code, com_code, val_est = value)],
    by = c("from_code", "to_code", "com_code"), all.x = TRUE)
  # Prepare target-constraints for RAS
  constraint <- merge(constr_templ,
    target[year == y, c("area_code", "com_code", "imports", "exports")],
    by = c("area_code", "com_code"), all.x = TRUE)
  # Balance imports and exports
  # Adjust constraints to have equal export and import numbers per item per year
  # This is very helpful for the iterative proportional fitting of bilateral trade data
  trade_bal <- constraint[, list(exp_t = sum(exports, na.rm = TRUE),
    imp_t = sum(imports, na.rm = TRUE)), by = c("com_code")]
  trade_bal <- trade_bal[, mean_t := (exp_t + imp_t) / 2]
  constraint <- merge(constraint, trade_bal,
    by = c("com_code"), all.x = TRUE)
  constraint[, `:=`(imports = imports / imp_t * mean_t,
                    exports = exports / exp_t * mean_t)]
  # Replace NA constraints with 0
  constraint[, `:=`(imports = ifelse(is.na(imports), 0, imports),
                    exports = ifelse(is.na(exports), 0, exports))]
  
  # Eliminate estimates where data exist
  mapping[, val_est := ifelse(is.na(value), val_est, NA)]
  # Calculate totals for values and estimates per importing country and item
  mapping[, `:=`(value_sum = na_sum(value), val_est_sum = na_sum(val_est)),
          by = c("to_code","com_code")]
  # Add import target
  mapping[, val_target := constraint$imports[match(paste(mapping$to_code, mapping$com_code),
                                                   paste(constraint$area_code, constraint$com_code))]]
  # Calculate import gap
  mapping[, gap := na_sum(val_target, -value_sum)]
  # Downscale import estimates in order not to exceed the total gap between reported exports and target values
  mapping[, val_est := ifelse(gap > 0, ifelse(gap < val_est_sum, val_est / val_est_sum * gap, val_est), NA)]

  # Assign estimates to value column with a weight of 10%
  mapping[, `:=`(
    value = ifelse(is.na(value), ifelse(is.na(val_est), 0, val_est * 0.05), value))]

  # start parallel processing
  plan(multicore, workers = parallel::detectCores() - 2)
  
  # Restructure in a list with matrices per item
  mapping_ras <- future_lapply(
    split(mapping, by = "com_code", keep.by = FALSE),
    function(x) {
      out <- data.table::dcast(
        x,
        from_code ~ to_code,
        fun.aggregate = sum,
        value.var = "value"
      )[, -"from_code"]
      as(out, "matrix")
    })

  # Run iterative proportional fitting per item
  results <- future_lapply(as.character(items), function(j) {
    
    # re-scale btd data to match constraints
    seed_matrix <- mapping_ras[[j]]
    
    if (sum(seed_matrix) == 0) {
      return(seed_matrix)
    }
    
    current_constraint <- constraint[com_code == j, .(V1 = round(exports), V2 = round(imports))]
    sum_V1 <- sum(current_constraint$V1)
    sum_V2 <- sum(current_constraint$V2)
    
    # Calculate the target total (average V1/V2)
    target_total <- (sum_V1 + sum_V2) / 2
    
    # Scale the seed matrix to the target total
    seed_matrix <- seed_matrix * (target_total / sum(seed_matrix))
    
    Ipfp(
      seed_matrix,
      target.list = list(1, 2),
      iter        = 100,
      tol.margins = 1e3,
      target.data = current_constraint
    )$x.hat
  })
  
  
  # assign results back to mapping_ras
  # for (k in seq_along(items)) {
  #   mapping_ras[[as.character(items[k])]] <- results[[k]]
  # }
  mapping_ras[as.character(items)] <- setNames(results, as.character(items)) # does the same as the for loop
  
  btd_bal[[i]] <- future_lapply(names(mapping_ras), function(name) {
    out <- mapping_ras[[name]]
    out <- data.table(from_code = colnames(out), as.matrix(out))
    out <- melt(out, id.vars = c("from_code"), variable.name = "to_code", variable.factor = FALSE)
    out[, .(
      year      = y,
      com_code = name,
      from_code = as.integer(from_code),
      to_code   = as.integer(to_code),
      value
    )]
  })
}

# One datatable per year
btd_bal <- lapply(btd_bal, rbindlist)
# One datatable
btd_bal <- rbindlist(btd_bal)

# Update imports and exports in FBS
imports <- btd_bal %>% group_by(year, com_code, area_code = to_code) %>% 
  summarise(value = na_sum(value))
exports <- btd_bal %>% group_by(year, com_code, area_code = from_code) %>% 
  summarise(value = na_sum(value))
fbs <- merge(fbs[year %in% years], imports, by = c("year", "com_code", "area_code"), all.x = TRUE)
fbs[!is.na(value), imports := value]
fbs[, value := NULL]
fbs <- merge(fbs, exports, by = c("year", "com_code", "area_code"), all.x = TRUE)
fbs[!is.na(value), exports := value]
fbs[, value := NULL]


# Store the balanced sheets -----------------------------------------------

saveRDS(btd_bal, "data/btd_bal.rds")
saveRDS(fbs, "data/fbs_trade_bal.rds")
