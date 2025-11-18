
library("data.table")
library("Matrix")
source("R/01_tidy_functions.R")

regions <- fread("inst/regions.csv")
regions <- regions[forbio==TRUE]
items <- fread("inst/items.csv")
years <- 1995:2023


# BTD ---------------------------------------------------------------------

btd <- readRDS("data/btd_bal.rds")
fbs <- readRDS("data/fbs_bal.rds")

areas <- regions$area_code
items <- sort(unique(fbs$com_code))
n <- length(areas)


# Prepare reallocation of re-exports --------------------------------------

fbs[, dom_use := dom_supply]
fbs[, total_use := total_supply]

# Create a structure to map importers to exporters per item (+ targets)
mapping_templ <- data.table(
  from_code = rep(areas, each = length(areas), times = length(items)),
  to_code = rep(areas, times = length(areas) * length(items)),
  com_code = rep(items, each = length(areas) ^ 2))

area_index <- setNames(seq_along(areas), areas)

# Fill this structure per year btd values
# Then do re-export reallocation via the Leontief inverse for each item
btd_final <- vector("list", length(years))
sup_shares <- vector("list", length(years))
names(btd_final) <- names(sup_shares) <- years

for(i in seq_along(years)) {
  y <- years[i]
  cat("Calculating year ", y, ".\n", sep = "")
  
  # Add BTD values to the template
  mapping <- merge(mapping_templ,
                   btd[year == y, c("from_code", "to_code", "com_code", "value")],
                   by = c("from_code", "to_code", "com_code"), all.x = TRUE)

  # Eliminate NA values
  mapping[is.na(value), value := 0]

  # Restructure in a list with matrices per item
  mapping_reex <- lapply(
    split(mapping, by = "com_code", keep.by = FALSE),
    function(x) {
      out <- data.table::dcast(x, from_code ~ to_code,
                               fun.aggregate = sum, value.var = "value")[, -"from_code"]
      as(out, "Matrix")})
  
  mapping_shares <- copy(mapping_reex)

  # Slice fbs once for the year
  fbs_slice <- fbs[year == y, .(area_code, com_code, dom_supply, dom_use, total_supply)]
  setkey(fbs_slice, com_code, area_code)
  
  # Run re-export reallocation per item
  for(j in items) {
    
    data_item <- fbs_slice[.(j, areas)]
    
    # domestic supply vector (same order as 'areas' because `data` was merged by area_code)
    DS <- pmax(0, data_item$dom_supply)
    DS[is.na(DS)] <- 0
    
    # total supply vector (same order as 'areas' because `data` was merged by area_code)
    TS <- pmax(0, data_item$total_supply)
    TS[is.na(TS)] <- 0
    
    # domestic use vector (same order as 'areas' because `data` was merged by area_code)
    DU <- pmax(0, data_item$dom_use)
    DU[is.na(DU)] <- 0
    
    # bilateral trade matrix
    mat <- mapping_reex[[j]]
    
    # convert into CsparseMatrix
    T <- as(mat, "CsparseMatrix")
    
    # n <- length(areas)
    
    if (na_sum(mat) == 0) { final_result <- T + Diagonal(x = DU)
    } else {
      
      A <- sweep(T, 1, TS, FUN = "/")
      A[is.na(A)] <- 0
      A[!is.finite(A)] <- 0
      
      # Solve linear system: X = (I - A)^(-1) %*% DS
      I <- Diagonal(n)
      # Try regular solve, fallback to generalized inverse if singular
      L <- tryCatch(solve(I - A),
                    error = function(e) MASS::ginv(as.matrix(I - A)))
      
      # Allocate exports proportionally to total domestic use
      F <- L * DS
      F[F < 0] <- 0
      
      # Final bilateral flows: re-scale X to domestic supply
      col_sums <- colSums(F)
      S <- t(t(F) / col_sums)
      final_result <- t(t(S) * DU)
      
      # final numeric matrix (rounded), keep sparse
      final_result <- round(as.matrix(final_result))
      final_result[is.na(final_result)] <- 0
      final_result <- Matrix::Matrix(final_result, sparse = TRUE)
      S[is.na(S)] <- 0
      S <- Matrix::Matrix(S, sparse = TRUE)
    }
    
    mapping_reex[[j]] <- final_result
    mapping_shares[[j]] <- S
    
  }
  
  btd_final[[i]] <- mapping_reex
  sup_shares[[i]] <- mapping_shares
  
}

saveRDS(sup_shares, "data/sup_shares_list.rds")


# melt all btd matrices into one data.table
btd_final <- lapply(names(btd_final), function(y) {
  lst <- btd_final[[y]]
  lapply(names(lst), function(name) {
    out <- lst[[name]]
    colnames(out) <- areas
    out <- data.table(from_code = areas, as.matrix(out))
    out <- melt(out, id.vars = "from_code",
                variable.name = "to_code", variable.factor = FALSE)
    out[, year := as.integer(y)]           # use the outer list name
    out[, com_code := name]   # add com_code
    out[, to_code := as.integer(to_code)]
    out
  }) |> rbindlist()
}) |> rbindlist()


# melt all supply share matrices into one data.table
sup_shares <- lapply(names(sup_shares), function(y) {
  lst <- sup_shares[[y]]
  lapply(names(lst), function(name) {
    out <- lst[[name]]
    colnames(out) <- areas
    out <- data.table(from_code = areas, as.matrix(out))
    out <- melt(out, id.vars = "from_code",
                variable.name = "to_code", variable.factor = FALSE)
    out[, year := as.integer(y)]           # use the outer list name
    out[, com_code := name]   # add item_code
    out[, to_code := as.integer(to_code)]
    out
  }) |> rbindlist()
}) |> rbindlist()


# Remove negative values
btd_final[, value := pmax(0, value)]
sup_shares[, value := pmax(0, value)]


# Store the balanced sheets -----------------------------------------------
saveRDS(btd_final, "data/btd_final.rds")
saveRDS(sup_shares, "data/sup_shares.rds")



#     data <- merge(data.table(area_code = areas),
#                   fbs[year==y & com_code==j,
#                       .(area_code, production, dom_use, total_use, dom_share = production / total_use)],
#                   by = "area_code", all = TRUE)
#     data[is.na(dom_use), dom_use := 0]
#     data[is.na(total_use), total_use := 0]
#     data[is.na(dom_share), dom_share := 0]
# 
#     denom <- data$total_use
#     denom[denom == 0] <- 1
#     mat <- mapping_reex[[j]]
#     mat <- t(t(mat) / denom)
#     mat <- diag(nrow(mat)) - mat
#     mat <- solve(mat)
#     mat <- mat * data$dom_share
#     mat <- t(t(mat) * data$dom_use)
# 
#     mapping_reex[[j]] <- mat
#   }
# 
#   btd_final[[i]] <- lapply(names(mapping_reex), function(name) {
#     out <- mapping_reex[[name]]
#     colnames(out) <- areas
#     out <- data.table(from_code = areas, as.matrix(out))
#     out <- melt(out, id.vars = c("from_code"), variable.name = "to_code", variable.factor = FALSE)
#     out[, .(year = y, com_code = name,
#             from_code = as.integer(from_code), to_code = as.integer(to_code), value)]
#   })
# 
#   cat("Calculated year ", y, ".\n", sep = "")
# }
# 
# # One datatable per year
# btd_final <- lapply(btd_final, rbindlist)
# # One datatable
# btd_final <- rbindlist(btd_final)
# 
# 
# # Store the balanced sheets -----------------------------------------------
# saveRDS(btd_final, "data/btd_final.rds")
