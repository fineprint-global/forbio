library(ggplot2)
library(data.table)
library("Matrix")

# Standard heatmaps ---------------------------------------------------------------------

#################################################################
# Plot heatmap of Z (country x country)
#################################################################

rm(list = ls()); gc()
agg <- function(x) { 
  x <- as.matrix(x) %*% sapply(unique(colnames(x)),"==",colnames(x)) 
  return(x) }

io_codes <- fread(file="/mnt/nfs_fineprint/tmp/forbio/io_codes.csv")
su_codes <- fread(file="/mnt/nfs_fineprint/tmp/forbio/su_codes.csv")

Z <- readRDS("/mnt/nfs_fineprint/tmp/forbio/Z.rds")

Z <- as.matrix(Z[["2017"]])
colnames(Z) <- sprintf("%03d", rep(1:220, each=23))
Z <- agg(Z)
Z <- t(Z)
colnames(Z) <- sprintf("%03d", rep(1:220, each=23))
Z <- agg(Z)
Z <- t(Z)
gc()

Z <- data.table(Z)

# Add rownames to the data frame as a column
Z <- cbind(data.table(rnames=sprintf("%03d", 1:220)), Z)

# melt data for ggplot to draw graphs
Z <- data.table::melt(Z)

Z$value[Z$value<1] <- 0

Z$rnames <- factor(Z$rnames, labels = 220:1, levels = Z$rnames[220:1])
levels(Z$variable) <- 1:220

p <- ggplot(Z, aes(variable, rnames)) + geom_tile(aes(fill = ifelse(is.infinite(log(value)), 0, log(value))), colour = "white") + 
  viridis::scale_fill_viridis(direction = -1) + xlab("") + ylab("") + labs(fill="log(Z)") +
  theme(text = element_text(size=8)) + scale_x_discrete(breaks = c(1,(1:22)*10), position = "top") + 
  scale_y_discrete(breaks = c(1,(1:22)*10))

ggsave(filename = "./output/heatmap_z.png", plot = p, dpi = 640)


#################################################################
# Plot heatmap of Z (product x product)
#################################################################

rm(list = ls()); gc()
agg <- function(x) { 
  x <- as.matrix(x) %*% sapply(unique(colnames(x)),"==",colnames(x)) 
  return(x) }

Z <- readRDS("/mnt/nfs_fineprint/tmp/forbio/Z.rds")

Z <- Z[["2017"]]
colnames(Z) <- sprintf("%03d", rep(1:23,220))
Z <- agg(Z)
Z <- t(Z)
colnames(Z) <- sprintf("%03d", rep(1:23,220))
Z <- agg(Z)
Z <- t(Z)
gc()

Z <- data.table(Z)

# Add rownames to the data frame as a column
Z <- cbind(data.table(rnames=sprintf("%03d", 1:23)),Z)

# melt data for ggplot to draw graphs
Z <- data.table::melt(Z)

Z$value[Z$value<1] <- 0

Z$rnames <- factor(Z$rnames, labels = 23:1, levels = Z$rnames[23:1])
levels(Z$variable) <- 1:23

p <- ggplot(Z, aes(variable, rnames)) + geom_tile(aes(fill = ifelse(is.infinite(log(value)), 0, log(value))), colour = "white") + 
  viridis::scale_fill_viridis(direction = -1) + xlab("") + ylab("") + labs(fill="log(Z)") +
  theme(text = element_text(size=8)) + scale_x_discrete(breaks = c(1,(1:23)), position = "top") + 
  scale_y_discrete(breaks = c(1,(1:23)))

ggsave(filename = "./output/heatmap_z_pxp.png", plot = p, dpi = 640)


#################################################################
# Plot heatmap of Y (country x country)
#################################################################

rm(list = ls()); gc()
agg <- function(x) { 
  x <- as.matrix(x) %*% sapply(unique(colnames(x)),"==",colnames(x))
  return(x) }

Y <- readRDS("/mnt/nfs_fineprint/tmp/forbio/Y.rds")

Y <- Y[["2017"]]
colnames(Y) <- rep(1:220,each=2)
Y <- agg(Y)
Y <- t(Y)
colnames(Y) <- sprintf("%03d", rep(1:220,each=23))
Y <- agg(Y)
Y <- t(Y)
gc()

Y <- data.table(Y)

# Add rownames to the data frame as a column
Y <- cbind(data.table(rnames=sprintf("%03d", 1:220)),Y)

# melt data for ggplot to draw graphs
Y <- data.table::melt(Y)

Y$value[Y$value<1] <- 0

Y$rnames <- factor(Y$rnames, labels = 220:1, levels = Y$rnames[220:1])
levels(Y$variable) <- 1:220

p <- ggplot(Y, aes(variable, rnames)) + geom_tile(aes(fill = ifelse(is.infinite(log(value)), 0, log(value))), colour = "white") + 
  viridis::scale_fill_viridis(direction = -1) + xlab("") + ylab("") + labs(fill="log(Y)") +
  theme(text = element_text(size=8)) + scale_x_discrete(breaks = c(1,(1:22)*10), position = "top") + 
  scale_y_discrete(breaks = c(1,(1:22)*10))

ggsave(filename = "./output/heatmap_y.png", plot = p, dpi = 640)

# Heatmaps single countries --------------------------------------------------------------------

#################################################################
# Plot heatmap of Z for Austria (product x product)
#################################################################

rm(list = ls()); gc()

agg <- function(x) {
  x <- as.matrix(x) %*% sapply(unique(colnames(x)),"==",colnames(x))
  return(x) }

regions <- fread("inst/regions.csv")
regions <- regions[forbio==TRUE]
regions <- regions[order(area_code)]
items <- fread("inst/products.csv")
io_codes <- fread("/mnt/nfs_fineprint/tmp/forbio/io_codes.csv")
fd_codes <- fread("/mnt/nfs_fineprint/tmp/forbio/fd_codes.csv")
su_codes <- fread("/mnt/nfs_fineprint/tmp/forbio/su_codes.csv")

year <- "2017"
Z <- readRDS("/mnt/nfs_fineprint/tmp/forbio/Z.rds")
Z <- Z[[year]]
Y <- readRDS("/mnt/nfs_fineprint/tmp/forbio/Y.rds")
Y <- Y[[year]]
sup <- readRDS("/mnt/nfs_fineprint/tmp/forbio/mr_sup_c.rds")
sup <- sup[[year]]
use <- readRDS("/mnt/nfs_fineprint/tmp/forbio/mr_use.rds")
use <- use[[year]]

ZY <- cbind(Z,Y)
colnames(ZY) <- c(io_codes$com_code, fd_codes$fd)
rownames(sup) <- colnames(use) <- su_codes$proc_code
colnames(sup) <- rownames(use) <- io_codes$com_code

area <- "Austria"
Zdom <- ZY[io_codes$area==area, c(io_codes$area==area, fd_codes$area==area)]
Zimp <- ZY[io_codes$area!=area, c(io_codes$area==area, fd_codes$area==area)]
Zexp <- ZY[io_codes$area==area, c(io_codes$area!=area, fd_codes$area!=area)]
supdom <- sup[su_codes$area==area, io_codes$area==area]
usedom <- use[io_codes$area==area, su_codes$area==area]
useimp <- use[io_codes$area!=area, su_codes$area==area]

Zexp <- agg(Zexp)
Zimp <- t(agg(t(Zimp)))
useimp <- t(agg(t(useimp)))

# Add rownames to the data frame as a column
Zdom <- cbind(data.table(com_code = factor(unique(items[, com_code])), item = factor(unique(items[, item]))), data.table(as.matrix(Zdom)))
Zimp <- cbind(data.table(com_code = factor(unique(items[, com_code])), item = factor(unique(items[, item]))), data.table(as.matrix(Zimp)))
Zexp <- cbind(data.table(com_code = factor(unique(items[, com_code])), item = factor(unique(items[, item]))), data.table(as.matrix(Zexp)))
supdom <- cbind(data.table(proc_code = factor(rownames(supdom))), data.table(as.matrix(supdom)))
usedom <- cbind(data.table(com_code = factor(rownames(usedom))), data.table(as.matrix(usedom)))
useimp <- cbind(data.table(com_code = factor(rownames(useimp))), data.table(as.matrix(useimp)))

# save as csv files
iso <- regions[, iso3c][regions$area==area]
fwrite(Zdom, paste0("output/",iso,"/Zdom_",area,"_",year,".csv"))
fwrite(Zimp, paste0("output/",iso,"/Zimp_",area,"_",year,".csv"))
fwrite(Zexp, paste0("output/",iso,"/Zexp_",area,"_",year,".csv"))
fwrite(supdom, paste0("output/",iso,"/supdom_",area,"_",year,".csv"))
fwrite(usedom, paste0("output/",iso,"/usedom_",area,"_",year,".csv"))
fwrite(useimp, paste0("output/",iso,"/useimp_",area,"_",year,".csv"))

# melt data for ggplot to draw graphs
Zdom <- data.table::melt(Zdom)
Zimp <- data.table::melt(Zimp)
Zexp <- data.table::melt(Zexp)

Zdom$value[Zdom$value<1] <- 0
Zimp$value[Zimp$value<1] <- 0
Zexp$value[Zexp$value<1] <- 0

# Zdom$rnames <- factor(Zdom$rnames, labels = 23:1, levels = Zdom$rnames[23:1])
# levels(Zdom$variable) <- 1:25
Zdom$log <- log(Zdom$value)
Zdom$log[!is.finite(Zdom$log)] <- 0
# Zimp$rnames <- factor(Zimp$rnames, labels = 23:1, levels = Zimp$rnames[23:1])
# levels(Zimp$variable) <- 1:25
Zimp$log <- log(Zimp$value)
Zimp$log[!is.finite(Zimp$log)] <- 0
# Zexp$rnames <- factor(Zexp$rnames, labels = 23:1, levels = Zexp$rnames[23:1])
# levels(Zexp$variable) <- 1:25
Zexp$log <- log(Zexp$value)
Zexp$log[!is.finite(Zexp$log)] <- 0

# Heatmap domestic use
p <- ggplot(Zdom, aes(variable, com_code)) + geom_tile(aes(fill = ifelse(is.infinite(log(value)), 0, log(value))), colour = "white") + 
  viridis::scale_fill_viridis(direction = -1) + xlab("") + ylab("") + labs(fill="log(Z_dom)") +
  theme(text = element_text(size=8)) + scale_x_discrete(breaks = c((1:25)), position = "top") + 
  scale_y_discrete(breaks = c((1:23)))

ggsave(filename = "./output/AUT/heatmap_z_aut_dom.png", plot = p, dpi = 640)

# Heatmap import use
p <- ggplot(Zimp, aes(variable, com_code)) + geom_tile(aes(fill = ifelse(is.infinite(log(value)), 0, log(value))), colour = "white") + 
  viridis::scale_fill_viridis(direction = -1) + xlab("") + ylab("") + labs(fill="log(Z_imp)") +
  theme(text = element_text(size=8)) + scale_x_discrete(breaks = c((1:25)), position = "top") + 
  scale_y_discrete(breaks = c((1:23)))

ggsave(filename = "./output/AUT/heatmap_z_aut_imp.png", plot = p, dpi = 640)

# Heatmap export use
p <- ggplot(Zexp, aes(variable, com_code)) + geom_tile(aes(fill = ifelse(is.infinite(log(value)), 0, log(value))), colour = "white") + 
  viridis::scale_fill_viridis(direction = -1) + xlab("") + ylab("") + labs(fill="log(Z_exp)") +
  theme(text = element_text(size=8)) + scale_x_discrete(breaks = c((1:25)), position = "top") + 
  scale_y_discrete(breaks = c((1:23)))

ggsave(filename = "./output/AUT/heatmap_z_aut_exp.png", plot = p, dpi = 640)


# Heatmaps Country and RoW ---------------------------------------------------------------------

#################################################################
# Plot heatmap of Z and Y for China and RoW (product x product)
#################################################################
rm(list = ls()); gc()
agg <- function(x) {
  x <- as.matrix(x) %*% sapply(unique(colnames(x)),"==",colnames(x))
  return(x) }

regions <- fread("inst/regions.csv")
regions <- regions[forbio==TRUE]
regions <- regions[order(area_code)]

Z <- readRDS("/mnt/nfs_fineprint/tmp/forbio/Z.rds")
Z <- Z[["2017"]]
Y <- readRDS("/mnt/nfs_fineprint/tmp/forbio/Y.rds")
Y <- Y[["2017"]]

colnames(Z) <- rownames(Z) <- paste0("r",sprintf("%03d", rep(regions$area_code, each=23)))
colnames(Y) <- paste0("r",sprintf("%03d", rep(regions$area_code, each=2)))
rownames(Y) <- paste0("r",sprintf("%03d", rep(regions$area_code, each=23)))

# China's area_code is 41, but no 35 in the list
country <- 41
#country <- 35

colnames(Z)[colnames(Z) != paste0("r",sprintf("%03d", country))] <- "r999"
rownames(Z)[rownames(Z) != paste0("r",sprintf("%03d", country))] <- "r999"
colnames(Z) <- paste0(colnames(Z), "_", sprintf("%02d", rep(1:23, 220)))
rownames(Z) <- paste0(rownames(Z), "_", sprintf("%02d", rep(1:23, 220)))
Z <- t(agg(t(agg(Z[order(rownames(Z)), order(colnames(Z))]))))

colnames(Y)[colnames(Y) != paste0("r",sprintf("%03d", country))] <- "r999"
rownames(Y)[rownames(Y) != paste0("r",sprintf("%03d", country))] <- "r999"
colnames(Y) <- paste0(colnames(Y), "_", rep(1:2, 220))
rownames(Y) <- paste0(rownames(Y), "_", sprintf("%02d", rep(1:23, 220)))
Y <- t(agg(t(agg(Y[order(rownames(Y)), order(colnames(Y))]))))

Z[24:46, 24:46] <- 0
Y[24:46, 3:4] <- 0

X <- cbind(Z,Y)

X <- data.table(X)
# Add rownames to the data frame as a column
X <- cbind(data.table(rnames=sprintf("%03d", 1:46)),X)
# melt data for ggplot to draw graphs
X <- data.table::melt(X)

X$value <- round(X$value)

X$rnames <- factor(X$rnames, labels = 46:1, levels = X$rnames[46:1])
levels(X$variable) <- 1:50
X$log <- log(X$value)
X$log[!is.finite(X$log)] <- 0


p <- ggplot(X, aes(variable, rnames)) + geom_tile(aes(fill = ifelse(is.infinite(log(value)), 0, log(value))), colour = "white") + 
  viridis::scale_fill_viridis(direction = -1) + xlab("") + ylab("") + labs(fill="log(X)") +
  theme(text = element_text(size=8)) + scale_x_discrete(breaks = c((1:50)), position = "top") + 
  scale_y_discrete(breaks = c((1:46)))

ggsave(filename = "./output/heatmap_z_y_chn_row.png", plot = p, dpi = 640)
