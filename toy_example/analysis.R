#
# Install R package mvnma from CRAN
install.packages("mvnma")
# or install from GitHub
# install.packages("remotes")
# remotes::install_github("TEvrenoglou/mvnma", ref = "main")

#
# Load libraries
#

library(mvnma)
library(tidyverse)
library(mvtnorm)
library(ggsci)

#
# Load auxiliary R functions to calculate mP-scores
#

source("funcs/Pscores_function.R")
source("funcs/league_table.R")
source("funcs/league_table_var.R")
source("funcs/intersect2.R")
source("funcs/Prepare_Multi.R")
source("funcs/Prepare_Single.R")
source("funcs/Prepare_function.R")
source("funcs/pscrs.R")
source("funcs/pscore_graph.R")


#
# Some settings
#

subdir <- "toy_example/"
# Only consider random effects model
settings.meta(common = FALSE)

# Load toy dataset
#

data <- read.csv(paste0(subdir, "data/data.toy.csv"))


#
# Use pairwise() to obtain contrast based data for each of the five
# outcomes of interest
#

# Outcome 1
#
pw1 <- pairwise(treat = treat,
  mean = mean1, n = n, sd = sd1,
  studlab = studlab, data = data, sm = "SMD")
#
# Outcome 2
#
pw2 <- pairwise(treat = treat,
                mean = mean2, n = n, sd = sd2,
                studlab = studlab, data = data, sm = "SMD")
#
# Outcome 3
#
pw3 <- pairwise(treat = treat,
                mean = mean3, n = n, sd = sd3,
                studlab = studlab, data = data, sm = "SMD")
#
#
# Define outcome labels
#
outcomes <- c("Outcome.1", "Outcome.2", "Outcome.3")


#
#
# Run mvnma() and store rds-files
#
#
#
# set.seed(1909)
# # # # Fit the mvNMA(standard) model
# start <- Sys.time()
# mvNMA.standard <- mvnma(pw1, pw2, pw3,
#   reference.group = "1",
#   outclab = outcomes)
# end <- Sys.time()
# # save system time
# mvNMA.standard.systime <- round(as.numeric(difftime(end, start, units = "mins")),digits = 0)
# # # #
# saveRDS(mvNMA.standard,
#   file = paste0(subdir, "results/mvNMA.standard.rds"))
# #
# saveRDS(mvNMA.standard.systime,
#         file = paste0(subdir, "results/system.time.mvNMA.standard.rds"))
# # #
# # # Fit the mvNMA(DM) model
# start <- Sys.time()
# mvNMA.DM <- mvnma(pw1, pw2, pw3,
#   method = "DM", reference.group = "1",
#   outclab = outcomes) ## first two pairwise objects (pw1,pw2) related to one outcome domain (i.e. efficacy) and the rest in the other (i.e. safety)
# end <- Sys.time()
# # save system time
# mvNMA.DM.systime <- round(as.numeric(difftime(end, start, units = "mins")),digits = 0)
# # # # #
# saveRDS(mvNMA.DM, file = paste0(subdir, "results/mvNMA.DM.rds"))
# #
# saveRDS(mvNMA.DM.systime,
#         file = paste0(subdir, "results/system.time.mvNMA.DM.rds"))
#
# Load results stored in "results" folder
#
#
# mvNMA(standard)
mvNMA.standard <- readRDS(paste0(subdir, "results/mvNMA.standard.rds"))
# mvNMA(DM)
mvNMA.DM <- readRDS(paste0(subdir, "results/mvNMA.DM.rds"))
#
# Get correlations
mvNMA.standard$cor
mvNMA.DM$cor
#
# Save model results in separate forest plots
forest(mvNMA.standard, file = paste0(subdir, "figures/forest_standard.pdf"))
forest(mvNMA.DM, file = paste0(subdir, "figures/forest_DM.pdf"))
#
# Export traceplots to check convergence 
# create MCMC objects using "as.mcmc" function of mvnma
mcmc.standard <- as.mcmc(mvNMA.standard,drop.reference.group = TRUE)
mcmc.DM <- as.mcmc(mvNMA.DM,drop.reference.group = TRUE)
# Create plots
library(coda)
# mvNMA(standard)
trace.standard <- "traceplot_mvNMA.standard.pdf"
pdf(file = paste0(subdir, "figures/traceplot_mvNMA.standard.pdf.pdf"),width=11)
oldpar <- par(mfrow = c(4, 5))
traceplot(mcmc.standard)
dev.off()
# mvNMA(DM)
pdf(file = paste0(subdir, "figures/traceplot_mvNMA.DM.pdf.pdf"),width=11)
oldpar <- par(mfrow = c(4, 5))
traceplot(mcmc.DM)
dev.off()
#
#
# Rankings
#
#

# Define direction of effect for each outcome
#
sv <- c("desirable", "desirable", "desirable")
type <- c("H","H","H") 

# Outcome-specific SUCRA values for mvNMA(standard)
#
ranks_standard_sucra <- mvrank(mvNMA.standard, small.values = sv)
print(ranks_standard_sucra,digits = 2)

# Outcome-specific median ranks for mvNMA(standard)
#
ranks_standard_median <-
  mvrank(mvNMA.standard, small.values = sv, method = "ranks")
ranks_standard_median

# VIKOR based on mvNMA(standard) SUCRA
#
vikor.mvnma.standard <- vikor(ranks_standard_sucra)
print(vikor.mvnma.standard,digits = 2) 

# Visualize the results over all possible values of variable v
q.plot.mvnma.standard <- Q.plot(vikor.mvnma.standard)

filename <- "mvnna.standard.sensitivity_vikor.tiff"
tiff(filename = filename,res = 300, width = 2500,height = 1000)
q.plot.mvnma.standard + scale_color_lancet()
dev.off()

# Fuzzy VIKOR based on mvNMA(standard) median ranks
#
vikor(ranks_standard_median)

# Outcome-specific SUCRA values for mvNMA(DM)
#
ranks_DM_sucra <- mvrank(mvNMA.DM, small.values = sv)
ranks_DM_sucra

# Outcome-specific median ranks for mvNMA(DM)
#
ranks_DM_median <- mvrank(mvNMA.DM, small.values = sv, method = "ranks")
ranks_DM_median

# VIKOR based on mvNMA(DM) SUCRA
#
vikor.mvnma.DM <- vikor(ranks_DM_sucra)
print(vikor.mvnma.DM,digits = 2) 

# Visualize the results over all possible values of variable v
q.plot.mvnma.DM <- Q.plot(vikor.mvnma.DM)
filename <- "mvnna.dm.sensitivity_vikor.tiff"
tiff(filename = filename,res = 300, width = 2500,height = 1000)
q.plot.mvnma.DM  + scale_color_lancet()
dev.off()

# Fuzzy VIKOR
#
vikor(ranks_DM_median)

#
#
# Network meta-analyses for each outcome separately
#
# Count system time 
start <- Sys.time()
# Outcome.1
#
nma1 <- netmeta(pw1, reference.group = "1", small.values = sv[1])
saveRDS(nma1, file = paste0(subdir, "results/nma1.rds"))

# Outcome.2
#
nma2 <- netmeta(pw2, reference.group = "1", small.values = sv[2])
saveRDS(nma2, file = paste0(subdir, "results/nma2.rds"))

# Outcome.3
#
nma3 <- netmeta(pw3, reference.group = "1", small.values = sv[3])
saveRDS(nma3, file = paste0(subdir, "results/nma3.rds"))
#
end <- Sys.time()
# save system time
NMA.systime <- round(as.numeric(difftime(end, start, units = "mins")),digits = 0)
saveRDS(NMA.systime,
        file = paste0(subdir, "results/system.time.NMA.rds"))
#
# Network graphs
#
#

filename <- paste0(subdir, "figures/netgraph_Outcome.1.tiff")
tiff(filename = filename, width = 2200, height = 2200,res = 300)
ng1 <- netgraph(nma1, seq = "o",
  pch = 21, cex.points = 3,
  col.points = "red", bg.points = "red",
  lwd.max = max(nma1$A.matrix)
  )
trts1 <- ng1$nodes$trts
dev.off()
#
filename <- paste0(subdir, "figures/netgraph_Outcome.2.tiff")
tiff(filename = filename, width = 2200, height = 2200, res = 300)
netgraph(nma2, seq = "o",
  pch = 21, cex.points = 3,
  col.points = "red", bg.points = "red",
  lwd.max = max(nma2$A.matrix))
dev.off()
#
filename <- paste0(subdir, "figures/netgraph_Outcome.3.tiff")
tiff(filename = filename, width = 2200, height = 2200, res = 300)
netgraph(nma3, seq = "o",
  pch = 21, cex.points = 3,
  col.points = "red", bg.points = "red",
  lwd.max = max(nma3$A.matrix))
dev.off()
#
#
# Outcome specific ranking using P-scores
#
#

# Outcome.1
#
p.score1 <- netrank(nma1)
print(p.score1,digits = 2) 

# Outcome.2
#
p.score2 <- netrank(nma2)
print(p.score2,digits = 2) 
#Outcome.3
#
p.score3 <- netrank(nma3)
print(p.score3,digits = 2) 

#
#
# mP-scores across outcomes
#
#

# mP-scores assuming 0 between-outcomes correlation
#
p_scores(list(nma1, nma2, nma3),
  CIV = c(0, 0, 0), type = type)

# mP-scores assuming between-outcomes correlation equal to the correlation
# obtained from mvNMA
# create the 3x3 correlation matrix
#
correlation <- diag(1, 3)
m1 <- 1 - correlation
m1[upper.tri(m1)] <- 0
m1[m1 == 1] <- mvNMA.standard$cor$mean
m1 <- m1 + t(m1)
m1 <- m1 + correlation
correlation <- m1
#
# calculate mP-scores
p_scores(list(nma1, nma2, nma3),
  CIV = c(0, 0, 0), type = type, correlation = correlation)


# Apply VIKOR for outcome-specific rankings from NMA models

po123 <- netposet(p.score1, p.score2,p.score3, outcomes = outcomes)
vikor.nma <- vikor(po123)
#
print(vikor.nma,digits = 2) 


