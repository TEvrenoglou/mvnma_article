## Read model results

mvNMA.standard <- readRDS(paste0(subdir, "results/mvNMA.standard.rds"))
mvNMA.DM <- readRDS(paste0(subdir, "results/mvNMA.DM.rds"))
nma1 <- readRDS(paste0(subdir, "results/nma1.rds"))
nma2 <- readRDS(paste0(subdir, "results/nma2.rds"))
nma3 <- readRDS(paste0(subdir, "results/nma3.rds"))


#
#
# 1) Outcome.2
#
#

basic1 <- mvNMA.standard$Outcome.1$basic_estimates
#
res1_mvnma_TE <-
  data.frame(treat = row.names(basic1), est = basic1$mean, se = basic1$sd)
#
res1_mvnma_TE$mod <- "mvNMA(standard)"
#
basic1 <- mvNMA.DM$Outcome.1$basic_estimates
#
res1_mvnmaDM_TE <-
  data.frame(treat = row.names(basic1), est = basic1$mean, se = basic1$sd)
#
res1_mvnmaDM_TE$mod <- "mvNMA(DM)"
#
res1_nma_TE <- data.frame(treat = names(nma1$TE.random[, "1"]),
  est =  unname(nma1$TE.random[, "1"]),
  se =  unname(nma1$seTE.random[, "1"]))
#
res1_nma_TE$mod <- "NMA"
#
res1 <- rbind(res1_mvnma_TE, res1_mvnmaDM_TE, res1_nma_TE)
#
res1$outcome = "Outcome.1"


#
#
# 2) Outcome.2
#
#

basic2 <- mvNMA.standard$Outcome.2$basic_estimates
#
res2_mvnma_TE <-
  data.frame(treat = row.names(basic2), est = basic2$mean, se = basic2$sd)
#
res2_mvnma_TE$mod <- "mvNMA(standard)"
#
basic2 <- mvNMA.DM$Outcome.2$basic_estimates
#
res2_mvnmaDM_TE <-
  data.frame(treat = row.names(basic2), est = basic2$mean, se = basic2$sd)
#
res2_mvnmaDM_TE$mod <- "mvNMA(DM)"
#
res2_nma_TE <- data.frame(treat = names(nma2$TE.random[, "1"]),
  est =  unname(nma2$TE.random[, "1"]),
  se =  unname(nma2$seTE.random[, "1"]))
#
res2_nma_TE$mod <- "NMA"
#
res2 <- rbind(res2_mvnma_TE, res2_mvnmaDM_TE, res2_nma_TE)
#
res2$outcome = "Outcome.2"


#
#
# 3) Outcome.3
#
#

basic3 <- mvNMA.standard$Outcome.3$basic_estimates
#
res3_mvnma_TE <-
  data.frame(treat = row.names(basic3), est = basic3$mean, se = basic3$sd)
#
res3_mvnma_TE$mod <- "mvNMA(standard)"
#
basic3 <- mvNMA.DM$Outcome.3$basic_estimates
#
res3_mvnmaDM_TE <-
  data.frame(treat = row.names(basic3), est = basic3$mean, se = basic3$sd)
#
res3_mvnmaDM_TE$mod <- "mvNMA(DM)"
#
res3_nma_TE <- data.frame(treat = names(nma3$TE.random[, "1"]),
  est =  unname(nma3$TE.random[, "1"]),
  se =  unname(nma3$seTE.random[, "1"]))
#
res3_nma_TE$mod <- "NMA"
#
res3 <- rbind(res3_mvnma_TE, res3_mvnmaDM_TE, res3_nma_TE)
#
res3$outcome = "Outcome.3"


### Combine everything

res_all <- rbind(res1, res2, res3)
