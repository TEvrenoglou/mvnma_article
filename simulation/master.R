library(future.apply)
library(mvnma)
library(netmeta)
library(tidyverse)
library(mvtnorm)

source("sim_helpers.R")

## ---- settings ----
N.sim   <- 100
workers <- 10                          # 10 divides 100 replications evenly
batches <- 1:10 
scenarios <- 1:19     # run only Scenario 19 (use 1:19 for everything)
out.dir <- "results"
plan(multisession, workers = workers)
dir.create(out.dir, showWarnings = FALSE)
writeLines(capture.output(sessionInfo()), file.path(out.dir, "sessionInfo.txt"))

t.start  <- Sys.time()
log.file <- file.path(out.dir, "timing_log.csv")

## ---- scenario grid ----
mu <- -3.44; s <- 1.98                 # Rhodes et al. (2015), general setting
tau.vals <- round(sqrt(exp(mu + s * qt(c(0.5, 0.75), df = 5))), 2)   # 0.18, 0.37

grid <- expand.grid(rho = c(0.3,0.6, 0.9), tau = c(0.18, 0.37), setNA = c(0.2, 0.4, 0.6)) %>%
  mutate(sgn2 = 1) %>%
  bind_rows(tibble(rho = -0.6, tau = 0.18, setNA = 0.6, sgn2 = -1)) %>%   # Scenario 19
  mutate(g = row_number(),
         n.rm = round(setNA * 10),
         seed.id = c(101, 1, 2, 104, 3, 4, 107, 5, 6, 110, 7, 8, 113, 9, 10, 116, 11, 12, 13),
         Scenario = factor(paste("Scenario", g), levels = paste("Scenario", g)))
saveRDS(grid, file.path(out.dir, "grid.rds"))

stack <- function(out, nm) bind_rows(lapply(out, `[[`, nm))

## ---- run scenarios (sequential), replications in parallel ----
for(batch in batches){
  for (g in scenarios) { 
    file <- file.path(out.dir, sprintf("scenario_%02d_batch_%02d.rds", g, batch))
    if (file.exists(file)) next          # resume: skip finished scenarios
    
    t0 <- Sys.time()
    out <- future_lapply(seq_len(N.sim) + (batch - 1) * N.sim,     # unique sim index per batch
                         function(sim) run_one(sim, grid$tau[g], grid$rho[g], grid$n.rm[g], grid$sgn2[g]),
                         future.seed = 1000 * batch + grid$seed.id[g],       # different seed per batch and scenario
                         future.packages = c("netmeta", "mvnma", "mvtnorm", "R2jags"))
    
    dat <- lapply(out, `[[`, "data")
    names(dat) <- paste0("sim_", seq_len(N.sim) + (batch - 1) * N.sim)
    saveRDS(dat, file.path(out.dir, sprintf("data_%02d_batch_%02d.rds", g, batch)))
    
    res <- lapply(c(eff = "eff", het = "het", aux = "aux",
                    sigma = "sigma", status = "status"),
                  function(nm) {
                    x <- stack(out, nm)
                    if (nrow(x) > 0) {
                      x[names(grid)] <- grid[g, ][rep(1, nrow(x)), ]
                      x$Scenario <- factor(paste("Scenario", g),
                                           levels = paste("Scenario", grid$g))
                    }
                    x
                  })
    saveRDS(res, file)
    
    # timing log: one line per finished scenario
    mins <- as.numeric(difftime(Sys.time(), t0, units = "mins"))
    timing <- data.frame(g = g, batch = batch, N.sim = N.sim, workers = workers,
                         minutes = round(mins, 2), finished = format(Sys.time()))
    write.table(timing, log.file, sep = ",", row.names = FALSE,
                col.names = !file.exists(log.file), append = file.exists(log.file))
    
    # message("Scenario ", g, "/", nrow(grid), " saved after ",
    #         round(mins, 1), " min (", format(Sys.time()), ")")
    message("Batch ", batch, " | Scenario ", g, "/", nrow(grid), " saved after ",
            round(mins, 1), " min (", format(Sys.time()), ")")
  }
  
  ## combine (after each batch) 
  files <- list.files(out.dir, pattern = "^scenario_.*batch_.*\\.rds$", full.names = TRUE)
  all   <- lapply(files, readRDS)
  comb  <- function(nm) bind_rows(lapply(all, `[[`, nm))
  saveRDS(list(eff = comb("eff"), het = comb("het"), aux = comb("aux"),
               sigma = comb("sigma"), status = comb("status")),
          file.path(out.dir, "all_results.rds"))
}

## ---- total runtime ----
total <- difftime(Sys.time(), t.start, units = "hours")
message("Total runtime: ", round(total, 2), " hours")
writeLines(paste("Total runtime (hours):", round(as.numeric(total), 2)),
           file.path(out.dir, "total_runtime.txt"))