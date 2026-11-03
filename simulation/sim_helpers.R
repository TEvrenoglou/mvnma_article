
sim_one <- function(tau, rho, n.rm, sgn2 = 1, NT = 5, NS1 = 2, NS2 = 5, Npmin = 40, Npmax = 100) {
  SMD1 <- c(0, seq(1/(NT-1), 1, by = 1/(NT-1)))   # true SMDs, outcome 1
  SMD2 <- sgn2 * SMD1                              # true SMDs, outcome 2 (sgn2 = -1: opposite sign)
  pairs <- t(combn(NT, 2))
  ns    <- sample(NS1:NS2, nrow(pairs), replace = TRUE)   # studies per design, redrawn per replication
  t1 <- rep(pairs[, 1], ns); t2 <- rep(pairs[, 2], ns); N <- length(t1)
  
  Sigma <- tau^2 * matrix(c(1, rho, rho, 1), 2)
  pooled <- function(n1, n2, s1, s2) sqrt(((n1-1)*s1^2 + (n2-1)*s2^2) / (n1+n2-2))
  
  d <- data.frame(t1, t2, studlab = 1:N)
  d$n1 <- d$n2 <- sample(Npmin:Npmax, N, replace = TRUE)
  for (v in c("sd11", "sd12", "sd21", "sd22")) d[[v]] <- exp(rnorm(N, 0, 0.25))
  
  delta <- rmvnorm(N, sigma = Sigma) + cbind(SMD1[t2] - SMD1[t1],
                                             SMD2[t2] - SMD2[t1])
  #
  md1  <- delta[, 1] * pooled(d$n1, d$n2, d$sd11, d$sd12)
  md2  <- delta[, 2] * pooled(d$n1, d$n2, d$sd21, d$sd22)
  base <- rmvnorm(N, c(0, 0), diag(2))
  
  d$mean1.t1 <- base[, 1]        + rnorm(N, 0, d$sd11 / sqrt(d$n1))
  d$mean1.t2 <- base[, 1] + md1  + rnorm(N, 0, d$sd12 / sqrt(d$n2))
  d$mean2.t1 <- base[, 2]        + rnorm(N, 0, d$sd21 / sqrt(d$n1))
  d$mean2.t2 <- base[, 2] + md2  + rnorm(N, 0, d$sd22 / sqrt(d$n2))
  
  obs <- function(s, n) s * sqrt(rchisq(length(s), n - 1) / (n - 1))
  d$s11 <- obs(d$sd11, d$n1); d$s12 <- obs(d$sd12, d$n2)
  d$s21 <- obs(d$sd21, d$n1); d$s22 <- obs(d$sd22, d$n2)
  
  pw1 <- pairwise(data = d, treat = list(t1, t2), n = list(n1, n2),
                  mean = list(mean1.t1, mean1.t2), sd = list(s11, s12),
                  sm = "SMD", studlab = studlab)
  pw2 <- pairwise(data = d, treat = list(t1, t2), n = list(n1, n2),
                  mean = list(mean2.t1, mean2.t2), sd = list(s21, s22),
                  sm = "SMD", studlab = studlab)
  pw2$design <- paste(pw2$treat1, pw2$treat2)
  
  # remove designs from outcome 2, keeping the network connected
  designs <- unique(pw2$design)
  for (attempt in 1:1000) {
    E    <- sample(designs, n.rm)
    keep <- pw2[!pw2$design %in% E, ]
    ok   <- netconnection(keep$treat1, keep$treat2, keep$studlab)$n.subnets == 1 &&
      length(unique(c(keep$treat1, keep$treat2))) == NT
    if (ok) break
  }
  if (!ok) stop("No connected network found")
  idx <- pw2$design %in% E
  pw2$TE[idx] <- pw2$seTE[idx] <- NA
  
  list(pw1 = pw1, pw2 = pw2, SMD1 = SMD1, SMD2 = SMD2, n.designs.kept = length(designs) - n.rm)
}
#
fit_one <- function(pw1, pw2, NT, SMD1, SMD2, tau, rho) {
  comp <- paste0(2:NT, "_1")
  idx  <- 2:NT
  true <- list(SMD1[idx], SMD2[idx])          # true effect of k vs 1, per outcome
  
  # effect rows: estimate, interval and per-row performance columns
  eff <- function(model, outcome, TE, se, lb, ub, rhat = NA) {
    tr <- true[[outcome]]
    data.frame(model = model, outcome = outcome, contrast = comp, true = tr,
               effect = TE, se = se, lb = lb, ub = ub, rhat = rhat,
               abs.bias  = TE - tr,
               rel.bias  = (TE - tr) / tr,
               covered   = as.integer(lb <= tr & tr <= ub),
               sq.error  = (TE - tr)^2,
               ci.length = ub - lb)
  }
  
  # heterogeneity rows (true value = tau)
  het.row <- function(model, outcome, het, rhat = NA)
    data.frame(model = model, outcome = outcome, het = het, rhat = rhat,
               true = tau,
               abs.bias = het - tau,
               rel.bias = (het - tau) / tau,
               sq.error = (het - tau)^2)
  
  # between-study correlation rows (true value = rho)
  corr.row <- function(model, corr, rhat.corr)
    data.frame(model = model, corr = corr, rhat.corr = rhat.corr,
               true = rho,
               abs.bias = corr - rho,
               rel.bias = (corr - rho) / rho,
               sq.error = (corr - rho)^2)
  
  get_nma <- function(m, outcome, name)
    eff(name, outcome, m$TE.random[idx, 1], m$seTE.random[idx, 1],
        m$lower.random[idx, 1], m$upper.random[idx, 1])
  
  get_mv <- function(m, k, name) {
    b <- m[[paste0("outcome_", k)]]$basic_estimates
    eff(name, k, b$mean[idx], b$sd[idx], b$lower[idx], b$upper[idx], b$Rhat[idx])
  }
  
  ok   <- c(nma1 = FALSE, nma2 = FALSE, mv = FALSE, mvDM = FALSE)
  msgs <- list()                              # error messages of failed fits
  E <- list(); H <- list(); A <- list(); S <- list()
  
  # NMA outcome 1
  r <- tryCatch(netmeta(pw1, common = FALSE),
                error = function(e) { msgs$nma1 <<- conditionMessage(e); NULL })
  if (!is.null(r)) {
    ok["nma1"] <- TRUE
    E$n1 <- get_nma(r, 1, "NMA")
    H$n1 <- het.row("NMA", 1, r$tau)
  }
  
  # NMA outcome 2 (netmeta handles the NA rows itself)
  r <- tryCatch(netmeta(pw2, common = FALSE),
                error = function(e) { msgs$nma2 <<- conditionMessage(e); NULL })
  if (!is.null(r)) {
    ok["nma2"] <- TRUE
    E$n2 <- get_nma(r, 2, "NMA")
    H$n2 <- het.row("NMA", 2, r$tau)
  }
  
  # mvNMA: standard priors and DuMouchel priors (default iteration settings, as before)
  specs <- list(
    list(key = "mv",   name = "mvNMA.standard", method = NULL),
    list(key = "mvDM", name = "mvNMA.DM",       method = "DM")
  )
  
  for (sp in specs) {
    r <- tryCatch(
      if (is.null(sp$method))
        mvnma(pw1, pw2, reference.group = 1, n.chains = 2)
      else
        mvnma(pw1, pw2, reference.group = 1, method = sp$method, n.chains = 2),
      error = function(e) { msgs[[sp$key]] <<- conditionMessage(e); NULL })
    
    if (!is.null(r)) {
      ok[sp$key] <- TRUE
      for (k in 1:2) {
        E[[paste0(sp$key, k)]] <- get_mv(r, k, sp$name)
        h <- r[[paste0("outcome_", k)]]$heterogeneity
        H[[paste0(sp$key, k)]] <- het.row(sp$name, k, h$psi, h$Rhat)
      }
      A[[sp$key]] <- corr.row(sp$name, r$cor$mean, r$cor$Rhat)
      
      # sigma (relative potency assumption) exists only for the DM model
      if (sp$key == "mvDM") {
        S$mvDM <- data.frame(model = sp$name,
                             sigma = r$sigma$mean,
                             rhat.sigma = r$sigma$Rhat)
      }
    }
  }
  
  # status: success flags plus the reason for each failure (NA if none)
  status <- as.data.frame(t(ok))
  for (nm in names(ok))
    status[[paste0(nm, ".error")]] <- if (is.null(msgs[[nm]])) NA_character_ else msgs[[nm]]
  
  list(eff = do.call(rbind, E), het = do.call(rbind, H),
       aux = do.call(rbind, A), sigma = do.call(rbind, S),
       status = status)
}

run_one <- function(sim, tau, rho, n.rm, sgn2 = 1, NT = 5) {
  out <- tryCatch({
    g <- sim_one(tau, rho, n.rm, sgn2, NT)
    f <- fit_one(g$pw1, g$pw2, NT, g$SMD1, g$SMD2, tau = tau, rho = rho)
    f$status$n.designs.kept <- g$n.designs.kept
    f$status$sim_error <- NA_character_
    f$data <- list(pw1 = g$pw1, pw2 = g$pw2, sim = sim)
    f
  }, error = function(e)
    list(eff = NULL, het = NULL, aux = NULL, sigma = NULL,
         status = data.frame(sim_error = conditionMessage(e))))
  for (nm in c("eff", "het", "aux", "sigma", "status"))
    if (!is.null(out[[nm]]) && nrow(out[[nm]]) > 0) out[[nm]]$sim <- sim
  out
}

