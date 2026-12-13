#!/usr/bin/env Rscript
# Doubly robust calibration of lower predictive bounds for a cause-specific event
# time under competing risks. H. Ezzatabadipour and R. Delino.
#
# Reproduces all tables and figures of the paper:  Rscript cr_all.R 4   (4 = cores)
# or, in an R session, source("cr_all.R"). Output is written to out_cr/.
# Needs R >= 4.2, survival and randomForestSRC. About 50 minutes on 4 cores.

suppressPackageStartupMessages({
  library(survival)
  library(parallel)
})
stopifnot(requireNamespace("randomForestSRC", quietly = TRUE), capabilities("cairo"))

args  <- commandArgs(trailingOnly = TRUE)
cores <- if (length(args)) as.integer(args[1]) else 4L
out   <- "out_cr"
dir.create(file.path(out, "figs"), showWarnings = FALSE, recursive = TRUE)

cfg <- list(tau = 3, G = 301, beta_step = 0.002, alpha = 0.1, pac_eps = 0.1,
            g_min = 0.05, s_min = 0.02, n_test = 5000, k1 = 1.5, b1 = 3.0,
            l2 = 0.15, lC = 0.80, seed0 = 20261108L)

methods <- c("OR", "COR", "IPCW", "AIPCW", "AIPCW-PAC", "Naive-IPCW", "Naive-AIPCW")

## Data ------------------------------------------------------------------------

f1_fun <- function(X)     -0.2 + 0.8 * X[, 1] + 1.2 * X[, 1]^2 - 0.6 * X[, 2]
f2_fun <- function(X, a2)   a2 + 0.7 * X[, 2] + 1.0 * X[, 3]^2
g_fun  <- function(X)     -1.0 + 1.2 * X[, 1] + 2.5 * X[, 1]^2 + 0.4 * X[, 2]

gen_X <- function(n) matrix(runif(4 * n, -1, 1), n, 4, dimnames = list(NULL, paste0("x", 1:4)))

gen_data <- function(n, a2) {
  X  <- gen_X(n)
  T1 <- cfg$b1 * (rexp(n) * exp(-f1_fun(X)))^(1 / cfg$k1)
  T2 <- rexp(n) / (cfg$l2 * exp(f2_fun(X, a2)))
  C  <- rexp(n) / (cfg$lC * exp(g_fun(X)))
  T  <- pmin(T1, T2)
  J  <- ifelse(T1 <= T2, 1L, 2L)
  D  <- as.integer(T <= C)
  list(X = X, Y = pmin(T, C), D = D, J = J * D)
}

true_F1 <- function(X, a2, tg) {
  e1   <- exp(f1_fun(X))
  e2   <- exp(f2_fun(X, a2))
  mid  <- (tg[-1] + tg[-length(tg)]) / 2
  Smid <- exp(-outer(e1, (mid / cfg$b1)^cfg$k1) - outer(e2, cfg$l2 * mid))
  cbind(0, row_cumsum(Smid * outer(e1, diff((tg / cfg$b1)^cfg$k1))))
}

## Nuisance estimators ---------------------------------------------------------

row_cumsum <- function(M) {
  if (ncol(M) == 1L) return(M)
  res <- t(apply(M, 1, cumsum))
  if (nrow(M) == 1L) res <- matrix(res, nrow = 1)
  res
}
row_diff <- function(M) cbind(M[, 1], M[, -1, drop = FALSE] - M[, -ncol(M), drop = FALSE])

design <- function(X, spec) {
  switch(spec,
         rich     = cbind(X, x1sq = X[, 1]^2, x3sq = X[, 3]^2),
         linear   = X,
         nox1     = cbind(X[, 2:4, drop = FALSE], x3sq = X[, 3]^2),
         none     = NULL,
         app_out  = X[, c("age", "male", "hgb", "creat", "mspike"), drop = FALSE],
         app_cens = X)
}

breslow_grid <- function(Y, ev, lp, tg) {
  o  <- order(Y)
  Ys <- Y[o]
  Rs <- rev(cumsum(rev(exp(lp[o]))))[match(Ys, Ys)]
  c(0, cumsum(ev[o] / Rs))[findInterval(tg, Ys) + 1L]
}

# Cumulative hazards on the time grid, one matrix per element of newX
cox_grid <- function(Y, ev, X, spec, newX, tg) {
  Z <- design(X, spec)
  b <- NULL
  lp <- rep(0, length(Y))
  if (!is.null(Z)) {
    b <- coef(coxph(Surv(Y, ev) ~ Z, ties = "breslow"))
    b[is.na(b)] <- 0
    lp <- drop(Z %*% b)
  }
  H0 <- breslow_grid(Y, ev, lp, tg)
  lapply(newX, function(Xn) outer(exp(if (is.null(b)) rep(0, nrow(Xn)) else drop(design(Xn, spec) %*% b)), H0))
}

rf_grid <- function(d, newX, tg) {
  f_cr <- randomForestSRC::rfsrc(Surv(Y, st) ~ ., data = data.frame(Y = d$Y, st = d$J, d$X),
                                 ntree = 300, nodesize = 15, splitrule = "logrankCR")
  f_c  <- randomForestSRC::rfsrc(Surv(Y, st) ~ ., data = data.frame(Y = d$Y, st = 1L - d$D, d$X),
                                 ntree = 300, nodesize = 15)
  to_grid <- function(M, times) cbind(0, as.matrix(M))[, findInterval(tg, times) + 1L, drop = FALSE]
  H1 <- H2 <- HC <- list()
  for (nm in names(newX)) {
    nd <- data.frame(newX[[nm]])
    p  <- predict(f_cr, newdata = nd)
    H1[[nm]] <- to_grid(p$chf[, , 1], p$time.interest)
    H2[[nm]] <- to_grid(p$chf[, , 2], p$time.interest)
    pc <- predict(f_c, newdata = nd)
    HC[[nm]] <- to_grid(pc$chf, pc$time.interest)
  }
  list(H1 = H1, H2 = H2, HC = HC)
}

cum_inc <- function(H1, H2) {
  S <- exp(-(H1 + H2))
  row_cumsum(cbind(1, S[, -ncol(S), drop = FALSE]) * row_diff(H1))
}

## Calibration -----------------------------------------------------------------

# A = F1 and B = S for the proposed method; the weights use the product-integral
# censoring hazard of G (Section 3.5)
prep_engine <- function(A, B, Hcens) {
  Gm <- pmax(exp(-Hcens), cfg$g_min)
  B  <- pmax(B, cfg$s_min)
  w  <- row_diff(1 / Gm)
  w[, 1] <- 0
  list(A = A, B = B, Gm = Gm,
       CS1 = row_cumsum(w), CS2 = row_cumsum(w / B), CS3 = row_cumsum(w * A / B))
}

engine_rows <- function(E, i) lapply(E, function(a) a[i, , drop = FALSE])

# IPCW and AIPCW estimating functions at one level; kL, kY are grid indices of
# L(X) and Y, ev marks events not treated as censoring, c1 events of cause 1
U_beta <- function(kL, kY, ev, c1, E, cc) {
  ii   <- seq_along(kL)
  kV   <- pmin(kY, kL)
  past <- kY >= kL
  obs  <- !past & ev == 1
  cens <- !past & ev == 0
  phi  <- ifelse(past, 1, 1 - c1)
  iV   <- cbind(ii, kV)
  iY   <- cbind(ii, kY)
  Gv   <- E$Gm[iV]
  AL   <- E$A[cbind(ii, kL)]
  ipcw <- ifelse(past | obs, (phi - cc) / Gv, 0)
  jump <- ifelse(cens, (1 - (AL - E$A[iY]) / E$B[iY] - cc) / Gv, 0)
  u    <- ipcw + jump - ((1 - cc) * E$CS1[iV] - AL * E$CS2[iV] + E$CS3[iV])
  c(ipcw = mean(ipcw), aipcw = mean(u), se = sd(u) / sqrt(length(u)))
}

first_crossing <- function(v, betas) {
  neg <- which(v < 0)
  betas[if (length(neg)) neg[1L] - 1L else length(v)]
}

calibrate <- function(qidx, kY, ev, c1, E, alpha, betas) {
  U <- t(vapply(seq_along(betas), function(b) U_beta(qidx[, b], kY, ev, c1, E, 1 - alpha), numeric(3)))
  c(ipcw  = first_crossing(U[, "ipcw"], betas),
    aipcw = first_crossing(U[, "aipcw"], betas),
    pac   = first_crossing(U[, "aipcw"] - qnorm(1 - cfg$pac_eps) * U[, "se"], betas))
}

cor_beta <- function(qidx, F1, cc, betas) {
  ii  <- seq_len(nrow(F1))
  cov <- vapply(seq_along(betas), function(b) mean(1 - F1[cbind(ii, qidx[, b])]), 0)
  max(betas[cov >= cc])
}

qidx_mat <- function(F1, betas, G) t(apply(F1, 1, function(f) pmin(findInterval(betas, f, left.open = TRUE) + 1L, G)))
q_at     <- function(F1, beta, G) pmin(rowSums(F1 < beta) + 1L, G)

# Selected levels of all methods from the calibration sample
levels_all <- function(qidx, kY, D, J, H1, H2, HC, F1, S, alpha, betas) {
  c1 <- as.integer(J == 1L)
  E  <- prep_engine(F1, S, HC)
  p  <- calibrate(qidx, kY, D, c1, E, alpha, betas)
  En <- prep_engine(1 - exp(-H1), exp(-H1), HC + H2)
  n  <- calibrate(qidx, kY, c1, rep(1L, length(c1)), En, alpha, betas)
  list(E = E, beta = c(OR = alpha, COR = cor_beta(qidx, F1, 1 - alpha, betas),
                       IPCW = p[["ipcw"]], AIPCW = p[["aipcw"]], "AIPCW-PAC" = p[["pac"]],
                       "Naive-IPCW" = n[["ipcw"]], "Naive-AIPCW" = n[["aipcw"]]))
}

## Simulation ------------------------------------------------------------------

scenarios <- list(
  S0 = list(id = 0, name = "S0 good score, nuisances correct", score = "rich", out = "rich",   cens = "rich", a2 = -0.4),
  S1 = list(id = 1, name = "S1 poor score, nuisances correct", score = "nox1", out = "rich",   cens = "rich", a2 = -0.4),
  S2 = list(id = 2, name = "S2 poor score, censoring wrong",   score = "nox1", out = "rich",   cens = "none", a2 = -0.4),
  S3 = list(id = 3, name = "S3 poor score, outcome wrong",     score = "nox1", out = "linear", cens = "rich", a2 = -0.4),
  S4 = list(id = 4, name = "S4 poor score, both wrong",        score = "nox1", out = "linear", cens = "none", a2 = -0.4),
  S5 = list(id = 5, name = "S5 heavy competing risk",          score = "nox1", out = "rich",   cens = "rich", a2 =  0.6),
  S6 = list(id = 6, name = "S6 random forest nuisances",       score = "nox1", out = "rf",     cens = "rf",   a2 = -0.4))

one_rep <- function(r, sc, n) {
  set.seed(cfg$seed0 + 100000L * (sc$id + 1L) + 1000L * (n %/% 100L) + r)
  tg    <- seq(0, cfg$tau, length.out = cfg$G)
  betas <- seq(0, 1, by = cfg$beta_step)
  d1    <- gen_data(n, sc$a2)
  d2    <- gen_data(n, sc$a2)
  Xte   <- gen_X(cfg$n_test)
  newX  <- list(cal = d2$X, test = Xte)
  cox   <- function(ev, spec) cox_grid(d1$Y, ev, d1$X, spec, newX, tg)

  S1h <- cox(as.integer(d1$J == 1L), sc$score)
  S2h <- cox(as.integer(d1$J == 2L), sc$score)
  if (sc$out == "rf") {
    rf <- rf_grid(d1, newX, tg)
    H1 <- rf$H1
    H2 <- rf$H2
    HC <- rf$HC
  } else {
    H1 <- if (sc$out == sc$score) S1h else cox(as.integer(d1$J == 1L), sc$out)
    H2 <- if (sc$out == sc$score) S2h else cox(as.integer(d1$J == 2L), sc$out)
    HC <- cox(1L - d1$D, sc$cens)
  }
  F1t  <- cum_inc(H1$test, H2$test)
  F1s  <- cum_inc(S1h$test, S2h$test)
  bet  <- levels_all(qidx_mat(cum_inc(S1h$cal, S2h$cal), betas, cfg$G), findInterval(d2$Y, tg),
                     d2$D, d2$J, H1$cal, H2$cal, HC$cal, cum_inc(H1$cal, H2$cal),
                     exp(-(H1$cal + H2$cal)), cfg$alpha, betas)$beta

  Ftrue <- true_F1(Xte, sc$a2, tg)
  hi    <- Ftrue[, cfg$G] >= quantile(Ftrue[, cfg$G], 0.75)
  evaluate <- function(k) {
    cov <- 1 - Ftrue[cbind(seq_len(cfg$n_test), k)]
    c(cov = mean(cov), cov_hi = mean(cov[hi]), meanL = mean(tg[k]), fracTau = mean(k == cfg$G))
  }
  res <- t(vapply(names(bet), function(m)
    evaluate(if (m == "OR") q_at(F1t, cfg$alpha, cfg$G) else q_at(F1s, bet[[m]], cfg$G)), numeric(4)))
  res <- rbind(Oracle = evaluate(q_at(Ftrue, cfg$alpha, cfg$G)), res)
  data.frame(scenario = sc$name, n = n, rep = r, method = rownames(res), beta = c(NA, bet), res,
             pos_trunc = mean(exp(-HC$cal[, cfg$G]) < cfg$g_min), row.names = NULL)
}

summarise_res <- function(df) {
  key <- interaction(df$scenario, df$n, df$method, drop = TRUE)
  res <- do.call(rbind, lapply(split(df, key), function(d) data.frame(
    scenario = d$scenario[1], n = d$n[1], method = d$method[1], reps = nrow(d),
    cov_mean = mean(d$cov), cov_sd = sd(d$cov), cov_mcse = sd(d$cov) / sqrt(nrow(d)),
    cov_q10 = unname(quantile(d$cov, 0.10)),
    pr_reach = mean(d$cov >= 1 - cfg$alpha),
    pr_below = mean(d$cov < 1 - cfg$alpha - 0.01),
    cov_hi = mean(d$cov_hi), meanL = mean(d$meanL), fracTau = mean(d$fracTau),
    beta_mean = mean(d$beta), pos_trunc = mean(d$pos_trunc))))
  res$method <- factor(res$method, levels = c("Oracle", methods))
  res <- res[order(res$scenario, res$n, res$method), ]
  rownames(res) <- NULL
  res
}

simulate <- function(tag, cells) {
  res <- do.call(rbind, lapply(cells, function(cell) {
    cat(sprintf("[%s] %s, n = %d, %d replications\n", tag, scenarios[[cell$sc]]$name, cell$n, cell$R))
    do.call(rbind, parLapply(cl, seq_len(cell$R), one_rep, sc = scenarios[[cell$sc]], n = cell$n))
  }))
  saveRDS(res, file.path(out, sprintf("results_%s.rds", tag)))
  summ <- summarise_res(res)
  write.csv(summ, file.path(out, sprintf("summary_%s.csv", tag)), row.names = FALSE)
  print_rounded(summ)
}

print_rounded <- function(x) {
  num <- vapply(x, is.numeric, TRUE)
  x[num] <- lapply(x[num], round, 4)
  print(x)
}

## Population-level check of double robustness ---------------------------------

dr_check <- function(n = 4e5, grid = 400L) {
  set.seed(2026L)
  x    <- runif(n)
  l1   <- 0.5 * exp(x)
  l2   <- 0.8 * exp(-x)
  lc   <- 0.3 * exp(1.2 * x)
  T    <- rexp(n, l1 + l2)
  J    <- ifelse(runif(n) < l1 / (l1 + l2), 1L, 2L)
  C    <- rexp(n, lc)
  Y    <- pmin(T, C)
  D    <- as.integer(T <= C)
  L    <- pmin(1.5 + 1.5 * x, 3)
  V    <- pmin(Y, L)
  past <- Y >= L
  obs  <- !past & D == 1L
  cens <- !past & D == 0L
  phi  <- ifelse(past, 1, ifelse(J == 1L, 0, 1))
  eta  <- function(u, a1, a2) ifelse(u < L, 1 - a1 / (a1 + a2) * (1 - exp(-(a1 + a2) * pmax(L - u, 0))), 1)
  est  <- function(lch, a1, a2) {
    G    <- function(u) exp(-lch * u)
    ipcw <- ifelse(past | obs, phi / G(V), 0)
    jump <- ifelse(cens, eta(Y, a1, a2) / G(Y), 0)
    comp <- numeric(n)
    for (k in seq_len(grid)) {
      u    <- (k - 0.5) / grid * V
      comp <- comp + eta(u, a1, a2) / G(u) * lch
    }
    c(IPCW = mean(ipcw), AIPCW = mean(ipcw + jump - comp * V / grid))
  }
  lc_bad <- rep(mean(lc), n)
  l1_bad <- rep(mean(l1), n)
  l2_bad <- rep(2.5, n)
  cat("true coverage:", round(mean(1 - (T < L & J == 1L)), 4), "\n")
  print(round(rbind(
    "both correct"                        = est(lc, l1, l2),
    "censoring wrong, (F1,S) correct"     = est(lc_bad, l1, l2),
    "censoring correct, outcome wrong"    = est(lc, l1_bad, l2_bad),
    "censoring wrong, only cause-2 wrong" = est(lc_bad, l1, l2_bad),
    "both wrong"                          = est(lc_bad, l1_bad, l2_bad)), 4))
}

## Application: mgus2 ----------------------------------------------------------

mgus_data <- function() {
  d <- survival::mgus2
  d <- d[complete.cases(d[, c("age", "sex", "dxyr", "hgb", "creat", "mspike", "ptime", "pstat", "futime", "death")]), ]
  Y <- ifelse(d$pstat == 1, d$ptime, d$futime)
  J <- ifelse(d$pstat == 1, 1L, ifelse(d$death == 1, 2L, 0L))
  X <- cbind(age = (d$age - 70) / 10, male = as.numeric(d$sex == "M"), hgb = (d$hgb - 13) / 2,
             creat = log(d$creat), mspike = d$mspike, dxyr = (d$dxyr - 1980) / 10)
  list(X = X[Y > 0, ], Y = Y[Y > 0], J = J[Y > 0])
}

# Patient A: 65-year-old woman, patient B: 75-year-old man (Section 6.1)
patients <- rbind(
  A = c(age = -0.5, male = 0, hgb = 0.25, creat = log(1.0), mspike = 0.6, dxyr = 0.5),
  B = c(age =  0.5, male = 1, hgb = -0.5, creat = log(1.4), mspike = 2.2, dxyr = 0.5))

high_spike <- function(X) X[, "mspike"] >= 1.5

one_split <- function(s, d, alpha, tau) {
  set.seed(cfg$seed0 + 777000L + s)
  id    <- sample(rep(1:3, length.out = nrow(d$X)))
  tr    <- id == 1
  ca    <- id == 2
  te    <- id == 3
  tg    <- seq(0, tau, length.out = cfg$G)
  betas <- seq(0, 1, by = cfg$beta_step)
  newX  <- list(cal = d$X[ca, ], test = d$X[te, ], prof = patients)
  cox   <- function(cause, spec) cox_grid(d$Y[tr], as.integer(d$J[tr] == cause), d$X[tr, ], spec, newX, tg)
  H1 <- cox(1L, "app_out")
  H2 <- cox(2L, "app_out")
  HC <- cox(0L, "app_cens")

  F1c  <- cum_inc(H1$cal, H2$cal)
  F1t  <- cum_inc(H1$test, H2$test)
  F1p  <- cum_inc(H1$prof, H2$prof)
  qidx <- qidx_mat(F1c, betas, cfg$G)
  kYc  <- findInterval(d$Y[ca], tg)
  kYt  <- findInterval(d$Y[te], tg)
  Dc   <- as.integer(d$J[ca] > 0L)
  Dt   <- as.integer(d$J[te] > 0L)
  c1t  <- as.integer(d$J[te] == 1L)
  lv   <- levels_all(qidx, kYc, Dc, d$J[ca], H1$cal, H2$cal, HC$cal, F1c, exp(-(H1$cal + H2$cal)), alpha, betas)
  bet  <- lv$beta
  Et   <- prep_engine(F1t, exp(-(H1$test + H2$test)), HC$test)

  main <- t(vapply(names(bet), function(m) {
    k    <- q_at(F1t, bet[[m]], cfg$G)
    cov  <- U_beta(k, kYt, Dt, c1t, Et, 0)
    norm <- U_beta(k, kYt, Dt, rep(0L, sum(te)), Et, 0)[["ipcw"]]
    c(cov_ipcw = cov[["ipcw"]] / norm, cov_ipcw_ht = cov[["ipcw"]], cov_aipcw = cov[["aipcw"]],
      cov_or = mean(1 - F1t[cbind(seq_along(k), k)]), meanL = mean(tg[k]), medL = median(tg[k]),
      fracTau = mean(k == cfg$G), ipcw_norm = norm)
  }, numeric(8)))
  main <- data.frame(split = s, method = rownames(main), beta = bet, main, row.names = NULL)

  # Common and group-wise levels, evaluated within the M-spike groups
  sub <- prof <- NULL
  add <- function(label, beta, high) {
    i  <- which(high_spike(d$X[te, ]) == high)
    k  <- q_at(F1t, beta, cfg$G)[i]
    ip <- which(high_spike(patients) == high)
    sub <<- rbind(sub, data.frame(
      method = label, group = if (high) "M-spike >= 1.5" else "M-spike < 1.5", n = length(i),
      cov_aipcw = U_beta(k, kYt[i], Dt[i], c1t[i], engine_rows(Et, i), 0)[["aipcw"]],
      medL = median(tg[k]), share60 = mean(tg[k] >= 60), fracTau = mean(k == cfg$G)))
    prof <<- rbind(prof, data.frame(method = label, profile = rownames(patients)[ip],
                                    L = tg[q_at(F1p, beta, cfg$G)][ip]))
  }
  for (high in c(FALSE, TRUE)) {
    j  <- which(high_spike(d$X[ca, ]) == high)
    bg <- calibrate(qidx[j, ], kYc[j], Dc[j], as.integer(d$J[ca] == 1L)[j], engine_rows(lv$E, j), alpha, betas)
    for (m in c("AIPCW", "AIPCW-PAC", "Naive-AIPCW")) add(m, bet[[m]], high)
    add("AIPCW-group", bg[["aipcw"]], high)
    add("AIPCW-PAC-group", bg[["pac"]], high)
  }
  list(main = main, sub = sub, prof = prof)
}

application <- function(alpha, tau = 180, n_split = 100L) {
  d    <- mgus_data()
  res  <- parLapply(cl, seq_len(n_split), one_split, d = d, alpha = alpha, tau = tau)
  main <- do.call(rbind, lapply(res, `[[`, "main"))
  summ <- do.call(rbind, lapply(split(main, main$method), function(r) data.frame(
    method = r$method[1], beta = mean(r$beta), cov_ipcw = mean(r$cov_ipcw), cov_ipcw_sd = sd(r$cov_ipcw),
    cov_ipcw_ht = mean(r$cov_ipcw_ht), ipcw_norm = mean(r$ipcw_norm),
    cov_aipcw = mean(r$cov_aipcw), cov_aipcw_sd = sd(r$cov_aipcw), cov_or = mean(r$cov_or),
    meanL = mean(r$meanL), medL = mean(r$medL), fracTau = mean(r$fracTau))))
  summ <- summ[match(methods, summ$method), ]
  rownames(summ) <- NULL
  groups <- aggregate(cbind(n, cov_aipcw, medL, share60, fracTau) ~ method + group,
                      data = do.call(rbind, lapply(res, `[[`, "sub")), FUN = mean)
  prof <- aggregate(L ~ method + profile, data = do.call(rbind, lapply(res, `[[`, "prof")),
                    FUN = function(v) c(median = median(v), q25 = unname(quantile(v, 0.25)),
                                        q75 = unname(quantile(v, 0.75))))
  ap <- list(alpha = alpha, tau = tau, results = main, summary = summ, groups = groups,
             profiles = data.frame(prof[1:2], prof$L))
  saveRDS(ap, file.path(out, sprintf("app_mgus2_alpha%02d.rds", round(100 * alpha))))
  cat(sprintf("\nmgus2, alpha = %.2f, n = %d\n", alpha, nrow(d$X)))
  print(table(factor(d$J, 0:2, c("censored", "progression", "death"))))
  print_rounded(ap$summary)
  print_rounded(ap$groups)
  print_rounded(ap$profiles)
  ap
}

## Figures ---------------------------------------------------------------------

labels <- sub("Naive", "N", methods)
cols   <- c("#4D4D4D", "#4D4D4D", "#4D4D4D", "#1F6FD1", "#1F6FD1", "#E0622A", "#E0622A")
fills  <- apply(col2rgb(cols) / 255, 2, function(v) do.call(rgb, as.list(v + (1 - v) * 0.85)))

save_fig <- function(name, w, h, draw) {
  f <- file.path(out, "figs", name)
  cairo_pdf(paste0(f, ".pdf"), width = w, height = h, family = "Arial", pointsize = 9)
  draw()
  dev.off()
  cairo_ps(paste0(f, ".eps"), width = w, height = h, family = "Arial", pointsize = 9,
           onefile = FALSE, fallback_resolution = 600)
  draw()
  dev.off()
}

tag     <- function(i) mtext(sprintf("(%s)", letters[i]), side = 3, adj = 0, line = 0.25, font = 2, cex = 0.95)
grid_h  <- function(at) abline(h = at, col = "grey92", lwd = 0.6)
target  <- function(at) abline(h = at, lty = 2, col = "grey40", lwd = 0.8)
y_axis  <- function(at) axis(2, at = at, las = 1, lwd = 0.6, tcl = -0.25, cex.axis = 0.9)
empty   <- function(xlim, ylim) plot(NA, xlim = xlim, ylim = ylim, xaxt = "n", yaxt = "n",
                                     xlab = "", ylab = "", bty = "n")

boxes <- function(vals) {
  boxplot(vals, at = 1:7, add = TRUE, outline = FALSE, boxwex = 0.55, col = fills, border = cols,
          lwd = 0.8, medlwd = 1.4, whisklty = 1, staplewex = 0.35, xaxt = "n", yaxt = "n", frame.plot = FALSE)
  axis(1, at = 1:7, labels = FALSE, lwd = 0.6, tcl = -0.25)
  u <- par("usr")
  text(1:7, u[3] - 0.035 * diff(u[3:4]), labels, srt = 40, adj = c(1, 1), xpd = NA, cex = 0.9)
}

coverage_panel <- function(d, ylim) {
  vals <- lapply(methods, function(m) d$cov[d$method == m])
  empty(c(0.5, 7.5), ylim)
  at <- pretty(ylim, 5)
  grid_h(at)
  target(1 - cfg$alpha)
  boxes(vals)
  points(1:7, vapply(vals, mean, 0), pch = 21, bg = "white", col = cols, cex = 0.85, lwd = 1.1)
  y_axis(at)
}

whisk_range <- function(v, g) range(unlist(lapply(split(v, g), function(x) boxplot.stats(x)$stats[c(1, 5)]))) + c(-0.004, 0.004)

figure_main <- function(res) {
  res  <- res[res$method %in% methods, ]
  scs  <- sort(unique(res$scenario))
  ylim <- whisk_range(res$cov, interaction(res$scenario, res$method, drop = TRUE))
  save_fig("Fig1", 7.0, 4.9, function() {
    par(mfrow = c(2, 3), mar = c(3.7, 2.8, 1.3, 0.5), oma = c(0, 1.4, 0, 0), mgp = c(2, 0.45, 0))
    for (k in seq_along(scs)) {
      coverage_panel(res[res$scenario == scs[k], ], ylim)
      tag(k)
    }
    mtext("Coverage", side = 2, outer = TRUE, line = 0.2, cex = 0.95)
  })
}

figure_n <- function(res) {
  res <- res[substr(res$scenario, 1, 2) %in% c("S1", "S2", "S3") & res$method %in% c("IPCW", "AIPCW", "COR"), ]
  agg <- do.call(rbind, lapply(split(res, interaction(res$scenario, res$n, res$method, drop = TRUE)), function(d)
    data.frame(scenario = d$scenario[1], n = d$n[1], method = d$method[1],
               m = mean(d$cov), se = sd(d$cov) / sqrt(nrow(d)))))
  ns   <- sort(unique(agg$n))
  scs  <- sort(unique(agg$scenario))
  ylim <- range(c(agg$m - 2 * agg$se, agg$m + 2 * agg$se, 1 - cfg$alpha)) + c(-0.002, 0.002)
  sty  <- data.frame(method = c("IPCW", "AIPCW", "COR"), col = cols[c(3, 4, 2)], pch = c(22, 21, 24),
                     lty = c(1, 1, 3), off = c(-0.07, 0, 0.07))
  save_fig("Fig2", 7.0, 2.6, function() {
    par(mfrow = c(1, 3), mar = c(3.2, 2.8, 1.3, 0.5), oma = c(0, 1.4, 0, 0), mgp = c(1.9, 0.45, 0))
    for (k in seq_along(scs)) {
      empty(c(0.6, length(ns) + 0.4), ylim)
      at <- pretty(ylim, 5)
      grid_h(at)
      target(1 - cfg$alpha)
      for (i in seq_len(nrow(sty))) {
        a <- agg[agg$scenario == scs[k] & agg$method == sty$method[i], ]
        a <- a[order(a$n), ]
        x <- match(a$n, ns) + sty$off[i]
        arrows(x, a$m - 2 * a$se, x, a$m + 2 * a$se, angle = 90, code = 3, length = 0.02, col = sty$col[i], lwd = 0.8)
        lines(x, a$m, col = sty$col[i], lty = sty$lty[i], lwd = 1.3)
        points(x, a$m, pch = sty$pch[i], bg = "white", col = sty$col[i], cex = 0.9, lwd = 1.1)
      }
      axis(1, at = seq_along(ns), labels = ns, lwd = 0.6, tcl = -0.25, cex.axis = 0.9)
      y_axis(at)
      mtext("Sample size per split", side = 1, line = 1.9, cex = 0.85)
      tag(k)
      if (k == 1) legend("bottomright", legend = sty$method, col = sty$col, pch = sty$pch, lty = sty$lty,
                         pt.bg = "white", lwd = 1.2, bty = "n", cex = 0.85, seg.len = 2.2)
    }
    mtext("Mean coverage", side = 2, outer = TRUE, line = 0.2, cex = 0.95)
  })
}

figure_app <- function(aps) {
  tau <- aps[[1]]$tau
  save_fig("Fig3", 7.0, 2.8, function() {
    par(mfrow = c(1, 2), mar = c(3.7, 2.8, 1.3, 0.5), oma = c(0, 1.4, 0, 0), mgp = c(2, 0.45, 0))
    for (k in 1:2) {
      r <- aps[[k]]$results
      empty(c(0.5, 7.5), c(0, tau * 1.12))
      at <- pretty(c(0, tau), 5)
      grid_h(at)
      target(tau)
      boxes(lapply(methods, function(m) r$meanL[r$method == m]))
      text(1:7, tau * 1.075, sprintf("%.0f%%", 100 * vapply(methods, function(m) mean(r$fracTau[r$method == m]), 0)),
           cex = 0.8, col = "grey20")
      y_axis(at)
      tag(k)
      mtext(bquote(alpha == .(sprintf("%.2f", aps[[k]]$alpha))), side = 3, adj = 1, line = 0.25, cex = 0.9)
    }
    mtext("Mean lower predictive bound (months)", side = 2, outer = TRUE, line = 0.2, cex = 0.95)
  })
}

figure_rf <- function(res) {
  res <- res[res$method %in% methods, ]
  save_fig("Fig4", 3.5, 2.9, function() {
    par(mar = c(3.7, 3.4, 0.6, 0.5), mgp = c(2.3, 0.45, 0))
    coverage_panel(res, whisk_range(res$cov, res$method))
    mtext("Coverage", side = 2, line = 2.3, cex = 0.95)
  })
}

## Run -------------------------------------------------------------------------

sink(file.path(out, "ALL_RESULTS.txt"), split = TRUE)
cl <- makeCluster(cores)
invisible(clusterEvalQ(cl, {
  suppressPackageStartupMessages(library(survival))
  options(rf.cores = 1L, mc.cores = 1L)
}))
clusterExport(cl, ls())

# Table 1 and Figure 1
simulate("main", lapply(paste0("S", 0:5), function(s) list(sc = s, n = 1000, R = 500)))
# Figure 2
simulate("nsweep", unlist(lapply(c("S1", "S2", "S3"), function(s)
  lapply(c(500, 2000), function(n) list(sc = s, n = n, R = 300))), recursive = FALSE))
# Scenario S6, Figure 4
simulate("rf", list(list(sc = "S6", n = 1000, R = 200)))
# Appendix table
dr_check()
# Application: Figure 3 and Table 2
apps <- lapply(c(0.05, 0.10), application)
stopCluster(cl)

main_res <- readRDS(file.path(out, "results_main.rds"))
figure_main(main_res)
figure_n(rbind(main_res, readRDS(file.path(out, "results_nsweep.rds"))))
figure_app(apps)
figure_rf(readRDS(file.path(out, "results_rf.rds")))

print(sessionInfo())
sink()
