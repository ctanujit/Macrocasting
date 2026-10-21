##############################################################################
# Supplementary analyses for "Uncertainty-Augmented Bayesian VARs for Macroeconomic
# Forecasting: Evidence from the G7"
#
#  (1) Sensitivity of SZBVARx forecasts to the ordering of the endogenous variables
#      (main paper Section 4.5; online supplement Section S10)
#  (2) Pseudo-real-time evaluation with publication lags / ragged edge
#      (online supplement Section S9; release lags of Table S4 are set in publag() below)
#
# Uses ONLY the public repository code and data (github.com/ctanujit/Macrocasting):
#   code/Algorithms/SZBVARx/szbvarx_orchestrator_utils_G7_paper.R  (szbvar + forecast)
#   dataset/<country>/all_mulvar_data_<country>_v2.csv
# and the tsDyn package for the VARx benchmark (same calls as VAR_G7_12M_24M_paper.R).
#
# Usage (from the repository root):
#   Rscript code/Supplementary_Analyses/ordering_and_pseudo_real_time_analysis.R . \
#       code/Supplementary_Analyses/results/ordering_and_pseudo_real_time \
#       | tee code/Supplementary_Analyses/results/ordering_and_pseudo_real_time/ordering_and_pseudo_real_time_log.txt
# Output: order_invariance_cells.csv, order_invariance_summary.csv (Table S7),
#         pseudo_real_time_rmse.csv (Table S5), LaTeX table bodies tab_order.tex (Table S7) and
#         tab_prt.tex (Table S5); the printed log gives the numbers in Table S6 and Section S10.
##############################################################################
args <- commandArgs(trailingOnly = TRUE)
REPO <- if (length(args) >= 1) args[1] else "Macrocasting"
OUT  <- if (length(args) >= 2) args[2] else "."
dir.create(OUT, showWarnings = FALSE, recursive = TRUE)
suppressWarnings(suppressMessages({
  source(file.path(REPO, "code/Algorithms/SZBVARx/szbvarx_orchestrator_utils_G7_paper.R"))
  library(tsDyn)
}))

endo <- c("Unemploymentrate", "RealbroadEER", "ShorttermIR", "OilpriceGlobalWTI", "CPIinflationrate")
exo  <- c("logEPU", "GPRC", "USEMV", "USMPU")
lab  <- c("Unemployment", "REER", "SIR", "Oil (WTI)", "CPI inflation")
ctys <- c("canada", "usa", "france", "germany", "japan", "uk", "italy")
ctyl <- c(canada = "Canada", usa = "US", france = "France", germany = "Germany", japan = "Japan", uk = "UK", italy = "Italy")

# Selected SZBVARx hyperparameters (main-text Table 4): p, l0, l1, l3, l4, l5, mu5, mu6
hp <- list(
  canada  = list(`12` = c(1, .2, .05, 1, .1, 0, 1, 0),     `24` = c(1, .6, .05, 1, .1, 1, 1, 1)),
  usa     = list(`12` = c(4, .2, .05, 3, .1, .5, .5, .5),  `24` = c(4, .2, .1, 1, .1, 0, 1, 0)),
  france  = list(`12` = c(1, .2, .05, 1, .1, 0, 1, 0),     `24` = c(3, .8, .2, 1, .5, 0, 0, .5)),
  germany = list(`12` = c(1, .2, .05, 1, .1, 0, 1, 0),     `24` = c(4, .4, .05, 2, .5, 0, 1, .5)),
  japan   = list(`12` = c(1, .2, .05, 1, .1, 0, 1, 0),     `24` = c(2, .2, .05, 1, .1, 0, .5, 0)),
  uk      = list(`12` = c(1, .2, .05, 1, .1, 0, 1, 0),     `24` = c(4, .2, .05, 1, .5, 0, 1, 1)),
  italy   = list(`12` = c(1, .2, .05, 1, .1, 0, 1, 0),     `24` = c(4, .2, .05, 1, .1, .5, 1, .5)))
# VARx lag orders used in VAR_G7_12M_24M_paper.R (12M, 24M)
varlag <- list(canada = c(1, 1), usa = c(2, 2), france = c(2, 2), germany = c(2, 2),
               japan = c(2, 2), uk = c(2, 2), italy = c(6, 4))
origin <- function(H) if (H == 12) 339 else 327          # 2023:M3 and 2022:M3

loaddat <- function(cty) {
  d <- read.csv(file.path(REPO, "dataset", cty, paste0("all_mulvar_data_", cty, "_v2.csv")), check.names = FALSE)
  names(d)[1] <- "Date"; d$Date <- as.Date(d$Date); d
}
rmse <- function(a, f) sqrt(mean((a - f)^2))
fit_sz <- function(train, h, vars = endo)
  szbvar(Y = ts(train[, vars]), p = h[1], z = ts(train[, exo]), lambda0 = h[2], lambda1 = h[3],
         lambda3 = h[4], lambda4 = h[5], lambda5 = h[6], mu5 = h[7], mu6 = h[8], prior = 0)
# Order-invariant variant of szbvar: identical except that the prior scale factors s2 are
# computed from univariate AR(p) fits to the raw data, not to the dummy-augmented matrix.
.src <- readLines(file.path(REPO, "code/Algorithms/SZBVARx/szbvarx_orchestrator_utils_G7_paper.R"))
.beg <- grep('^"szbvar" <-', .src); .end <- grep('^# Summary function for BVAR models', .src) - 1
.src <- .src[.beg:.end]; .src[1] <- sub('"szbvar"', "szbvar_inv", .src[1])
stopifnot(sum(grepl("ar.ols\\(Y\\[,i\\]", .src)) == 1)
eval(parse(text = sub("ar.ols\\(Y\\[,i\\]", "ar.ols(dat[,i]", .src)))
fit_sz_inv <- function(train, h, vars = endo)
  szbvar_inv(Y = ts(train[, vars]), p = h[1], z = ts(train[, exo]), lambda0 = h[2], lambda1 = h[3],
             lambda3 = h[4], lambda4 = h[5], lambda5 = h[6], mu5 = h[7], mu6 = h[8], prior = 0)
fc_sz <- function(mod, H, exfut, shocks = NULL) {
  m <- ncol(mod$y); TT <- nrow(mod$y)
  if (is.null(shocks)) shocks <- matrix(0, H, m)
  f <- forecast(mod, nsteps = H, A0 = diag(m), shocks = shocks, exog.fut = ts(as.matrix(exfut)))
  f[(TT + 1):(TT + H), , drop = FALSE]
}
fit_vx <- function(train, lag)
  lineVar(data = as.matrix(train[, endo]), lag = lag, include = "const", model = "VAR",
          I = "diff", exogen = as.matrix(train[, exo]))
fc_vx <- function(mod, ylev, lag, H, exfut)
  as.matrix(predict(mod, newdata = ylev[(nrow(ylev) - lag):nrow(ylev), , drop = FALSE],
                    n.ahead = H, exoPred = as.matrix(exfut)))

##############################################################################
# (1) ORDER INVARIANCE: all 5! = 120 orderings of the endogenous block
##############################################################################
perms <- function(v) if (length(v) <= 1) list(v) else
  do.call(c, lapply(seq_along(v), function(i) lapply(perms(v[-i]), function(p) c(v[i], p))))
P <- perms(endo)
cells <- NULL; summ <- NULL; allR <- NULL; vx_base <- NULL
for (cty in ctys) {
  d <- loaddat(cty)
  for (H in c(12, 24)) {
    T0 <- origin(H); h <- hp[[cty]][[as.character(H)]]
    act <- as.matrix(d[(T0 + 1):(T0 + H), endo]); xf <- d[(T0 - H + 1):T0, exo]
    base <- fc_sz(fit_sz(d[1:T0, ], h), H, xf)
    FF <- lapply(P, function(p) fc_sz(fit_sz(d[1:T0, ], h, vars = p), H, xf)[, endo])
    R <- t(sapply(FF, function(f) sapply(1:5, function(j) rmse(act[, j], f[, j]))))
    allR <- cbind(allR, R)
    fi <- fc_sz(fit_sz_inv(d[1:T0, ], h), H, xf)
    inv_diff <- max(sapply(P, function(p) max(abs(fc_sz(fit_sz_inv(d[1:T0, ], h, vars = p), H, xf)[, endo] - fi))))
    vl <- varlag[[cty]][ifelse(H == 12, 1, 2)]
    vx <- fc_vx(fit_vx(d[1:T0, ], vl), as.matrix(d[1:T0, endo]), vl, H, xf)
    vx_base <- c(vx_base, sapply(1:5, function(j) rmse(act[, j], vx[, j])))
    b <- sapply(1:5, function(j) rmse(act[, j], base[, j]))
    for (j in 1:5) cells <- rbind(cells, data.frame(country = cty, H = H, variable = endo[j],
                         rmse_paper_order = b[j], rmse_min = min(R[, j]), rmse_median = median(R[, j]),
                         rmse_max = max(R[, j])))
    summ <- rbind(summ, data.frame(country = cty, H = H, mu5 = h[7],
                  max_abs_forecast_diff = max(sapply(FF, function(f) max(abs(f - base)))),
                  median_rel_rmse_spread = median((apply(R, 2, max) - apply(R, 2, min)) / b),
                  max_rel_rmse_spread = max((apply(R, 2, max) - apply(R, 2, min)) / b),
                  max_abs_diff_order_invariant_variant = inv_diff))
  }
}
wins <- apply(allR, 1, function(r) sum(r < vx_base))
write.csv(cells, file.path(OUT, "order_invariance_cells.csv"), row.names = FALSE)
write.csv(summ,  file.path(OUT, "order_invariance_summary.csv"), row.names = FALSE)
rel <- (cells$rmse_max - cells$rmse_min) / cells$rmse_paper_order
cat(sprintf("ORDER: median rel. RMSE spread %.3f; 90th pct %.3f; max %.3f\n", median(rel), quantile(rel, .9), max(rel)))
cat(sprintf("ORDER: SZBVARx beats VARx in %d (paper ordering) of 70 cells; range over 120 orderings %d-%d (median %g)\n",
            wins[1], min(wins), max(wins), median(wins)))

##############################################################################
# (2) PSEUDO-REAL-TIME: publication lags and the ragged edge
#   Release lags (months after the reference month) assumed at the end of origin month T:
#   SIR and WTI: 0 (market data, observed in real time); REER, CPI inflation: 1;
#   unemployment: 1 (UK: 2, three-month LFS average released ~6 weeks later);
#   uncertainty indices (EPU, GPR, USEMV, USMPU): 1.
#   A: balanced panel ending at T-L, no ragged-edge information
#   B: A + Waggoner-Zha (1999) hard conditioning on the ragged-edge releases (SZBVARx only)
#   C: A + ragged-edge releases plugged into the recursion (both models; like-for-like)
##############################################################################
publag <- function(cty) c(Unemploymentrate = ifelse(cty == "uk", 2, 1), RealbroadEER = 1,
                          ShorttermIR = 0, OilpriceGlobalWTI = 0, CPIinflationrate = 1)
XLAG <- 1
cond_sz <- function(mod, nst, exfut, cons) {
  m <- length(endo); f0 <- fc_sz(mod, nst, exfut)
  if (is.null(cons) || nrow(cons) == 0) return(f0)
  L <- max(cons$step); idx <- expand.grid(var = 1:m, step = 1:L)
  Rm <- matrix(0, nrow(cons), nrow(idx))
  for (k in seq_len(nrow(idx))) {
    s <- matrix(0, nst, m); s[idx$step[k], idx$var[k]] <- 1
    Rm[, k] <- (fc_sz(mod, nst, exfut, s) - f0)[cbind(cons$step, cons$var)]
  }
  r <- cons$value - f0[cbind(cons$step, cons$var)]
  V <- kronecker(diag(L), mod$mean.S)
  u <- V %*% t(Rm) %*% solve(Rm %*% V %*% t(Rm), r)
  s <- matrix(0, nst, m); s[1:L, ] <- matrix(u, nrow = L, byrow = TRUE)
  fc_sz(mod, nst, exfut, s)
}
prt <- NULL
for (cty in ctys) {
  d <- loaddat(cty); pl <- publag(cty)
  for (H in c(12, 24)) {
    T0 <- origin(H); h <- hp[[cty]][[as.character(H)]]; vl <- varlag[[cty]][ifelse(H == 12, 1, 2)]
    act <- as.matrix(d[(T0 + 1):(T0 + H), endo])
    sz0 <- fc_sz(fit_sz(d[1:T0, ], h), H, d[(T0 - H + 1):T0, exo])
    vx0 <- fc_vx(fit_vx(d[1:T0, ], vl), as.matrix(d[1:T0, endo]), vl, H, d[(T0 - H + 1):T0, exo])
    L <- max(pl); Tb <- T0 - L; xav <- T0 - XLAG
    xnow  <- if (L > 1) d[(Tb + 1):(T0 - 1), exo] else NULL
    xpath <- rbind(xnow, d[xav, exo], d[(xav - H + 1):xav, exo])   # ragged months, then replay last H releases
    tgt <- (L + 1):(L + H)
    msz <- fit_sz(d[1:Tb, ], h); mvx <- fit_vx(d[1:Tb, ], vl); ylev <- as.matrix(d[1:Tb, endo])
    szA <- fc_sz(msz, L + H, xpath)[tgt, ]
    vxA <- fc_vx(mvx, ylev, vl, L + H, xpath)[tgt, ]
    cons <- NULL; rel <- vector("list", L)
    for (st in 1:L) {
      t <- Tb + st; v <- endo[sapply(1:5, function(j) t <= T0 - pl[j])]
      rel[[st]] <- setNames(as.numeric(d[t, v]), v)
      if (length(v)) cons <- rbind(cons, data.frame(step = st, var = match(v, endo), value = as.numeric(d[t, v])))
    }
    szB <- cond_sz(msz, L + H, xpath, cons)[tgt, ]
    ysz <- msz$y; yvx <- ylev
    for (st in 1:L) {
      m1 <- msz; m1$y <- ysz; f1 <- fc_sz(m1, 1, xpath[st, , drop = FALSE])[1, ]
      g1 <- fc_vx(mvx, yvx, vl, 1, xpath[st, , drop = FALSE])[1, ]
      for (v in names(rel[[st]])) { f1[v] <- rel[[st]][[v]]; g1[v] <- rel[[st]][[v]] }
      ysz <- rbind(ysz, f1); yvx <- rbind(yvx, g1)
    }
    m1 <- msz; m1$y <- ysz
    szC <- fc_sz(m1, H, xpath[tgt, , drop = FALSE])
    vxC <- fc_vx(mvx, yvx, vl, H, xpath[tgt, , drop = FALSE])
    for (j in 1:5) prt <- rbind(prt, data.frame(country = cty, H = H, variable = endo[j],
       SZ_base = rmse(act[, j], sz0[, j]), SZ_A = rmse(act[, j], szA[, j]), SZ_B = rmse(act[, j], szB[, j]),
       SZ_C = rmse(act[, j], szC[, j]), VX_base = rmse(act[, j], vx0[, j]), VX_A = rmse(act[, j], vxA[, j]),
       VX_C = rmse(act[, j], vxC[, j])))
  }
}
write.csv(prt, file.path(OUT, "pseudo_real_time_rmse.csv"), row.names = FALSE)
pc <- function(a, b) median(100 * (a - b) / b)
cat(sprintf("PRT: median %% RMSE change vs benchmark -- SZ A %.1f, SZ B %.1f, SZ C %.1f; VX A %.1f, VX C %.1f\n",
            pc(prt$SZ_A, prt$SZ_base), pc(prt$SZ_B, prt$SZ_base), pc(prt$SZ_C, prt$SZ_base),
            pc(prt$VX_A, prt$VX_base), pc(prt$VX_C, prt$VX_base)))
cat(sprintf("PRT: SZBVARx < VARx in base %d, A %d, C %d of 70; SZ-B < VX-C %d\n",
            sum(prt$SZ_base < prt$VX_base), sum(prt$SZ_A < prt$VX_A), sum(prt$SZ_C < prt$VX_C), sum(prt$SZ_B < prt$VX_C)))
for (H in c(12, 24)) { r <- prt[prt$H == H, ]
  cat(sprintf("  H=%d: base %d, A %d, C %d of 35\n", H, sum(r$SZ_base < r$VX_base), sum(r$SZ_A < r$VX_A), sum(r$SZ_C < r$VX_C))) }
for (v in endo) { r <- prt[prt$variable == v, ]
  cat(sprintf("  %-18s base %2d, A %2d, C %2d of 14\n", v, sum(r$SZ_base < r$VX_base), sum(r$SZ_A < r$VX_A), sum(r$SZ_C < r$VX_C))) }

##############################################################################
# LaTeX tables for the supplement
##############################################################################
f2 <- function(x) formatC(x, format = "f", digits = 2)
bold_min <- function(x) { i <- which.min(x); s <- f2(x); s[i] <- paste0("\\textbf{", s[i], "}"); s }
con <- file(file.path(OUT, "tab_prt.tex"), "w")
for (k in seq_len(nrow(prt))) {
  r <- prt[k, ]; first <- (k - 1) %% 5 == 0
  sz <- f2(unlist(r[c("SZ_base", "SZ_A", "SZ_B", "SZ_C")])); vx <- f2(unlist(r[c("VX_base", "VX_A", "VX_C")]))
  if (r$SZ_C < r$VX_C) sz[4] <- paste0("\\textbf{", sz[4], "}") else vx[3] <- paste0("\\textbf{", vx[3], "}")
  writeLines(sprintf("%s & %s & %s & %s & %s \\\\", if (first) ctyl[[r$country]] else "",
             if (first) r$H else "", lab[match(r$variable, endo)], paste(sz, collapse = " & "),
             paste(vx, collapse = " & ")), con)
  if (k %% 5 == 0 && k < nrow(prt)) writeLines("\\midrule", con)
}
close(con)
con <- file(file.path(OUT, "tab_order.tex"), "w")
for (k in seq_len(nrow(summ))) { r <- summ[k, ]
  writeLines(sprintf("%s & %d & %s & %s & %s & %s \\\\", ctyl[[r$country]], r$H, f2(r$mu5),
             f2(r$max_abs_forecast_diff),
             f2(100 * r$median_rel_rmse_spread), f2(100 * r$max_rel_rmse_spread)), con) }
close(con)
cat("Done.\n")
