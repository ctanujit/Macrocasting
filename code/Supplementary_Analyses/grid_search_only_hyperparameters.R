##############################################################################
# Supplementary analysis for "Uncertainty-Augmented Bayesian VARs for Macroeconomic
# Forecasting: Evidence from the G7": SZBVARx with grid-search-only hyperparameters
# (online supplement Section S12, Table S10; the RMSEs feed Table S11).
#
# For every country and horizon H, the full hyperparameter grid below is scored on the
# H-month validation block that immediately precedes the forecast origin, using only
# data before that block for estimation:
#   H = 12: estimation 1995:M1-2022:M3, validation 2022:M4-2023:M3, origin 2023:M3
#   H = 24: estimation 1995:M1-2020:M3, validation 2020:M4-2022:M3, origin 2022:M3
# The configuration with the lowest mean RMSE over the five variables is re-estimated on
# all data up to the origin and evaluated on the H months after the origin. No
# refinement step is applied. Nothing after the origin is used before the final RMSEs.
#
# Uses ONLY the public repository code and data:
#   code/Algorithms/SZBVARx/szbvarx_orchestrator_utils_G7_paper.R  (szbvar + forecast)
#   dataset/<country>/all_mulvar_data_<country>_v2.csv
#
# Usage (from the repository root):
#   Rscript code/Supplementary_Analyses/grid_search_only_hyperparameters.R . \
#       code/Supplementary_Analyses/results/grid_search_only_hyperparameters [countries] [cores]
#   countries: optional comma-separated subset, e.g. "canada"; cores: parallel workers (default 7)
#   Setting SMOKE_TEST=1 scores only the first 20 grid points (a quick check, not the paper run).
# Output: grid_only_hyperparameters_rmse.csv
##############################################################################
args <- commandArgs(trailingOnly = TRUE)
REPO  <- if (length(args) >= 1) args[1] else "Macrocasting"
OUT   <- if (length(args) >= 2) args[2] else "."
ctys  <- if (length(args) >= 3) strsplit(args[3], ",")[[1]] else
  c("canada", "usa", "france", "germany", "japan", "uk", "italy")
CORES <- if (length(args) >= 4) as.integer(args[4]) else 7L
dir.create(OUT, showWarnings = FALSE, recursive = TRUE)
suppressWarnings(suppressMessages({
  source(file.path(REPO, "code/Algorithms/SZBVARx/szbvarx_orchestrator_utils_G7_paper.R"))
  library(parallel)
}))

endo <- c("Unemploymentrate", "RealbroadEER", "ShorttermIR", "OilpriceGlobalWTI", "CPIinflationrate")
exo  <- c("logEPU", "GPRC", "USEMV", "USMPU")
# Search grid (prior: 0 = Matrix-Normal-Inverse-Wishart, 1 = Normal-flat)
grid <- expand.grid(p = 1:4, l0 = c(.2, .4, .6, .8), l1 = c(.05, .1, .2), l3 = c(1, 2, 3),
                    l4 = c(.1, .25, .5), l5 = c(0, .5, 1), mu5 = c(0, .5, 1), mu6 = c(0, .5, 1),
                    prior = c(0, 1))
if (Sys.getenv("SMOKE_TEST") == "1") grid <- grid[1:20, ]

loaddat <- function(cty) {
  d <- read.csv(file.path(REPO, "dataset", cty, paste0("all_mulvar_data_", cty, "_v2.csv")), check.names = FALSE)
  names(d)[1] <- "Date"; d$Date <- as.Date(d$Date); d
}
rmse <- function(a, f) sqrt(mean((a - f)^2))
fitfc <- function(train, H, g) {
  m <- szbvar(Y = ts(train[, endo]), p = g$p, z = ts(train[, exo]), lambda0 = g$l0, lambda1 = g$l1,
              lambda3 = g$l3, lambda4 = g$l4, lambda5 = g$l5, mu5 = g$mu5, mu6 = g$mu6, prior = g$prior)
  fc <- forecast(m, nsteps = H, exog.fut = ts(train[nrow(train) - (H - 1):0, exo]))
  fc[(nrow(train) + 1):nrow(fc), , drop = FALSE]
}

jobs <- expand.grid(cty = ctys, H = c(12, 24), stringsAsFactors = FALSE)
res <- mclapply(seq_len(nrow(jobs)), function(k) {
  cty <- jobs$cty[k]; H <- jobs$H[k]; d <- loaddat(cty)
  origin <- if (H == 12) 339 else 327          # 2023:M3 and 2022:M3
  tr_end <- origin - H                         # end of the estimation sample for the grid search
  tr <- d[1:tr_end, ]; va <- as.matrix(d[(tr_end + 1):origin, endo])
  sc <- sapply(seq_len(nrow(grid)), function(i) {
    f <- tryCatch(fitfc(tr, H, grid[i, ]), error = function(e) NULL)
    if (is.null(f) || any(!is.finite(f))) Inf else mean(sapply(1:5, function(j) rmse(va[, j], f[, j])))
  })
  b <- grid[which.min(sc), ]
  fc <- fitfc(d[1:origin, ], H, b); act <- as.matrix(d[(origin + 1):(origin + H), endo])
  data.frame(cty, H, b, valscore = min(sc),
             t(setNames(sapply(1:5, function(j) rmse(act[, j], fc[, j])), c("Unemp", "REER", "SIR", "Oil", "CPI"))))
}, mc.cores = CORES)
out <- do.call(rbind, res)
write.csv(out, file.path(OUT, "grid_only_hyperparameters_rmse.csv"), row.names = FALSE)
print(out)
