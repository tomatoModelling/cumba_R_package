# =============================================================================
# CUMBA — Full parameter optimisation via BOBYQA + Nelder-Mead
# =============================================================================
# Strategy: optimise ALL parameters (except Tbase, Tmax fixed constraints)
#   then screen which ones move far from default → keep those free
#   those near default → fix at default for parsimony
#
# Fixed hard constraints:
#   Tbase = 10  (literature)
#   Tmax  = 33  (physiological ceiling, must be > Topt)
#
# All other parameters free within package min/max bounds
# Starting point: package defaults (cumbaParameters$x$value)
# =============================================================================
# REVISIONE AWM (dicembre 2026): copia di cumba_calibration_GA_6.R con le sole
# modifiche necessarie, segnate con "# [REV]".
#   - percorso del file Excel relativo alla cartella del pacchetto
#   - due opzioni da riga di comando:
#       OBJ      = paper | terzi | equal   (pesi della funzione obiettivo, R2.2)
#       YEAR_OUT = anno da escludere (leave-one-year-out, R2.1); NA = split del paper
#   - termine di bias nella funzione obiettivo (peso 0 nella versione del paper)
#   - nome del file salvato e salvataggio delle simulazioni del GOF check
# Uso: Rscript cumba_calibration_GA_6_rev.R paper NA
#      Rscript cumba_calibration_GA_6_rev.R equal NA KcIni   (R1.4: KcIni calibrato insieme agli altri 3)
#      Rscript cumba_calibration_GA_6_rev.R equal NA KcIni=0.1   (R1.4: KcIni fissato a 0.1, gli altri 3 calibrati)
# =============================================================================

rm(list = ls())

# [REV] opzioni
args     <- commandArgs(trailingOnly = TRUE)
OBJ      <- if (length(args) >= 1) args[1] else "paper"
YEAR_OUT <- if (length(args) >= 2) suppressWarnings(as.numeric(args[2])) else NA
ALL_EXP  <- length(args) >= 2 && args[2] == "tutti"   # [REV] calibrazione su tutti i 32 esperimenti
EXTRA    <- if (length(args) >= 3) args[3] else NA   # [REV] parametro in piu da liberare (es. KcIni, R1.4)
W <- switch(OBJ,                       # pesi: (1 - r), nRMSE, |bias|/media
  paper = c(r = 0.8,   n = 0.2,   b = 0),
  terzi = c(r = 1/3,   n = 1/3,   b = 1/3),
  equal = c(r = 0.5,   n = 0.5,   b = 0),
  stop("OBJ deve essere paper, terzi o equal"))
cat(sprintf("[REV] OBJ=%s  pesi r=%.3f nRMSE=%.3f bias=%.3f  YEAR_OUT=%s\n",
            OBJ, W["r"], W["n"], W["b"], YEAR_OUT))

library(tidyverse)
library(lubridate)
library(readxl)
library(devtools)
library(nloptr)
library(parallel)
devtools::load_all(quiet = TRUE)

inputDir <- "testFiles"

# =============================================================================
# 1. Load data
# =============================================================================
excel_file <- "data-raw/Dataset_Carucci_et_al.xlsx"   # [REV] percorso relativo (era un percorso assoluto)

all_sheets    <- lapply(excel_sheets(excel_file), \(s) read_excel(excel_file, sheet = s))
weather       <- all_sheets[[4]]
irrigation    <- all_sheets[[7]]
ids           <- all_sheets[[2]]
soil          <- read_excel(excel_file, sheet = "Soil")

weather$Date  <- as.Date(weather$DATE)
weather$Site  <- "Foggia"
weather       <- weather |> rename(Rad = RAD) |> mutate(Lat = 41)
irrigation_df <- irrigation |> left_join(ids)
irrigation_df$Site <- "Foggia"

lastDay <- cumba::tomatoFoggia$weather |>
  mutate(doy = yday(Date), YEAR = year(Date)) |>
  group_by(YEAR) |> slice_tail() |>
  left_join(cumba::tomatoFoggia$management) |>
  dplyr::select(ID, YEAR, doy)

yields_all <- cumba::tomatoFoggia$production |> left_join(lastDay)

# =============================================================================
# 2. Calibration / validation split (set.seed = 42)
# =============================================================================
set.seed(42)
experiments_all <- unique(soil$ID)

exp_years <- irrigation_df |>
  filter(ID %in% experiments_all) |>
  group_by(ID) |> slice_head() |> ungroup() |>
  dplyr::select(ID, YEAR)

calib_ids <- exp_years |>
  group_by(YEAR) |> slice_sample(prop = 0.70) |>
  ungroup() |> pull(ID)

valid_ids <- setdiff(experiments_all, calib_ids)

# [REV] leave-one-year-out: calibra su tutti gli altri anni, valida sull'anno escluso
if (!is.na(YEAR_OUT)) {
  valid_ids <- exp_years |> filter(YEAR == YEAR_OUT) |> pull(ID)
  calib_ids <- setdiff(experiments_all, valid_ids)
}
if (ALL_EXP) { calib_ids <- experiments_all; valid_ids <- integer(0) }   # [REV]

cat(sprintf("\nCalibration: n=%d  IDs: %s\n",
            length(calib_ids), paste(sort(calib_ids), collapse = ", ")))
cat(sprintf("Validation:  n=%d  IDs: %s\n",
            length(valid_ids), paste(sort(valid_ids), collapse = ", ")))

# =============================================================================
# 3. Base parameters — only hard constraints fixed
# =============================================================================
cumba_par_base <- cumba::cumbaParameters
cumba_par_base$Theat$value <- 45   # [REV] Theat fissato al limite fisiologico (45 °C), non piu calibrato

# =============================================================================
# 4. All free parameters — names, bounds, starting values from package defaults
# =============================================================================
# Parameters to optimise (all except Tbase and Tmax)
par_names <- c(
  # "Theat",                     # [REV] tolto dalla calibrazione: fissato a 45 °C
  "RUE",                         # g MJ-1     default: 3.5  min: 2.5 max: 3.8
  "k0",                          # -          default: 4    min: 3   max: 5
  "FruitWaterContentDecreaseMax" # %          default: 0.0025 min: 0.001 max: 0.004
  )
FIXVAL <- if (!is.na(EXTRA) && grepl("=", EXTRA)) as.numeric(sub(".*=", "", EXTRA)) else NA   # [REV] es. KcIni=0.1: fissa il valore
if (!is.na(FIXVAL)) { EXTRA <- sub("=.*", "", EXTRA); cumba_par_base[[EXTRA]]$value <- FIXVAL
} else if (!is.na(EXTRA)) par_names <- c(par_names, EXTRA)   # [REV] test R1.4: parametro fissato reso libero

# Extract bounds and defaults directly from cumbaParameters
lower_par <- sapply(par_names, function(nm) cumba_par_base[[nm]]$min)
upper_par <- sapply(par_names, function(nm) cumba_par_base[[nm]]$max)
start_par <- sapply(par_names, function(nm) cumba_par_base[[nm]]$value)



cat(sprintf("\nOptimising %d parameters\n", length(par_names)))
cat("Parameter         | Default  | Start    | Min      | Max\n")
cat(paste(rep("-", 65), collapse = ""), "\n")
for (i in seq_along(par_names))
  cat(sprintf("%-26s| %-9.4f| %-9.4f| %-9.4f| %.4f\n",
              par_names[i],
              cumba_par_base[[par_names[i]]]$value,
              start_par[i], lower_par[i], upper_par[i]))

# =============================================================================
# 5. Objective function
# =============================================================================
iter_count <- 0L
best_so_far <- 9999

loss_function <- function(params) {
  
  if (any(params < lower_par) || any(params > upper_par)) return(9999)
  
  # Topt must be < Tmax (33) — enforce constraint
  
  cumba_par <- cumba_par_base
  for (i in seq_along(par_names))
    cumba_par[[par_names[i]]]$value <- params[i]
  
  results <- parLapply(cl, calib_ids, function(iexp) {
    thisExp  <- soil |> filter(ID == iexp)
    thisYear <- irrigation_df |> filter(ID == iexp) |> slice_head() |> pull(YEAR)
    par_exp  <- cumba_par
    par_exp$FieldCapacity$value <- thisExp$FC / 100
    par_exp$WiltingPoint$value  <- thisExp$WP / 100
    tryCatch(
      cumba_experiment(
        weather |> mutate(year = year(Date)) |> filter(year == thisYear),
        par_exp,
        estimateRad = TRUE, estimateET0 = TRUE,
        irrigationEfficiency = 1,
        irrigation_df |> filter(ID == iexp),
        fullOut = TRUE
      ),
      error = function(e) NULL
    )
  })
  names(results) <- as.character(calib_ids)
  
  results <- Filter(Negate(is.null), results)
  if (length(results) < 5) return(9999)
  
  # Penalty: cycle < 100 days
  cycle_days <- do.call(rbind, results) |>
    filter(cycleCompletion > 0) |>
    group_by(experiment) |>
    summarise(n_days = n(), .groups = "drop")
  if (nrow(cycle_days) == 0 || any(cycle_days$n_days < 100)) return(9999)
  
  out_calib <- do.call(rbind, results) |>
    left_join(yields_all, by = c("experiment" = "ID", "doy")) |>
    group_by(experiment) |> slice_tail(n = 1) |> ungroup() |>
    filter(!is.na(yield_ref), !is.na(brix_ref))
  
  if (nrow(out_calib) < 5) return(9999)
  
  yield_sim <- out_calib$fruitFreshWeightAct * 0.01
  yield_obs <- out_calib$yield_ref
  brix_sim  <- out_calib$brixAct
  brix_obs  <- out_calib$brix_ref
  
  nrmse_yield <- sqrt(mean((yield_sim - yield_obs)^2)) / mean(yield_obs)
  nrmse_brix  <- sqrt(mean((brix_sim  - brix_obs)^2))  / mean(brix_obs)
  r_yield     <- cor(yield_sim, yield_obs, method = "pearson")
  r_brix      <- cor(brix_sim,  brix_obs,  method = "pearson")
  
  if (any(is.na(c(r_yield, r_brix)))) return(9999)
  
  # [REV] pesi da W; con OBJ = paper e' identica all'originale (0.2 nRMSE + 0.8 (1 - r))
  rbias_yield <- abs(mean(yield_sim) - mean(yield_obs)) / mean(yield_obs)
  rbias_brix  <- abs(mean(brix_sim)  - mean(brix_obs))  / mean(brix_obs)
  obj_yield <- nrmse_yield * W["n"] + (1 - r_yield) * W["r"] + rbias_yield * W["b"]
  obj_brix  <- nrmse_brix  * W["n"] + (1 - r_brix)  * W["r"] + rbias_brix  * W["b"]
  obj_fun   <- (obj_yield + obj_brix) / 2
  
  iter_count  <<- iter_count + 1L
  flag <- if (obj_fun < best_so_far) { best_so_far <<- obj_fun; " ***" } else ""
  cat(sprintf(
    "[%4d] r: y=%.3f b=%.3f | nRMSE: y=%.3f b=%.3f | obj=%.4f%s\n",
    iter_count, r_yield, r_brix, nrmse_yield, nrmse_brix, obj_fun, flag
  ))
  
  obj_fun
}

# =============================================================================
# 6. Optimisation — Phase 1 BOBYQA, Phase 2 Nelder-Mead, Phase 3 multi-start
# =============================================================================

n_cores <- max(1L, detectCores() - 1L)
cat(sprintf("Cores: %d\n", n_cores))

# Setup PSOCK cluster (Windows-compatible)
cl <- makeCluster(n_cores, type = "PSOCK")

# Export all objects needed inside parLapply workers
clusterExport(cl, varlist = c(
  "soil", "irrigation_df", "weather", "yields_all",
  "calib_ids", "lower_par", "upper_par", "W"   # [REV] W
))
clusterEvalQ(cl, {
  library(tidyverse)
  library(lubridate)
  library(cumba)
  library(nloptr)
})

# Phase 1: BOBYQA
cat("\n=== Phase 1: BOBYQA ===\n")
res1 <- bobyqa(
  x0      = start_par,
  fn      = loss_function,
  lower   = lower_par,
  upper   = upper_par,
  control = list(maxeval = 10000, ftol_rel = 1e-8)
)
cat(sprintf("\nBOBYQA: obj=%.4f  (target: 0.1822)\n", res1$value))

# Phase 2: Nelder-Mead from BOBYQA solution
cat("\n=== Phase 2: Nelder-Mead ===\n")
iter_count <- 0L
res2 <- neldermead(
  x0      = res1$par,
  fn      = loss_function,
  lower   = lower_par,
  upper   = upper_par,
  control = list(maxeval = 5000, ftol_rel = 1e-8, xtol_rel = 1e-8)
)
cat(sprintf("\nNelder-Mead: obj=%.4f\n", res2$value))

# Phase 3: multi-start perturbations
cat("\n=== Phase 3: Multi-start (15 perturbations) ===\n")
best_val <- min(res1$value, res2$value)
best_par <- if (res1$value < res2$value) res1$par else res2$par

set.seed(123)
starts <- lapply(1:10, function(k) {
  p <- best_par + runif(length(best_par), -0.1, 0.1) * (upper_par - lower_par)
  pmax(pmin(p, upper_par), lower_par)
})

# Multi-start: run sequentially (simplex is fast enough per start)
for (k in seq_along(starts)) {
  iter_count <- 0L
  res_k <- bobyqa(
    x0      = starts[[k]],
    fn      = loss_function,
    lower   = lower_par,
    upper   = upper_par,
    control = list(maxeval = 5000, ftol_rel = 1e-8)
  )
  cat(sprintf("  Start %2d: obj=%.4f%s\n", k, res_k$value,
              if (res_k$value < best_val) " ***NEW BEST***" else ""))
  if (res_k$value < best_val) {
    best_val <- res_k$value
    best_par <- res_k$par
  }
}

stopCluster(cl)
cat("Cluster stopped.\n")

# =============================================================================
# 7. Results — sensitivity screening
# =============================================================================
names(best_par) <- par_names

cat("\n=== Best parameters (vs default) ===\n")
cat(sprintf("%-28s  %9s  %9s  %9s  %8s\n",
            "Parameter", "Default", "Best", "Change%", "Range%"))
cat(paste(rep("-", 75), collapse=""), "\n")

defaults <- sapply(par_names, function(nm) cumba_par_base[[nm]]$value)
ranges   <- upper_par - lower_par

sensitivity_tbl <- tibble(
  parameter = par_names,
  default   = defaults,
  best      = best_par,
  change_pct = (best_par - defaults) / abs(defaults) * 100,
  range_pct  = (best_par - lower_par) / ranges * 100
) |> arrange(desc(abs(change_pct)))

for (i in seq_len(nrow(sensitivity_tbl))) {
  r <- sensitivity_tbl[i, ]
  cat(sprintf("%-28s  %9.4f  %9.4f  %+8.1f%%  %7.1f%%\n",
              r$parameter, r$default, r$best, r$change_pct, r$range_pct))
}

cat(sprintf("\nBest obj_fun: %.4f  (target: 0.1822)\n", best_val))

# Parameters that moved < 5% from default → candidates for fixing
insensitive <- sensitivity_tbl |> filter(abs(change_pct) < 5)
sensitive   <- sensitivity_tbl |> filter(abs(change_pct) >= 5)
cat(sprintf("\nSensitive   (|change| >= 5%%): %s\n",
            paste(sensitive$parameter, collapse = ", ")))
cat(sprintf("Insensitive (|change| <  5%%): %s\n",
            paste(insensitive$parameter, collapse = ", ")))

# =============================================================================
# 8. Save
# =============================================================================
results_list <- list(
  best_params_named = best_par,
  best_params       = matrix(best_par, nrow = 1),
  par_names         = par_names,
  lower_par         = lower_par,
  upper_par         = upper_par,
  sensitivity_tbl   = sensitivity_tbl,
  obj_fun           = best_val,
  calib_ids         = calib_ids,
  valid_ids         = valid_ids,
  date_run          = Sys.time(),
  OBJ = OBJ, W = W, YEAR_OUT = YEAR_OUT   # [REV]
)

# [REV] cartella e nome con funzione obiettivo e anno escluso
inputDir <- "analysis/revision_AWM/output"
dir.create(inputDir, recursive = TRUE, showWarnings = FALSE)
out_file <- file.path(inputDir,
                      paste0("ga_result_", OBJ,
                             if (!is.na(YEAR_OUT)) paste0("_loyo", YEAR_OUT) else "",
                             if (ALL_EXP) "_tutti" else "",   # [REV]
                             if (!is.na(FIXVAL)) paste0("_", EXTRA, FIXVAL) else if (!is.na(EXTRA)) paste0("_libero", EXTRA) else "",   # [REV]
                             ".rds"))
saveRDS(results_list, out_file)
cat(sprintf("Saved: %s\n", out_file))

# =============================================================================
# 9. GOF check
# =============================================================================
cumba_par_best <- cumba_par_base
for (i in seq_along(par_names))
  cumba_par_best[[par_names[i]]]$value <- best_par[i]

check_gof <- function(exp_ids, label) {
  res <- vector("list", length(exp_ids))
  names(res) <- as.character(exp_ids)
  for (iexp in exp_ids) {
    thisExp  <- soil |> filter(ID == iexp)
    thisYear <- irrigation_df |> filter(ID == iexp) |> slice_head() |> pull(YEAR)
    par_exp  <- cumba_par_best
    par_exp$FieldCapacity$value <- thisExp$FC / 100
    par_exp$WiltingPoint$value  <- thisExp$WP / 100
    res[[as.character(iexp)]] <- cumba_experiment(
      weather |> mutate(year = year(Date)) |> filter(year == thisYear),
      par_exp, estimateRad = TRUE, estimateET0 = TRUE,
      irrigationEfficiency = 1,
      irrigation_df |> filter(ID == iexp), fullOut = T
    )
  }
  out <- do.call(rbind, res) |>
    left_join(yields_all, by = c("experiment" = "ID", "doy")) |>
    group_by(experiment) |> slice_tail(n = 1) |> ungroup() |>
    filter(!is.na(yield_ref), !is.na(brix_ref))
  y_sim <- out$fruitFreshWeightAct * 0.01; y_obs <- out$yield_ref
  b_sim <- out$brixAct;                    b_obs <- out$brix_ref
  cat(sprintf("\n── %s (n=%d) ──\n", label, nrow(out)))
  cat(sprintf("  Yield: r=%.3f  RMSE=%.2f  nRMSE=%.1f%%  bias=%+.2f Mg/ha\n",
              cor(y_sim, y_obs), sqrt(mean((y_sim-y_obs)^2)),
              sqrt(mean((y_sim-y_obs)^2))/mean(y_obs)*100, mean(y_sim)-mean(y_obs)))
  cat(sprintf("  Brix:  r=%.3f  RMSE=%.3f  nRMSE=%.1f%%  bias=%+.3f °Brix\n",
              cor(b_sim, b_obs), sqrt(mean((b_sim-b_obs)^2)),
              sqrt(mean((b_sim-b_obs)^2))/mean(b_obs)*100, mean(b_sim)-mean(b_obs)))
  invisible(out |> mutate(set = label))   # [REV] restituisce le simulazioni
}

cat("\n=== GOF check ===\n")
gof <- rbind(check_gof(calib_ids, "Calibration"),   # [REV] salvate
             if (length(valid_ids) > 0) check_gof(valid_ids, "Validation"))   # [REV] niente validazione con "tutti"
saveRDS(gof, sub("\\.rds$", "_gof.rds", out_file))
cat("\nDone.\n")
