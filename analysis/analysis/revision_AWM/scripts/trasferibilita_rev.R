# =============================================================================
# [REV] R1.2 - Analisi di trasferibilita' (dicembre 2026)
# Esperimento di scenario come in verifica_scenario_pareto_rev.R (stesse impostazioni:
# suolo di riferimento FC 0.35 / WP 0.15, CycleLength +150, FruWCmax 0.905, turno 2 giorni,
# stop al 90% del ciclo, efficienza 0.9, parametri della calibrazione 18/14, Theat 45),
# ma con meteo PUBBLICO Open-Meteo 2000-2021 di altre localita'.
#   VARIANTE = base       -> 256 strategie (Pareto completa)
#   VARIANTE = RUE_min, RUE_max, k0_min, k0_max, FruWCdec_min, FruWCdec_max
#              -> un parametro al minimo/massimo dell'intervallo di calibrazione,
#                 64 strategie (trapianto DOY 110), per la sensibilita' ai parametri
# Uso (dalla cartella principale del repository):
#   Rscript analysis/revision_AWM/scripts/trasferibilita_rev.R badajoz base
#   (localita': badajoz, kairouan, foggia_openmeteo)
# Meteo: analysis/revision_AWM/data/meteo_trasferibilita/meteo_<localita>.csv (MDATE, TMAX, TMIN, RAIN, LAT, LON)
# Output: analysis/revision_AWM/output/trasf_<localita>_<variante>.rds
# =============================================================================
args <- commandArgs(trailingOnly = TRUE)
SITE <- if (length(args) >= 1) args[1] else "badajoz"
VAR  <- if (length(args) >= 2) args[2] else "base"
library(cumba); library(dplyr); library(lubridate)
data(cumbaParameters)

LEVELS <- c(0.6, 0.7, 0.8, 0.9)
DOYS   <- if (VAR == "base") c(110, 115, 120, 125) else 110
par_sc <- cumbaParameters
par_sc$CycleLength$value          <- cumbaParameters$CycleLength$value + 150
par_sc$FieldCapacity$value        <- 0.35
par_sc$WiltingPoint$value         <- 0.15
par_sc$FruitWaterContentMax$value <- 0.905
par_sc$Theat$value <- 45
bp <- readRDS("analysis/revision_AWM/output/ga_result_equal.rds")$best_params_named   # calibrazione 18/14
for (nm in names(bp)) par_sc[[nm]]$value <- unname(bp[nm])
if (VAR != "base") {   # un parametro al limite dell'intervallo di calibrazione
  nm  <- c(RUE = "RUE", k0 = "k0", FruWCdec = "FruitWaterContentDecreaseMax")[sub("_(min|max)$", "", VAR)]
  lim <- sub("^.*_", "", VAR)
  par_sc[[nm]]$value <- par_sc[[nm]][[lim]]
}
cat("localita':", SITE, "| variante:", VAR, "\n")
cat("parametri:", paste(c("RUE", "k0", "FruitWaterContentDecreaseMax", "KcIni", "Theat"),
    sapply(c("RUE", "k0", "FruitWaterContentDecreaseMax", "KcIni", "Theat"), function(n) signif(par_sc[[n]]$value, 4)), collapse = "  "), "\n")
TURN_MIN <- 2L; STOP_CYCLE <- 90; EFFICIENCY <- 0.9

weather <- read.csv(file.path("analysis/revision_AWM/data/meteo_trasferibilita", paste0("meteo_", SITE, ".csv"))) |>
  mutate(Tx = TMAX, Tn = TMIN, P = RAIN, Site = SITE, Lat = LAT,
         DATE = as.Date(MDATE, format = "%m/%d/%Y")) |>
  filter(year(DATE) >= 2000)
g <- expand.grid(td = DOYS, ri = LEVELS, r = LEVELS, v = LEVELS)
res <- bind_rows(parallel::mclapply(seq_len(nrow(g)), mc.cores = if (.Platform$OS.type == "windows") 1L else max(1L, parallel::detectCores() - 1L), function(i) {
  sim <- cumba_scenario(weather, par_sc, estimateRad = TRUE, estimateET0 = TRUE,
    irrigationStrategy = list(vegetative   = list(wsLevel = g$v[i],  turnMin = TURN_MIN),
                              reproductive = list(wsLevel = g$r[i],  turnMin = TURN_MIN),
                              ripening     = list(wsLevel = g$ri[i], turnMin = TURN_MIN)),
    irrigationStopCycle = STOP_CYCLE, transplantingDOY = g$td[i],
    irrigationEfficiency = EFFICIENCY, fullOut = TRUE)
  irr <- sim |> group_by(year) |> filter(cycleCompletion < 100) |>
    summarise(n_irrigation = sum(irrigation > 0), irrigation = sum(irrigation), .groups = "drop")
  sim |> group_by(year) |> filter(cycleCompletion >= 100) |> slice_head(n = 1) |> ungroup() |>
    transmute(year, yield = fruitFreshWeightAct / 100, brix = brixAct, harvestDOY = doy) |>
    left_join(irr, by = "year") |>
    mutate(iwue = yield / irrigation, vegetativeWS = g$v[i], reproductiveWS = g$r[i],
           ripeningWS = g$ri[i], transplantingDOY = g$td[i])
}))
OUT <- "analysis/revision_AWM/output"; dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
saveRDS(res, file.path(OUT, paste0("trasf_", SITE, "_", VAR, ".rds")))
cat("simulazioni annuali:", nrow(res), "| anni con raccolta:", length(unique(res$year)), "\n")
