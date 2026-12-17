# Verifica 4/4 - esperimento di scenario, fronte di Pareto e Table 3, con cumba 0.1.0 (CRAN)
# Eseguire dalla cartella cumba_R_package. Richiede: cumba, dplyr, lubridate, lme4.
# RERUN = FALSE: legge i risultati salvati (analysis/data/results_irrigation_optimizer_calibrated.rds), pochi secondi.
# RERUN = TRUE : riesegue le 256 x 22 = 5632 simulazioni con il pacchetto installato (circa 30-60 minuti).
#
# REVISIONE AWM (dicembre 2026): copia di analysis/softwarex_R2/verifica_scenario_pareto.R
# con le sole modifiche necessarie, segnate con "# [REV]":
#   - opzione SOIL da riga di comando: riferimento (0.35/0.15, come nel paper) oppure
#     i tre suoli dell'analisi di Morris (sabbioso, franco, argilloso)   -> R2.3, R1.2
#   - per i suoli nuovi le simulazioni vengono rieseguite (in parallelo) e salvate
#   - nuova sezione: fronte di Pareto anno per anno e variabilita' tra anni -> R2.3
#   - nomi dei file di output con il suolo
# Uso: Rscript verifica_scenario_pareto_rev.R riferimento   (oppure sabbioso, franco, argilloso)
args  <- commandArgs(trailingOnly = TRUE)                                   # [REV]
SOIL  <- if (length(args) >= 1) args[1] else "riferimento"                   # [REV]
SOILS <- list(riferimento = c(FC = 0.35, WP = 0.15),                         # [REV] suolo del paper
              sabbioso    = c(FC = 0.12, WP = 0.045),                        # [REV] suoli di Morris
              franco      = c(FC = 0.25, WP = 0.12),
              argilloso   = c(FC = 0.36, WP = 0.22))
if (!SOIL %in% names(SOILS)) stop("SOIL deve essere: ", paste(names(SOILS), collapse = ", "))
RERUN <- SOIL != "riferimento"   # [REV] il riferimento usa le simulazioni salvate, come nell'originale
PARSET <- if (length(args) >= 2) args[2] else NA   # [REV] es. equal: parametri da ga_result_<PARSET>.rds (calibrazione 18/14)
if (!is.na(PARSET)) RERUN <- TRUE                  # [REV] parametri diversi: simulazioni da rifare
TAG <- if (is.na(PARSET)) SOIL else paste0(SOIL, "_", PARSET)   # [REV] nome dei file salvati
library(cumba); library(dplyr); library(lubridate); library(lme4)
data(cumbaParameters)
cat("versione cumba:", as.character(packageVersion("cumba")), " | RERUN =", RERUN,
    "| suolo:", SOIL, "FC", SOILS[[SOIL]]["FC"], "WP", SOILS[[SOIL]]["WP"], "\n")   # [REV]

## ---- impostazioni dell'esperimento (come in analysis/original_scripts/optimizeTomatoCultivation.R) ----
LEVELS <- c(0.6, 0.7, 0.8, 0.9)           # wsLevel per ciascuna fase
DOYS   <- c(110, 115, 120, 125)           # date di trapianto
par_sc <- cumbaParameters
par_sc$CycleLength$value          <- cumbaParameters$CycleLength$value + 150   # 1260 gradi-giorno
par_sc$FieldCapacity$value        <- SOILS[[SOIL]]["FC"]   # [REV] era 0.35
par_sc$WiltingPoint$value         <- SOILS[[SOIL]]["WP"]   # [REV] era 0.15
par_sc$FruitWaterContentMax$value <- 0.905
if (!is.na(PARSET)) {   # [REV] i parametri calibrati del set scelto (dal 9/12: RUE, k0, FruWCdec; Theat fisso a 45)
  par_sc$Theat$value <- 45
  bp <- readRDS(file.path("analysis/revision_AWM/output", paste0("ga_result_", PARSET, ".rds")))$best_params_named
  for (nm in names(bp)) par_sc[[nm]]$value <- unname(bp[nm])
  cat("[REV] parametri", PARSET, ":", paste(names(bp), signif(bp, 4), collapse = "  "), "\n")
}
TURN_MIN <- 2L; STOP_CYCLE <- 90; EFFICIENCY <- 0.9

run_design <- function() {
  weather <- read.csv("analysis/private/weather_foggia.csv") |>
    mutate(Tx = TMAX, Tn = TMIN, P = RAIN, Site = "Foggia", Lat = 41,
           DATE = as.Date(MDATE, format = "%m/%d/%Y")) |>
    filter(year(DATE) >= 2000)
  g <- expand.grid(td = DOYS, ri = LEVELS, r = LEVELS, v = LEVELS)
  bind_rows(parallel::mclapply(seq_len(nrow(g)), mc.cores = if (.Platform$OS.type == "windows") 1L else max(1L, parallel::detectCores() - 1L), function(i) {   # [REV] in parallelo (era lapply); su Windows un core solo
    sim <- cumba_scenario(weather, par_sc, estimateRad = TRUE, estimateET0 = TRUE,
      irrigationStrategy = list(vegetative   = list(wsLevel = g$v[i],  turnMin = TURN_MIN),
                                reproductive = list(wsLevel = g$r[i],  turnMin = TURN_MIN),
                                ripening     = list(wsLevel = g$ri[i], turnMin = TURN_MIN)),
      irrigationStopCycle = STOP_CYCLE, transplantingDOY = g$td[i],
      irrigationEfficiency = EFFICIENCY, fullOut = TRUE)
    irr <- sim |> group_by(year) |> filter(cycleCompletion < 100) |>
      summarise(n_irrigation = sum(irrigation > 0), irrigation = sum(irrigation), .groups = "drop")
    # raccolta = primo giorno con ciclo completato al 100%
    sim |> group_by(year) |> filter(cycleCompletion >= 100) |> slice_head(n = 1) |> ungroup() |>
      transmute(year, yield = fruitFreshWeightAct / 100, brix = brixAct, harvestDOY = doy) |>
      left_join(irr, by = "year") |>
      mutate(iwue = yield / irrigation, vegetativeWS = g$v[i], reproductiveWS = g$r[i],
             ripeningWS = g$ri[i], transplantingDOY = g$td[i])
  }))
}
res <- if (RERUN) run_design() else readRDS("analysis/data/results_irrigation_optimizer_calibrated.rds")
OUT <- "analysis/revision_AWM/output"; dir.create(OUT, recursive = TRUE, showWarnings = FALSE)   # [REV]
if (RERUN) saveRDS(res, file.path(OUT, paste0("pareto_sim_", TAG, ".rds")))                      # [REV]
cat("simulazioni annuali:", nrow(res), "| anni:", length(unique(res$year)), "\n")

## ---- medie su 22 anni per strategia ----
agg <- res |> group_by(vegetativeWS, reproductiveWS, ripeningWS, transplantingDOY) |>
  summarise(yield = mean(yield), brix = mean(brix), irrigation = mean(irrigation),
            events = mean(n_irrigation), iwue = mean(iwue), .groups = "drop")

## ---- fronte di Pareto: 5 obiettivi (max resa, Brix, IWUE; min irrigazione, eventi) ----
O <- cbind(agg$yield, agg$brix, agg$iwue, -agg$irrigation, -agg$events)
agg$pareto <- !sapply(seq_len(nrow(O)), function(i)
  any(apply(O, 1, function(o) all(o >= O[i, ]) && any(o > O[i, ]))))
front <- agg[agg$pareto, ]
cat("\n## FRONTE DI PARETO\nstrategie:", nrow(agg), "| non dominate:", nrow(front), "\n")
cat("per wsLevel vegetativo:   ", paste(names(table(front$vegetativeWS)),   table(front$vegetativeWS),   sep = ":", collapse = "  "), "\n")
cat("per wsLevel riproduttivo: ", paste(names(table(front$reproductiveWS)), table(front$reproductiveWS), sep = ":", collapse = "  "), "\n")
cat("per wsLevel maturazione:  ", paste(names(table(front$ripeningWS)),     table(front$ripeningWS),     sep = ":", collapse = "  "), "\n")
cat("per data di trapianto:    ", paste(names(table(front$transplantingDOY)), table(front$transplantingDOY), sep = ":", collapse = "  "), "\n")
rng <- function(x, d) sprintf(paste0("%.", d, "f-%.", d, "f"), min(x), max(x))
cat(sprintf("intervalli, tutte le 256: resa %s | Brix %s | irrigazione %s | eventi %s | IWUE %s\n",
    rng(agg$yield, 1), rng(agg$brix, 2), rng(agg$irrigation, 0), rng(agg$events, 1), rng(agg$iwue, 3)))
cat(sprintf("intervalli, fronte:       resa %s | Brix %s | irrigazione %s | eventi %s | IWUE %s\n",
    rng(front$yield, 1), rng(front$brix, 2), rng(front$irrigation, 0), rng(front$events, 1), rng(front$iwue, 3)))

## ---- punto ideale e compromesso (normalizzazione min-max sul fronte, pesi uguali) ----
n01 <- function(x) (x - min(x)) / (max(x) - min(x))
Z <- cbind(n01(front$yield), n01(front$brix), n01(front$iwue), 1 - n01(front$irrigation), 1 - n01(front$events))
front$dist <- sqrt(rowSums((1 - Z)^2))
row <- function(d, lab) cat(sprintf("%-28s %.1f/%.1f/%.1f DOY %d | resa %.1f | Brix %.2f | irrig. %.0f mm | eventi %.1f | IWUE %.3f\n",
  lab, d$vegetativeWS, d$reproductiveWS, d$ripeningWS, d$transplantingDOY, d$yield, d$brix, d$irrigation, d$events, d$iwue))
cat("\n## TABLE 3 (strategie scelte sul fronte)\n")
row(front[which.max(front$yield), ],      "Resa massima")
row(front[which.max(front$iwue), ],       "IWUE massima")
row(front[which.min(front$dist), ],       "Compromesso (punto ideale)")
row(front[which.max(front$brix), ],       "Brix massimo")
row(front[which.min(front$irrigation), ], "Acqua minima")
cat("distanza del compromesso dal punto ideale:", round(min(front$dist), 3),
    "| seconda strategia piu' vicina:", round(sort(front$dist)[2], 3), "\n")

## ---- effetti per fase (modello misto, anno come effetto casuale; tutte le 256) ----
d <- res |> mutate(across(c(vegetativeWS, reproductiveWS, ripeningWS, transplantingDOY), factor))
f <- function(y) fixef(lmer(as.formula(paste(y, "~ vegetativeWS + reproductiveWS + ripeningWS + transplantingDOY + (1|year)")), data = d))
fy <- f("yield"); fb <- f("brix"); fi <- f("irrigation")
cat("\n## EFFETTI wsLevel 0.9 rispetto a 0.6\n")
cat(sprintf("resa (Mg/ha):      vegetativa %+.2f | riproduttiva %+.2f | maturazione %+.2f\n", fy["vegetativeWS0.9"], fy["reproductiveWS0.9"], fy["ripeningWS0.9"]))
cat(sprintf("Brix (gradi):      vegetativa %+.3f | riproduttiva %+.3f | maturazione %+.3f\n", fb["vegetativeWS0.9"], fb["reproductiveWS0.9"], fb["ripeningWS0.9"]))
cat(sprintf("irrigazione (mm):  vegetativa %+.1f | riproduttiva %+.1f | maturazione %+.1f\n", fi["vegetativeWS0.9"], fi["reproductiveWS0.9"], fi["ripeningWS0.9"]))
cat(sprintf("trapianto DOY 125 rispetto a 110: resa %+.2f Mg/ha | Brix %+.3f\n", fy["transplantingDOY125"], fb["transplantingDOY125"]))

## ---- [REV] fronte di Pareto anno per anno (R2.3) ----
# stessi 5 obiettivi, calcolati sui valori di ciascun anno invece che sulle medie dei 22 anni
dominated <- function(O) sapply(seq_len(nrow(O)), function(i)
  any(apply(O, 1, function(o) all(o >= O[i, ]) && any(o > O[i, ]))))
per_year <- res |> group_by(year) |> group_modify(function(x, k) {
  Oy <- cbind(x$yield, x$brix, x$iwue, -x$irrigation, -x$n_irrigation)
  mutate(x, pareto_year = !dominated(Oy))
}) |> ungroup()
freq <- per_year |> group_by(vegetativeWS, reproductiveWS, ripeningWS, transplantingDOY) |>
  summarise(anni_sul_fronte = sum(pareto_year), anni = n(),
            yield_p10 = quantile(yield, .1), yield_p50 = median(yield), yield_p90 = quantile(yield, .9), yield_min = min(yield),
            brix_p10 = quantile(brix, .1), brix_p50 = median(brix), brix_p90 = quantile(brix, .9),
            irr_p10 = quantile(irrigation, .1), irr_p50 = median(irrigation), irr_p90 = quantile(irrigation, .9), irr_max = max(irrigation),
            .groups = "drop")
agg <- agg |> left_join(freq, by = c("vegetativeWS", "reproductiveWS", "ripeningWS", "transplantingDOY"))
cat("\n## FRONTE ANNO PER ANNO\n")
cat("strategie non dominate per anno: mediana", median(table(per_year$year[per_year$pareto_year])),
    "| min", min(table(per_year$year[per_year$pareto_year])), "| max", max(table(per_year$year[per_year$pareto_year])), "\n")
cat("strategie del fronte medio sul fronte annuale in almeno 11 anni su 22:",
    sum(agg$pareto & agg$anni_sul_fronte >= 11), "su", sum(agg$pareto), "\n")
cat("\n## STRATEGIE DI TABLE 3: anni sul fronte e variabilita' tra anni (p10 / mediana / p90)\n")
sel <- list("Resa massima" = which.max(front$yield), "IWUE massima" = which.max(front$iwue),
            "Compromesso" = which.min(front$dist), "Brix massimo" = which.max(front$brix),
            "Acqua minima" = which.min(front$irrigation))
for (lab in names(sel)) {
  d1 <- front[sel[[lab]], ]
  a1 <- agg |> filter(vegetativeWS == d1$vegetativeWS, reproductiveWS == d1$reproductiveWS,
                      ripeningWS == d1$ripeningWS, transplantingDOY == d1$transplantingDOY)
  cat(sprintf("%-13s %.1f/%.1f/%.1f DOY %d | fronte %2d/22 anni | resa %.1f/%.1f/%.1f (min %.1f) | Brix %.2f/%.2f/%.2f | irrig. %.0f/%.0f/%.0f mm\n",
      lab, d1$vegetativeWS, d1$reproductiveWS, d1$ripeningWS, d1$transplantingDOY, a1$anni_sul_fronte,
      a1$yield_p10, a1$yield_p50, a1$yield_p90, a1$yield_min, a1$brix_p10, a1$brix_p50, a1$brix_p90,
      a1$irr_p10, a1$irr_p50, a1$irr_p90))
}

write.csv(agg, file.path(OUT, paste0("pareto_strategie_", TAG, ".csv")), row.names = FALSE)                  # [REV]
write.csv(per_year, file.path(OUT, paste0("pareto_per_anno_", TAG, ".csv")), row.names = FALSE)              # [REV]
saveRDS(list(fy = fy, fb = fb, fi = fi), file.path(OUT, paste0("pareto_lmm_", TAG, ".rds")))                 # [REV]
cat("\nsalvati in", OUT, ": pareto_strategie_", SOIL, ".csv, pareto_per_anno_", SOIL, ".csv\n", sep = "")
