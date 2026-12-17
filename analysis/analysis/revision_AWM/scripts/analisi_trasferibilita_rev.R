# =============================================================================
# [REV] R1.2 - Riassunto dell'analisi di trasferibilita' (dicembre 2026)
# Legge le simulazioni di trasferibilita_rev.R e, per confronto, quelle della
# Pareto di riferimento con il meteo della stazione di Foggia
# (analysis/revision_AWM/output/pareto_sim_riferimento_equal.rds).
# Stesse definizioni di verifica_scenario_pareto_rev.R: 5 obiettivi, medie su 22 anni,
# compromesso = punto del fronte piu' vicino al punto ideale, modello misto con anno casuale.
# Uso: Rscript analysis/revision_AWM/scripts/analisi_trasferibilita_rev.R
# Output: analysis/revision_AWM/output/trasf_riepilogo_pareto.csv, trasf_riepilogo_sensibilita.csv
# =============================================================================
suppressPackageStartupMessages({library(dplyr); library(lme4)})
OUT <- "analysis/revision_AWM/output"
dominated <- function(O) sapply(seq_len(nrow(O)), function(i)
  any(apply(O, 1, function(o) all(o >= O[i, ]) && any(o > O[i, ]))))
n01 <- function(x) (x - min(x)) / (max(x) - min(x))
keys <- c("vegetativeWS", "reproductiveWS", "ripeningWS", "transplantingDOY")
lab  <- function(d) sprintf("%.1f/%.1f/%.1f DOY%d", d$vegetativeWS, d$reproductiveWS, d$ripeningWS, d$transplantingDOY)

analizza <- function(res) {
  res <- res |> filter(is.finite(iwue))
  agg <- res |> group_by(across(all_of(keys))) |>
    summarise(yield = mean(yield), brix = mean(brix), irrigation = mean(irrigation),
              events = mean(n_irrigation), iwue = mean(iwue), .groups = "drop")
  O <- cbind(agg$yield, agg$brix, agg$iwue, -agg$irrigation, -agg$events)
  agg$pareto <- !dominated(O)
  front <- agg[agg$pareto, ]
  Z <- cbind(n01(front$yield), n01(front$brix), n01(front$iwue), 1 - n01(front$irrigation), 1 - n01(front$events))
  comp <- front[which.min(sqrt(rowSums((1 - Z)^2))), ]
  # anni in cui il compromesso e' non dominato
  py <- res |> group_by(year) |> group_modify(function(x, k)
    mutate(x, pf = !dominated(cbind(x$yield, x$brix, x$iwue, -x$irrigation, -x$n_irrigation)))) |> ungroup()
  cy <- py |> semi_join(comp, by = keys)
  d <- res |> mutate(across(all_of(keys), factor))
  fm <- if (length(unique(res$transplantingDOY)) > 1) "~ vegetativeWS + reproductiveWS + ripeningWS + transplantingDOY + (1|year)"
        else "~ vegetativeWS + reproductiveWS + ripeningWS + (1|year)"
  f <- function(y) fixef(lmer(as.formula(paste(y, fm)), data = d))
  fy <- f("yield"); fb <- f("brix"); fi <- f("irrigation")
  tibble(anni = length(unique(res$year)),
         resa_media = mean(agg$yield), brix_medio = mean(agg$brix), irr_media = mean(agg$irrigation),
         strategie = nrow(agg), fronte = nrow(front),
         compromesso = lab(comp), comp_resa = comp$yield, comp_brix = comp$brix, comp_irr = comp$irrigation,
         comp_anni_fronte = sum(cy$pf),
         resa_veg = fy["vegetativeWS0.9"], resa_rep = fy["reproductiveWS0.9"], resa_rip = fy["ripeningWS0.9"],
         brix_veg = fb["vegetativeWS0.9"], brix_rep = fb["reproductiveWS0.9"], brix_rip = fb["ripeningWS0.9"],
         irr_veg = fi["vegetativeWS0.9"], irr_rep = fi["reproductiveWS0.9"], irr_rip = fi["ripeningWS0.9"],
         rep_domina_resa = abs(fy["reproductiveWS0.9"]) > max(abs(fy[c("vegetativeWS0.9", "ripeningWS0.9")])),
         rep_domina_brix = abs(fb["reproductiveWS0.9"]) > max(abs(fb[c("vegetativeWS0.9", "ripeningWS0.9")])))
}
carica <- function(site, var) {
  if (site == "foggia_stazione") {
    r <- readRDS(file.path(OUT, "pareto_sim_riferimento_equal.rds"))
    if (var != "base") return(NULL)
    return(r)
  }
  f <- file.path(OUT, sprintf("trasf_%s_%s.rds", site, var))
  if (file.exists(f)) readRDS(f) else NULL
}
SITES <- c("foggia_stazione", "foggia_openmeteo", "badajoz", "kairouan")
VARS  <- c("RUE_min", "RUE_max", "k0_min", "k0_max", "FruWCdec_min", "FruWCdec_max")

# 1) Pareto completa (256 strategie) per localita'
pa <- bind_rows(lapply(SITES, function(s) { r <- carica(s, "base"); if (is.null(r)) NULL else mutate(analizza(r), localita = s, .before = 1) }))
write.csv(pa, file.path(OUT, "trasf_riepilogo_pareto.csv"), row.names = FALSE)
cat("## PARETO 256 strategie, parametri 18/14, suolo di riferimento\n"); print(as.data.frame(pa), digits = 3)

# 2) Sensibilita' ai parametri: 64 strategie (DOY 110), un parametro al min/max
se <- bind_rows(lapply(setdiff(SITES, "foggia_stazione"), function(s) {
  b <- carica(s, "base"); if (is.null(b)) return(NULL)
  rows <- list(mutate(analizza(filter(b, transplantingDOY == 110)), localita = s, variante = "calibrato", .before = 1))
  for (v in VARS) { r <- carica(s, v); if (!is.null(r)) rows[[v]] <- mutate(analizza(r), localita = s, variante = v, .before = 1) }
  bind_rows(rows)
}))
write.csv(se, file.path(OUT, "trasf_riepilogo_sensibilita.csv"), row.names = FALSE)
cat("\n## SENSIBILITA' AI PARAMETRI (64 strategie, DOY 110)\n")
print(as.data.frame(se |> select(localita, variante, resa_media, brix_medio, compromesso, comp_anni_fronte,
                                 resa_veg, resa_rep, resa_rip, brix_veg, brix_rep, brix_rip, rep_domina_resa, rep_domina_brix)), digits = 3)
