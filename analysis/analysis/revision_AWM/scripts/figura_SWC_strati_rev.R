# [REV] Figura S (R1.5): umidita' del suolo simulata per strato del modello, con le misure della sonda.
# [REV] Basato su analysis/softwarex_R2/verifica_swc.R (Simone): stesse simulazioni, stessi 5 esperimenti,
# [REV] stessa profondita' della sonda. Aggiunto solo il grafico per strato e il salvataggio.
# Eseguire dalla cartella cumba_R_package. Richiede: cumba, dplyr, tidyr, lubridate, readxl, ggplot2.
library(cumba); library(dplyr); library(lubridate); library(readxl)
library(tidyr); library(ggplot2)                                              # [REV]
data(tomatoFoggia); data(cumbaParameters)
args <- commandArgs(trailingOnly = TRUE)                                    # [REV] 9/12
PARSET <- if (length(args) >= 1) args[1] else NA                            # [REV] es. equal: parametri da ga_result_equal.rds
if (!is.na(PARSET)) {                                                       # [REV] Theat fisso a 45 + parametri calibrati
  cumbaParameters$Theat$value <- 45
  bp <- readRDS(file.path("analysis/revision_AWM/output", paste0("ga_result_", PARSET, ".rds")))$best_params_named
  for (nm in names(bp)) cumbaParameters[[nm]]$value <- unname(bp[nm])
  cat("[REV] parametri", PARSET, ": Theat 45 ", paste(names(bp), signif(bp, 4), collapse = "  "), "\n")
}
cat("versione cumba:", as.character(packageVersion("cumba")), "\n")

swc_obs <- read_excel("analysis/data/SoilWaterContent.xlsx") |>
  mutate(doy = yday(as.Date(paste(YEAR, MONTH, DAY, sep = "-")))) |>
  select(experiment = ID, year = YEAR, doy, swc = SWC)
soil <- read_excel("data-raw/Dataset_Carucci_et_al.xlsx", sheet = "Soil")[, c("ID", "FC", "WP")]

swc_exps <- c(27, 28, 29, 30, 32); years_swc <- c(2017, 2017, 2018, 2018, 2018)
SENSOR_DEPTH <- 60    # cm, come nello script delle figure
sim <- do.call(rbind, lapply(seq_along(swc_exps), function(i) {
  p <- cumbaParameters
  p$FieldCapacity$value    <- soil$FC[soil$ID == swc_exps[i]] / 100
  p$WiltingPoint$value     <- soil$WP[soil$ID == swc_exps[i]] / 100
  p$SoilWaterInitial$value <- 100
  cumba_experiment(tomatoFoggia$weather[year(tomatoFoggia$weather$DATE) == years_swc[i], ], p,
    irrigation_df = tomatoFoggia$irrigation[tomatoFoggia$irrigation$ID == swc_exps[i], ],
    irrigationEfficiency = 1, fullOut = TRUE) |>
    mutate(experiment = swc_exps[i], year = years_swc[i])                    # [REV] etichette sicure
}))
rdm <- cumbaParameters$RootDepthMax$value
d_all <- sim |> mutate(                                                       # [REV] tutte le date, non solo quelle misurate
    layer3_total  = rdm - rootState,
    layer3_sensor = pmax(pmin(SENSOR_DEPTH - rootState, layer3_total), 0),
    wc3mm_sensor  = ifelse(layer3_total > 0, wc3mm * layer3_sensor / layer3_total, 0),
    swc_sim       = (wc1mm + wc2mm + wc3mm_sensor) / (SENSOR_DEPTH * 10))
d <- d_all |> inner_join(swc_obs, by = c("experiment", "year", "doy")) |>
  filter(!is.na(swc)) |> mutate(obs = swc / 100)

cat(sprintf("\n## SWC in m3 m-3 (5 esperimenti)\nn = %d | r = %.3f | R2 = %.3f | RMSE = %.4f | nRMSE = %.1f%% della media osservata | bias = %.4f\n",
  nrow(d), cor(d$swc_sim, d$obs), cor(d$swc_sim, d$obs)^2, sqrt(mean((d$swc_sim - d$obs)^2)),
  100 * sqrt(mean((d$swc_sim - d$obs)^2)) / mean(d$obs), mean(d$swc_sim - d$obs)))

# [REV] indici di efficienza standard (R1.5), su tutti i 385 dati
s <- d$swc_sim; o <- d$obs
cat(sprintf("MAE = %.3f | d = %.2f | NSE = %.2f | KGE = %.2f\n", mean(abs(s - o)),
  1 - sum((s - o)^2) / sum((abs(s - mean(o)) + abs(o - mean(o)))^2),
  1 - sum((s - o)^2) / sum((o - mean(o))^2),
  1 - sqrt((cor(s, o) - 1)^2 + (sd(s) / sd(o) - 1)^2 + (mean(s) / mean(o) - 1)^2)))

if (!is.na(PARSET)) {   # [REV] 9/12: con i nuovi parametri solo gli indici (la figura per strato non serve)
  ind <- data.frame(n = nrow(d), r = cor(s, o), RMSE = sqrt(mean((s - o)^2)), nRMSE = 100 * sqrt(mean((s - o)^2)) / mean(o),
                    bias = mean(s - o), MAE = mean(abs(s - o)),
                    d = 1 - sum((s - o)^2) / sum((abs(s - mean(o)) + abs(o - mean(o)))^2),
                    NSE = 1 - sum((s - o)^2) / sum((o - mean(o))^2))
  write.csv(ind, file.path("analysis/revision_AWM/output", paste0("SWC_indici_", PARSET, ".csv")), row.names = FALSE)
  print(ind, digits = 3); quit(save = "no")
}
# [REV] ---- figura per strato ----
lab_exp <- function(e, y) paste0("Esperimento ", e, " (", y, ")")
lines_df <- d_all |>
  transmute(experiment, year, doy,
            `Strato 1 (0-3 cm)` = wc1, `Strato 2 (zona radicale)` = wc2,
            `Strato 3 (sotto le radici)` = wc3, `Simulato 0-60 cm` = swc_sim) |>
  pivot_longer(-c(experiment, year, doy), names_to = "serie", values_to = "swc") |>
  mutate(serie = factor(serie, levels = c("Strato 1 (0-3 cm)", "Strato 2 (zona radicale)",
                                          "Strato 3 (sotto le radici)", "Simulato 0-60 cm")),
         panel = lab_exp(experiment, year))
obs_df  <- d |> mutate(panel = lab_exp(experiment, year))
soil_df <- soil |> filter(ID %in% swc_exps) |>
  mutate(panel = lab_exp(ID, years_swc[match(ID, swc_exps)]), FC = FC / 100, WP = WP / 100)
pal <- c("Strato 1 (0-3 cm)" = "#9ecae1", "Strato 2 (zona radicale)" = "#3182bd",
         "Strato 3 (sotto le radici)" = "#08519c", "Simulato 0-60 cm" = "#B8860B")
g <- ggplot() +
  geom_hline(data = soil_df, aes(yintercept = FC), linetype = "dashed", colour = "grey50", linewidth = 0.3) +
  geom_hline(data = soil_df, aes(yintercept = WP), linetype = "dotted", colour = "grey50", linewidth = 0.3) +
  geom_line(data = lines_df, aes(doy, swc, colour = serie,
                                 linewidth = serie == "Simulato 0-60 cm")) +
  geom_point(data = obs_df, aes(doy, obs, shape = "Misurato (sonda 0-60 cm)"), size = 1.3) +
  scale_colour_manual(values = pal, name = NULL) +
  scale_linewidth_manual(values = c(`FALSE` = 0.45, `TRUE` = 0.9), guide = "none") +
  scale_shape_manual(values = 16, name = NULL) +
  facet_wrap(~ panel, ncol = 2, scales = "free_x") +
  labs(x = "Giorno dell'anno", y = expression("Contenuto idrico del suolo (m"^3*" m"^-3*")"),
       caption = "Linea tratteggiata: capacita' di campo; punteggiata: punto di appassimento") +
  theme_bw(base_size = 10) +
  theme(legend.position = "bottom", panel.grid.minor = element_blank()) +
  guides(colour = guide_legend(nrow = 2))
dir.create("analysis/revision_AWM/output", showWarnings = FALSE)
ggsave("analysis/revision_AWM/output/FigS_SWC_strati.png", g, width = 18, height = 20, units = "cm", dpi = 300)
write.csv(lines_df |> select(-panel), "analysis/revision_AWM/output/FigS_SWC_strati_dati.csv", row.names = FALSE)
cat("salvati: FigS_SWC_strati.png, FigS_SWC_strati_dati.csv\n")
