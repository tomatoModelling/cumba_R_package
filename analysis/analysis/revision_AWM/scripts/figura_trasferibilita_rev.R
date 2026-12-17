# =============================================================================
# [REV] R1.2 - Figura Supplementary S5.4: trasferibilita' a suoli/climi e parametri
# Effetto di ciascuna soglia di stress (da 0.6 a 0.9) su resa, Brix e irrigazione
# stimato con il modello misto (anno casuale) sulle 64 combinazioni di soglie al trapianto DOY 110.
# Punto = parametri calibrati (18/14); barra = intervallo tra i 7 set di parametri
# (calibrato + RUE, k0, FruWCdec al minimo e al massimo dell'intervallo di calibrazione).
# Foggia (stazione, suolo franco, sabbioso e argilloso) = simulazioni della Pareto del paper, solo parametri calibrati.
# Prima: trasferibilita_rev.R (tutte le localita' e varianti).
# Uso: Rscript analysis/revision_AWM/scripts/figura_trasferibilita_rev.R
# Output: analysis/revision_AWM/output/figure_paper/figS_trasferibilita.png (e .pdf)
# =============================================================================
suppressPackageStartupMessages({library(dplyr); library(lme4); library(ggplot2); library(patchwork)})
OUT <- "analysis/revision_AWM/output"; FIG <- file.path(OUT, "figure_paper"); dir.create(FIG, recursive = TRUE, showWarnings = FALSE)   # [REV] percorso del repository

theme_pub <- function(base_size = 13) {   # come in cumba_figures_paper_rev.R
  theme_classic(base_size = base_size) %+replace%
    theme(
      axis.line        = element_line(colour = "grey40", linewidth = 0.35),
      axis.ticks       = element_line(colour = "grey40", linewidth = 0.30),
      axis.text        = element_text(colour = "grey20", size = rel(0.90)),
      axis.title       = element_text(colour = "grey10", size = rel(0.95)),
      strip.background = element_blank(),
      strip.text       = element_text(face = "plain", size = rel(0.85)),
      panel.spacing    = unit(0.7, "lines"),
      legend.position  = "bottom",
      legend.key.width = unit(1.2, "cm"),
      legend.text      = element_text(size = rel(0.85)),
      legend.title     = element_blank(),
      plot.title       = element_text(face = "bold", hjust = 0, size = rel(1.05)),
      plot.subtitle    = element_text(colour = "grey40", hjust = 0, size = rel(0.85)),
      plot.caption     = element_text(colour = "grey50", size = rel(0.72), hjust = 1)
    )
}

effetti <- function(res) {
  d <- res |> filter(transplantingDOY == 110, is.finite(iwue)) |>
    mutate(across(c(vegetativeWS, reproductiveWS, ripeningWS), factor))
  bind_rows(lapply(c(yield = "yield", brix = "brix", irrigation = "irrigation"), function(y) {
    fe <- fixef(lmer(as.formula(paste(y, "~ vegetativeWS + reproductiveWS + ripeningWS + (1|year)")), data = d))
    tibble(variabile = y, fase = c("Vegetative", "Reproductive", "Ripening"),
           effetto = unname(fe[c("vegetativeWS0.9", "reproductiveWS0.9", "ripeningWS0.9")]))
  }))
}
SITI <- c(foggia_stazione = "Foggia, loam", foggia_sabbioso = "Foggia, sand", foggia_argilloso = "Foggia, clay",
          foggia_openmeteo = "Foggia, loam (Open-Meteo)",
          badajoz = "Badajoz, Spain", kairouan = "Kairouan, Tunisia")
VARS <- c("base", "RUE_min", "RUE_max", "k0_min", "k0_max", "FruWCdec_min", "FruWCdec_max")
e <- bind_rows(lapply(names(SITI), function(s) {
  st <- c(foggia_stazione = "riferimento", foggia_sabbioso = "sabbioso", foggia_argilloso = "argilloso")
  if (s %in% names(st))   # meteo della stazione: Pareto del paper sui 3 suoli, parametri calibrati
    return(mutate(effetti(readRDS(file.path(OUT, sprintf("pareto_sim_%s_equal.rds", st[s])))), sito = s, variante = "base"))
  bind_rows(lapply(VARS, function(v) mutate(effetti(readRDS(file.path(OUT, sprintf("trasf_%s_%s.rds", s, v)))), sito = s, variante = v)))
}))
s <- e |> group_by(sito, variabile, fase) |>
  summarise(cal = effetto[variante == "base"], lo = min(effetto), hi = max(effetto), n = n(), .groups = "drop") |>
  mutate(lo = ifelse(n > 1, lo, NA), hi = ifelse(n > 1, hi, NA),
         sito = factor(SITI[sito], levels = SITI),
         fase = factor(fase, levels = c("Vegetative", "Reproductive", "Ripening")))
write.csv(s, file.path(OUT, "trasf_effetti_figura.csv"), row.names = FALSE)

COLS <- c("slateblue4", "goldenrod3", "sienna4", "slateblue1", "darkorange3", "firebrick4"); names(COLS) <- SITI
SHP  <- c(1, 1, 1, 0, 2, 5); names(SHP) <- SITI
pan <- function(v, lab) {
  ggplot(filter(s, variabile == v), aes(fase, cal, colour = sito, shape = sito)) +
    geom_hline(yintercept = 0, colour = "grey70", linewidth = 0.3) +
    geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.15, linewidth = 0.45,
                  position = position_dodge(width = 0.75), na.rm = TRUE) +
    geom_point(size = 2.6, stroke = 0.9, position = position_dodge(width = 0.75)) +
    scale_colour_manual(values = COLS) + scale_shape_manual(values = SHP) +
    labs(x = NULL, y = lab) + theme_pub()
}
p <- pan("yield", expression("Yield effect (Mg ha"^-1*")")) +
     pan("brix", "Brix effect (°Brix)") +
     pan("irrigation", "Irrigation effect (mm)") +
     plot_layout(ncol = 3, guides = "collect") + plot_annotation(tag_levels = "A") &
     theme(legend.position = "bottom") & guides(colour = guide_legend(nrow = 1), shape = guide_legend(nrow = 1))
ggsave(file.path(FIG, "figS_trasferibilita.png"), p, width = 13, height = 4.8, dpi = 300)
ggsave(file.path(FIG, "figS_trasferibilita.pdf"), p, width = 13, height = 4.8)
cat("salvata", file.path(FIG, "figS_trasferibilita.png"), "\n")
print(as.data.frame(s), digits = 3)
