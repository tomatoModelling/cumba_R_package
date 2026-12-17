# =============================================================================
# [REV] Figura 3 (analisi di Morris) con le etichette dei parametri uguali alla Tabella 1
# (pedici: T_heat, Root_inc, f_int,max, FruWC_dec, k_0, ...) in tutti e quattro i pannelli.
# Ricostruita dagli indici salvati da Simone (Morris_main_paper.zip:
# morris_indices_by_experiment_soil.csv = mu* e sigma per uscita x suolo x esperimento x parametro).
# Stessa logica della figura del paper: classi di importanza con Natural Jenks Breaks sul mu* medio
# (GVF >= 0.84 per la resa, >= 0.90 per il Brix, come in Sensitivity.R); nei pannelli A e C
# box-plot del mu* sui 32 esperimenti x 3 suoli e punti colorati = mu* medio per suolo;
# nei pannelli B e D mu* e sigma medi sui suoli, barre = deviazione standard tra suoli.
# Sono mostrati i parametri High e Medium.
# Uso (dalla cartella principale del repository): Rscript analysis/revision_AWM/scripts/figura3_morris_rev.R
# Output: analysis/revision_AWM/output/figure_paper/Figura3_morris.png (600 dpi), .pdf, .svg (serve svglite) e .emf (serve devEMF)
# =============================================================================
suppressPackageStartupMessages({library(dplyr); library(ggplot2); library(patchwork); library(classInt); library(ggrepel)})
FIG <- "analysis/revision_AWM/output/figure_paper"; dir.create(FIG, recursive = TRUE, showWarnings = FALSE)   # [REV] percorso del repository
x <- read.csv("analysis/revision_AWM/data/morris_indices_by_experiment_soil.csv")

# simboli come in Tabella 1 (sintassi plotmath)
SIMB <- c(Theat = "T[heat]", Tcold = "T[cold]", FIntMax = "f[int*','*max]", CycleLength = "C[length]",
  TransplantingLag = "Tra[lag]", FloweringLag = "Flo[lag]", HalfIntGrowth = "Gro[half]",
  HalfIntSenescence = "Sen[half]", InitialInt = "f[int*','*ini]", RUE = "RUE", KcIni = "Kc[ini]",
  KcMax = "Kc[max]", RootIncrease = "Root[inc]", RootDepthMax = "Root[max]", RootDepthInitial = "Root[ini]",
  SoilWaterInitial = "SWC[ini]", DepletionFraction = "Dep[fra]", WaterStressSensitivity = "WS[sens]",
  FloweringSlope = "Flo[slo]", FloweringMax = "Flo[max]", k0 = "k[0]", FruitWaterContentMin = "FruWC[min]",
  FruitWaterContentMax = "FruWC[max]", FruitWaterContentInc = "FruWC[inc]", FruitWaterContentDecreaseMax = "FruWC[dec]")
stopifnot(all(unique(x$parameter) %in% names(SIMB)))
SOIL_COL <- c(clay = "red3", loam = "gold2", sand = "blue2")
IMP_COL  <- c(Medium = "#2b7bba", High = "#b2182b")

theme_fig <- theme_classic(base_size = 10) +
  theme(legend.position = "top", legend.title = element_text(size = 11),
        axis.text = element_text(colour = "grey20"))

classi <- function(d, soglia) {   # Natural Jenks Breaks sul mu* medio, come in Sensitivity.R
  m <- d |> group_by(parameter) |> summarise(muStar = mean(muStar), .groups = "drop")
  gvf <- function(v, k) { b <- classIntervals(v, k, style = "jenks"); cl <- cut(v, b$brks, include.lowest = TRUE)
    s <- sum((v - mean(v))^2); (s - sum(tapply(v, cl, function(i) sum((i - mean(i))^2)))) / s }
  k <- min((2:10)[sapply(2:10, function(n) gvf(m$muStar, n)) >= soglia])
  b <- classIntervals(m$muStar, k, style = "jenks")$brks
  m$classe <- cut(m$muStar, b, include.lowest = TRUE, labels = c("Low", "Medium", "High")[seq_len(k)])
  print(kruskal.test(muStar ~ classe, data = m))
  m
}

pannelli <- function(out, soglia, unita) {
  d <- filter(x, output == out)
  cl <- classi(d, soglia)
  tenuti <- cl |> filter(classe != "Low") |> arrange(desc(classe), desc(muStar))
  liv <- tenuti$parameter; nH <- sum(tenuti$classe == "High")
  db <- d |> filter(parameter %in% liv) |> mutate(parameter = factor(parameter, levels = liv))
  ds <- db |> group_by(parameter, soil) |> summarise(muStar = mean(muStar), .groups = "drop")
  ymax <- max(db$muStar)
  a <- ggplot(db, aes(parameter, muStar)) +
    geom_boxplot(fill = "grey95", colour = "grey55", outlier.shape = NA, linewidth = 0.3, coef = 1.5) +
    geom_point(data = ds, aes(fill = soil), shape = 21, colour = "grey15", stroke = 0.3, position = position_dodge(width = 0.6), size = 2) +
    geom_vline(xintercept = nH + 0.5, linetype = 2, colour = "grey50") +
    annotate("text", x = (nH + 1) / 2, y = ymax * 0.95, label = "High") +
    annotate("text", x = nH + (length(liv) - nH + 1) / 2, y = ymax * 0.95, label = "Medium") +
    scale_x_discrete(labels = function(v) parse(text = SIMB[v])) +
    scale_fill_manual(values = SOIL_COL, name = "Soil type") +
    labs(x = NULL, y = parse(text = paste0("mu^'*'~", unita))) + theme_fig +
    theme(axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5))
  dm <- d |> group_by(parameter, soil) |> summarise(muStar = mean(muStar), sigma = mean(sigma), .groups = "drop") |>
    group_by(parameter) |> summarise(muSD = sd(muStar), muStar = mean(muStar), sigSD = sd(sigma), sigma = mean(sigma), .groups = "drop") |>
    inner_join(select(tenuti, parameter, classe), by = "parameter") |>
    mutate(classe = factor(as.character(classe), levels = c("Medium", "High")), lab = SIMB[parameter])
  b <- ggplot(dm, aes(muStar, sigma, colour = classe)) +
    geom_errorbarh(aes(xmin = muStar - muSD, xmax = muStar + muSD), height = 0, linewidth = 0.3) +
    geom_errorbar(aes(ymin = sigma - sigSD, ymax = sigma + sigSD), width = 0, linewidth = 0.2) +
    geom_point(size = 1.5) +
    geom_label_repel(aes(label = lab), parse = TRUE, size = 2.5, label.size = 0.2, label.padding = 0.12,
                     max.overlaps = Inf, seed = 11, box.padding = 0.5, force = 5, force_pull = 0.5, min.segment.length = 0, segment.size = 0.25, show.legend = FALSE) +
    scale_colour_manual(values = IMP_COL, name = "Importance") +
    scale_y_continuous(expand = expansion(mult = c(0.15, 0.08))) +
    labs(x = parse(text = paste0("mu^'*'~", unita)), y = parse(text = paste0("sigma~", unita))) + theme_fig
  list(a, b)
}
py <- pannelli("yield_Mg_ha", 0.84, "'(Mg ha'^-1*')'")
pb <- pannelli("brix", 0.90, "'(°Brix)'")
p <- (py[[1]] + py[[2]] + pb[[1]] + pb[[2]]) + plot_layout(ncol = 2, widths = c(1.6, 1)) + plot_annotation(tag_levels = "A")
ggsave(file.path(FIG, "Figura3_morris.png"), p, width = 10, height = 7, dpi = 600)
ggsave(file.path(FIG, "Figura3_morris.pdf"), p, width = 10, height = 7)
# formati vettoriali: SVG ed EMF (devEMF). Per Word usare il PNG a 600 dpi; l'EMF va controllato prima di usarlo
if (requireNamespace("svglite", quietly = TRUE)) ggsave(file.path(FIG, "Figura3_morris.svg"), p, width = 10, height = 7)
if (requireNamespace("devEMF", quietly = TRUE)) {
  devEMF::emf(file.path(FIG, "Figura3_morris.emf"), width = 10, height = 7, emfPlus = TRUE, emfPlusFontToPath = TRUE); print(p); dev.off()  # testo convertito in tracciati: Word non deforma pedici ed etichette ruotate
} else cat("per avere anche l'EMF: install.packages('devEMF')\n")
cat("salvata", file.path(FIG, "Figura3_morris.png"), "\n")
