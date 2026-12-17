# =============================================================================
# [REV] Figura Supplementary: boxplot dei parametri calibrati nella
# leave-one-year-out (LOYO), obiettivo "equal" 0.5/0.5, Theat fisso a 45 °C.
# Un pannello per parametro (RUE, k0, FruWCdec): boxplot dei 9 valori,
# punti dei 9 anni sovrapposti. L'asse y copre l'intervallo di ricerca della
# calibrazione (bound min-max), cosi' si vede quanto poco variano i parametri.
# Con il secondo argomento "libero" l'asse si adatta ai dati (versione precedente).
# Uso (dalla cartella principale del repository, quella con DESCRIPTION):
#   Rscript analysis/revision_AWM/scripts/boxplot_parametri_loyo_rev.R equal          (asse = bound)
#   Rscript analysis/revision_AWM/scripts/boxplot_parametri_loyo_rev.R equal libero   (asse libero)
# Richiede: output/ga_result_<OBJ>_loyo<anno>.rds
# =============================================================================
suppressPackageStartupMessages({ library(ggplot2); library(dplyr); library(patchwork) })

args <- commandArgs(trailingOnly = TRUE)
OBJ  <- if (length(args) >= 1) args[1] else "equal"
ASSE <- if (length(args) >= 2) args[2] else "bound"
inputDir  <- "analysis/revision_AWM/output"
outDir    <- file.path(inputDir, "figure_paper")
dir.create(outDir, showWarnings = FALSE, recursive = TRUE)

# stesso tema delle figure del paper (cumba_figures_paper_rev.R)
theme_pub <- function(base_size = 13) {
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
      legend.title     = element_blank(),
      plot.caption     = element_text(colour = "grey50", size = rel(0.72), hjust = 1)
    )
}
COL_CALIB <- "slateblue4"

files <- list.files(inputDir, pattern = paste0("^ga_result_", OBJ, "_loyo[0-9]{4}\\.rds$"),
                    full.names = TRUE)
if (length(files) == 0) stop("Nessun file LOYO trovato in ", inputDir)
bnd <- readRDS(files[1])                       # bound della calibrazione
lo  <- bnd$lower_par; hi <- bnd$upper_par
loyo <- bind_rows(lapply(files, function(f) {
  x <- readRDS(f)
  data.frame(year = x$YEAR_OUT, parameter = names(x$best_params_named),
             value = unname(x$best_params_named))
}))

lab <- c(RUE = "RUE (g MJ\u207b\u00b9)", k0 = "k0",
         FruitWaterContentDecreaseMax = "FruWCdec")
nf <- length(unique(loyo$year))
loyo_raw <- loyo

# un pannello per parametro, stile delle Figure 4B/4C (cerchi vuoti slateblue4, tema theme_pub)
one_panel <- function(par, tag) {
  d <- loyo[loyo$parameter == par, ]
  set.seed(1)
  ggplot(d, aes(x = "", y = value)) +
    geom_boxplot(width = 0.45, outlier.shape = NA, colour = COL_CALIB,
                 fill = COL_CALIB, alpha = 0.12, linewidth = 0.4) +
    geom_point(position = position_jitter(width = 0.08, height = 0),
               shape = 21, fill = NA, size = 2.8, stroke = 0.8, colour = COL_CALIB) +
    labs(x = NULL, y = lab[[par]], tag = tag) +
    (if (ASSE == "bound") scale_y_continuous(limits = c(lo[[par]], hi[[par]]), expand = c(0, 0)) else NULL) +
    theme_pub() +
    theme(axis.ticks.x = element_blank(), axis.line.x = element_blank(),
          axis.text.x = element_blank())
}
p <- one_panel("RUE", "A") + one_panel("k0", "B") +
     one_panel("FruitWaterContentDecreaseMax", "C") +
     plot_layout(nrow = 1)

out <- file.path(outDir, paste0("figS_parametri_loyo_", OBJ, if (ASSE == "libero") "_libero" else "", ".png"))
ggsave(out, p, width = 24, height = 9, units = "cm", dpi = 600)
ggsave(sub("\\.png$", ".pdf", out), p, width = 24, height = 9, units = "cm", device = cairo_pdf)
write.csv(loyo_raw, file.path(inputDir, paste0("loyo_", OBJ, "_parametri_long.csv")), row.names = FALSE)
cat("Salvata:", out, "(", nf, "anni )\n")
