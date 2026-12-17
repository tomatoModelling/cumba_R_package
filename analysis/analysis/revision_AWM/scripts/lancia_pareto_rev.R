# =============================================================================
# [REV] Lancia uno dopo l'altro, per i 3 suoli (riferimento, sabbioso, argilloso):
#   1. verifica_scenario_pareto_rev.R <suolo> equal  (256 strategie x 22 anni; 1-2 ore per suolo su Windows)
#   2. optimizeTomatoCultivation_rev.R <suolo> equal (Figura 6 e Tabella 2; pochi minuti)
# I suoli gia' simulati (file pareto_sim_<suolo>_equal.rds presente) non vengono rifatti.
# Uso (dalla cartella principale del repository, quella con DESCRIPTION):
#   Rscript analysis/revision_AWM/scripts/lancia_pareto_rev.R
# Avanzamento: analysis/revision_AWM/output/log_pareto_avanzamento.txt
# =============================================================================
suoli <- c("riferimento", "sabbioso", "argilloso")
out   <- "analysis/revision_AWM/output"
rs    <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
avz   <- file.path(out, "log_pareto_avanzamento.txt")
nota  <- function(...) cat(..., format(Sys.time(), "%H:%M"), "\n", file = avz, append = TRUE)
for (s in suoli) {
  sim <- file.path(out, sprintf("pareto_sim_%s_equal.rds", s))
  if (file.exists(sim)) nota(s, "simulazioni gia' fatte, salto") else {
    nota(s, "Pareto iniziata")
    log <- file.path(out, sprintf("log_pareto_%s.txt", s))
    system2(rs, c("analysis/revision_AWM/scripts/verifica_scenario_pareto_rev.R", s, "equal"), stdout = log, stderr = log)
    if (!file.exists(sim)) { nota(s, "ERRORE nella Pareto (vedi", basename(log), ")"); next }
    nota(s, "Pareto finita")
  }
  log <- file.path(out, sprintf("log_figura6_%s.txt", s))
  system2(rs, c("analysis/revision_AWM/scripts/optimizeTomatoCultivation_rev.R", s, "equal"), stdout = log, stderr = log)
  ok <- file.exists(file.path(out, "figure_pareto", sprintf("figOPT_ABC_composite_%s_equal.png", s)))
  nota(s, if (ok) "Figura 6 e Tabella 2 fatte" else paste("ERRORE nella Figura 6 (vedi", basename(log), ")"))
}
nota("TUTTI FINITI")
