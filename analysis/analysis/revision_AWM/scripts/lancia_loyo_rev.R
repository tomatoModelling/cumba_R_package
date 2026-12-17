# =============================================================================
# [REV] Lancia una dopo l'altra le 9 calibrazioni leave-one-year-out
# (cumba_calibration_GA_6_rev.R equal <anno>). Un anno alla volta, perché ogni
# calibrazione usa già tutti i core del PC. Gli anni già fatti (file
# ga_result_equal_loyo<anno>_gof.rds presente) vengono saltati, quindi se si
# interrompe basta rilanciarlo.
# Uso (dalla cartella principale del repository, quella con DESCRIPTION):
#   Rscript analysis/revision_AWM/scripts/lancia_loyo_rev.R
# Log: analysis/revision_AWM/output/log_equal_<anno>.txt e log_loyo_avanzamento.txt
# =============================================================================
anni <- c(2005, 2006, 2012, 2013, 2014, 2015, 2016, 2017, 2018)
out  <- "analysis/revision_AWM/output"
rs   <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
avz  <- file.path(out, "log_loyo_avanzamento.txt")
for (a in anni) {
  if (file.exists(file.path(out, sprintf("ga_result_equal_loyo%d_gof.rds", a)))) {
    cat(a, "gia fatto, salto\n", file = avz, append = TRUE); next
  }
  cat(a, "iniziato", format(Sys.time(), "%H:%M"), "\n", file = avz, append = TRUE)
  log <- file.path(out, sprintf("log_equal_%d.txt", a))
  system2(rs, c("analysis/revision_AWM/scripts/cumba_calibration_GA_6_rev.R", "equal", a),
          stdout = log, stderr = log)
  ok <- file.exists(file.path(out, sprintf("ga_result_equal_loyo%d_gof.rds", a)))
  cat(a, if (ok) "finito" else "ERRORE (vedi il log)", format(Sys.time(), "%H:%M"), "\n",
      file = avz, append = TRUE)
}
cat("TUTTI FINITI", format(Sys.time(), "%H:%M"), "\n", file = avz, append = TRUE)
