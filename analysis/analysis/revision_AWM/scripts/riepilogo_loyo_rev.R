# [REV] Riepilogo delle calibrazioni (R2.1, R2.2): divisione del paper 18/14 e leave-one-year-out, metriche di calibrazione e validazione.
# Legge analysis/revision_AWM/output/ga_result_<OBJ>[_loyo<ANNO>][_gof].rds prodotti da cumba_calibration_GA_6_rev.R.
# Uso: Rscript analysis/revision_AWM/scripts/riepilogo_loyo_rev.R equal
suppressMessages(library(dplyr))
args <- commandArgs(trailingOnly = TRUE); OBJ <- if (length(args)) args[1] else "equal"
dir <- "analysis/revision_AWM/output"
years <- c(2005, 2006, 2012:2018)
met <- function(s, o) {
  n <- length(o); e <- s - o
  c(n = n, r = if (n > 2) cor(s, o) else NA, RMSE = sqrt(mean(e^2)), nRMSE = 100 * sqrt(mean(e^2)) / mean(o),
    bias = mean(e), MAE = mean(abs(e)),
    d = if (n > 2) 1 - sum(e^2) / sum((abs(s - mean(o)) + abs(o - mean(o)))^2) else NA,
    NSE = if (n > 2) 1 - sum(e^2) / sum((o - mean(o))^2) else NA)
}
gof <- bind_rows(lapply(years, function(y) {
  f <- file.path(dir, sprintf("ga_result_%s_loyo%d_gof.rds", OBJ, y))
  if (!file.exists(f)) return(NULL)
  readRDS(f) |> transmute(year_out = y, set, experiment,
                          y_sim = fruitFreshWeightAct * 0.01, y_obs = yield_ref, b_sim = brixAct, b_obs = brix_ref)
}))
done <- sort(unique(gof$year_out)); cat("anni completati:", done, "\n")
par <- bind_rows(lapply(done, function(y) {
  x <- readRDS(file.path(dir, sprintf("ga_result_%s_loyo%d.rds", OBJ, y)))
  data.frame(year_out = y, t(x$best_params_named), obj = x$obj_fun)
}))
# calibrazione: metriche di ciascun caso (8 anni), poi media, deviazione standard e intervallo sui casi
cal <- gof |> filter(set == "Calibration") |> group_by(year_out) |>
  reframe(var = c("yield", "brix"),
            m = list(met(y_sim, y_obs), met(b_sim, b_obs))) |>
  mutate(as.data.frame(do.call(rbind, m))) |> select(-m)
cal_sum <- cal |> group_by(var) |> summarise(across(r:NSE, list(media = mean, sd = sd, min = min, max = max)), .groups = "drop")
# validazione: i 32 esperimenti, ciascuno previsto quando il suo anno era escluso
val <- gof |> filter(set == "Validation")
val_all <- rbind(yield = met(val$y_sim, val$y_obs), brix = met(val$b_sim, val$b_obs))
val_year <- val |> group_by(year_out) |>
  summarise(n = n(), y_RMSE = sqrt(mean((y_sim - y_obs)^2)), y_bias = mean(y_sim - y_obs), y_MAE = mean(abs(y_sim - y_obs)),
            b_RMSE = sqrt(mean((b_sim - b_obs)^2)), b_bias = mean(b_sim - b_obs), b_MAE = mean(abs(b_sim - b_obs)), .groups = "drop")
cat("\n## Parametri per anno escluso\n"); print(par, digits = 4)
pc <- setdiff(names(par), "year_out"); pn <- setdiff(pc, "obj")   # colonne dei parametri calibrati (3 dal 9/12: Theat fisso a 45)
par_sum <- data.frame(parametro = pc, media = sapply(par[pc], mean), sd = sapply(par[pc], sd),
                      min = sapply(par[pc], min), max = sapply(par[pc], max))   # media ± sd sui 9 casi
val_year_sum <- data.frame(metrica = names(val_year)[3:8], media = sapply(val_year[, 3:8], mean), sd = sapply(val_year[, 3:8], sd),
                           min = sapply(val_year[, 3:8], min), max = sapply(val_year[, 3:8], max))   # media ± sd tra anni
cat("\n## Parametri: media ± sd sui casi\n"); print(par_sum, digits = 4, row.names = FALSE)
cat("\nCV (%):", round(100 * sapply(par[pn], sd) / sapply(par[pn], mean), 1), "\n")
cat("\n## Calibrazione per caso\n"); print(as.data.frame(cal), digits = 3)
cat("\n## Calibrazione (media, sd e intervallo sui casi)\n"); print(as.data.frame(cal_sum), digits = 3)
cat("\n## Validazione (esperimenti degli anni esclusi, insieme)\n"); print(round(val_all, 3))
cat("\n## Validazione per anno escluso\n"); print(as.data.frame(val_year), digits = 3)
cat("\n## Validazione per anno: media ± sd tra anni\n"); print(val_year_sum, digits = 3, row.names = FALSE)
cat("\nRMSE resa tra anni: media", round(mean(val_year$y_RMSE), 2), "min", round(min(val_year$y_RMSE), 2), "max", round(max(val_year$y_RMSE), 2), "\n")
write.csv(par, file.path(dir, sprintf("loyo_%s_parametri.csv", OBJ)), row.names = FALSE)
write.csv(cal, file.path(dir, sprintf("loyo_%s_calibrazione_per_caso.csv", OBJ)), row.names = FALSE)
write.csv(cal_sum, file.path(dir, sprintf("loyo_%s_calibrazione_sintesi.csv", OBJ)), row.names = FALSE)
write.csv(data.frame(var = rownames(val_all), val_all), file.path(dir, sprintf("loyo_%s_validazione.csv", OBJ)), row.names = FALSE)
write.csv(val_year, file.path(dir, sprintf("loyo_%s_validazione_per_anno.csv", OBJ)), row.names = FALSE)
write.csv(par_sum, file.path(dir, sprintf("loyo_%s_parametri_sintesi.csv", OBJ)), row.names = FALSE)
write.csv(val_year_sum, file.path(dir, sprintf("loyo_%s_validazione_per_anno_sintesi.csv", OBJ)), row.names = FALSE)
# [REV] un unico file Excel: risultati per anno + riepilogo generale (media ± sd)
f3 <- function(x) formatC(x, digits = 3, format = "fg", flag = "#")
pm <- function(m, s) paste0(f3(m), " ± ", f3(s))
wide <- cal |> tidyr::pivot_wider(id_cols = year_out, names_from = var, values_from = n:NSE, names_glue = "cal_{var}_{.value}")
per_anno <- par |> left_join(wide, by = "year_out") |> left_join(val_year |> rename_with(~ paste0("val_", .x), -year_out), by = "year_out")
ms <- function(x) pm(mean(x), sd(x))
riep_cal <- cal |> group_by(var) |> summarise(across(r:NSE, ms), .groups = "drop") |> mutate(fase = "Calibrazione (media ± sd sui 9 casi)", .before = 1)
riep_val <- data.frame(fase = "Validazione (media ± sd tra i 9 anni esclusi)", var = c("yield", "brix"), r = NA, RMSE = c(ms(val_year$y_RMSE), ms(val_year$b_RMSE)),
                       nRMSE = NA, bias = c(ms(val_year$y_bias), ms(val_year$b_bias)), MAE = c(ms(val_year$y_MAE), ms(val_year$b_MAE)), d = NA, NSE = NA)
riep_pool <- data.frame(fase = "Validazione (32 esperimenti insieme)", var = rownames(val_all), as.data.frame(lapply(as.data.frame(val_all[, -1]), f3)))
riep_par <- data.frame(parametro = pn, media_sd = mapply(pm, sapply(par[pn], mean), sapply(par[pn], sd)),
                       min = sapply(par[pn], min), max = sapply(par[pn], max))
# [REV] 9/12: calibrazione con la divisione del paper (18 calibrazione / 14 validazione), stessa funzione obiettivo
f1814 <- file.path(dir, sprintf("ga_result_%s_gof.rds", OBJ))
split1814 <- NULL; par1814 <- NULL
if (file.exists(f1814)) {
  g <- readRDS(f1814) |> transmute(set, y_sim = fruitFreshWeightAct * 0.01, y_obs = yield_ref, b_sim = brixAct, b_obs = brix_ref)
  split1814 <- bind_rows(lapply(c("Calibration", "Validation"), function(st) {
    x <- g |> filter(set == st)
    data.frame(fase = ifelse(st == "Calibration", "Calibrazione (18 esperimenti)", "Validazione (14 esperimenti)"),
               var = c("yield", "brix"), rbind(met(x$y_sim, x$y_obs), met(x$b_sim, x$b_obs)))
  }))
  bp <- readRDS(file.path(dir, sprintf("ga_result_%s.rds", OBJ)))$best_params_named
  par1814 <- data.frame(parametro = names(bp), valore = unname(bp))
  cat("\n## Divisione del paper 18/14: parametri\n"); print(par1814, digits = 4, row.names = FALSE)
  cat("\n## Divisione del paper 18/14: metriche\n"); print(split1814, digits = 3, row.names = FALSE)
  write.csv(split1814, file.path(dir, sprintf("split1814_%s_metriche.csv", OBJ)), row.names = FALSE)
  write.csv(par1814, file.path(dir, sprintf("split1814_%s_parametri.csv", OBJ)), row.names = FALSE)
}
fogli <- list(per_anno = per_anno, riepilogo = bind_rows(riep_cal, riep_val, riep_pool), parametri = riep_par)
if (!is.null(split1814)) fogli <- c(list(split_18_14 = split1814 |> mutate(across(r:NSE, f3)), parametri_18_14 = par1814), fogli)   # [REV]
writexl::write_xlsx(fogli,
                    file.path(dir, sprintf("calibrazioni_%s_risultati.xlsx", OBJ)))   # [REV] 18/14 + leave-one-year-out
