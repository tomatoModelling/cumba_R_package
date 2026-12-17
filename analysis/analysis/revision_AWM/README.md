# Revision of the research paper (Agricultural Water Management, AGWAT-D-26-02994)

This folder holds the scripts, input files and results added for the major
revision of the research paper on the CUMBA agronomic assistant (December 2026).
Each script is a copy of one of the scripts in `../original_scripts/` or
`../softwarex_R2/`, with the changes marked `# [REV]`, or a new script.
Comments inside the scripts are in Italian.

Run every script from the repository root (the folder that contains
`DESCRIPTION`). All results are written to `analysis/revision_AWM/output/`.

## Settings that changed with respect to the first submission

- `Theat` is no longer calibrated: it is fixed at 45 °C (physiological limit).
  Three parameters are calibrated: `RUE`, `k0`, `FruitWaterContentDecreaseMax`.
- Objective function `equal`: 0.5 × (1 − r) + 0.5 × nRMSE (it was 0.8 / 0.2).
- Two calibrations: the 18/14 split of the paper (`set.seed(42)`) and
  leave-one-year-out over the 9 seasons.
- Indices: r, RMSE, nRMSE, bias, MAE, Willmott's d, NSE.
- Pareto analysis with the 18/14 parameters on three soils (reference
  FC 0.35 / WP 0.15, sandy and clay as in the Morris analysis), true
  five-objective non-dominance, also year by year.
- Transferability check (no observed data): public Open-Meteo weather
  2000-2021 for Badajoz (Spain), Kairouan (Tunisia) and Foggia, with the three
  calibrated parameters set to the bounds of their calibration range.

## Scripts (`scripts/`)

| Step | Command | Output |
|---|---|---|
| 1. Calibration 18/14 | `Rscript analysis/revision_AWM/scripts/cumba_calibration_GA_6_rev.R equal` | `ga_result_equal.rds` |
| 2. Leave-one-year-out (9 calibrations) | `Rscript analysis/revision_AWM/scripts/lancia_loyo_rev.R` | `ga_result_equal_loyo<year>.rds` |
| 3. Summary of indices | `Rscript analysis/revision_AWM/scripts/riepilogo_loyo_rev.R equal` | `calibrazioni_equal_risultati.xlsx` |
| 3b. Box-plots of LOYO parameters (Fig. S5.1) | `Rscript analysis/revision_AWM/scripts/boxplot_parametri_loyo_rev.R equal` | `figure_paper/figS_parametri_loyo_equal.png` |
| 4. Figures 4 and 5 | `Rscript analysis/revision_AWM/scripts/cumba_figures_paper_rev.R equal` | `figure_paper/` |
| 5. Soil water indices | `Rscript analysis/revision_AWM/scripts/figura_SWC_strati_rev.R equal` | `SWC_indici_equal.csv` |
| 6-7. Pareto, Figure 6 and Table 2, three soils | `Rscript analysis/revision_AWM/scripts/lancia_pareto_rev.R` (runs `verifica_scenario_pareto_rev.R` and `optimizeTomatoCultivation_rev.R` for `riferimento`, `sabbioso`, `argilloso`) | `pareto_sim_<soil>_equal.rds`, `figure_pareto/` |
| 8. Test on Kc_ini (reviewer 1, comment 4) | `Rscript analysis/revision_AWM/scripts/cumba_calibration_GA_6_rev.R equal NA KcIni` and `... equal NA KcIni=0.1` | `ga_result_equal_liberoKcIni.rds`, `ga_result_equal_KcIni0.1.rds` |
| 9. Transferability, simulations | `Rscript analysis/revision_AWM/scripts/trasferibilita_rev.R <site> <variant>`; site `badajoz`, `kairouan`, `foggia_openmeteo`; variant `base`, `RUE_min`, `RUE_max`, `k0_min`, `k0_max`, `FruWCdec_min`, `FruWCdec_max` | `trasf_<site>_<variant>.rds` |
| 10. Transferability, summary | `Rscript analysis/revision_AWM/scripts/analisi_trasferibilita_rev.R` | `trasf_riepilogo_*.csv` |
| 11. Figure S5.4 (transferability) | `Rscript analysis/revision_AWM/scripts/figura_trasferibilita_rev.R` | `figure_paper/figS_trasferibilita.png` |
| 12. Figure 3 (Morris), symbols as in Table 1 | `Rscript analysis/revision_AWM/scripts/figura3_morris_rev.R` | `figure_paper/Figura3_morris.png` |

Step 1 must come before steps 4-7 and 9, which read its parameters.

## Input files

- `data/morris_indices_by_experiment_soil.csv`: Morris indices produced by
  `Sensitivity.R` (used by step 12).
- `data/meteo_trasferibilita/meteo_<site>.csv`: daily weather 2000-2021 from
  Open-Meteo (https://open-meteo.com, CC BY 4.0), used by step 9.
- The Foggia station weather used for steps 6-7 is private and is not
  distributed: place `weather_foggia.csv` in `analysis/private/` to re-run the
  simulations. The saved results in `output/` let steps 7, 10 and 11 run
  without it.

## Results (`output/`)

Calibration results (`ga_result_equal*.rds`, `*_gof.rds`, summary `.csv` and
`.xlsx`), Pareto simulations and tables for the three soils
(`pareto_sim_*`, `pareto_strategie_*`, `pareto_per_anno_*`), soil water indices
and transferability results (`trasf_*`).
