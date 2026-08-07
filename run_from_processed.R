# ============================================================
# MODELLING PIPELINE FROM PUBLISHED CLEANED DATA
# ============================================================
# Does not require redistribution of raw third-party weather files.
# Starts from data/processed/weather_daily_clean.rds and rebuilds the
# imputation, calibration, Monte Carlo and pricing stages (02--07).
# Ex-post validation outputs from stage 08 are already published under
# data/processed and output/tables; rerunning stage 08 requires the local
# ARPA validation workbook documented in data/raw/README.md.
# ============================================================

if (!file.exists("data/processed/weather_daily_clean.rds")) {
  stop("Missing data/processed/weather_daily_clean.rds")
}

dir.create("output/figures", recursive = TRUE, showWarnings = FALSE)
dir.create("output/tables", recursive = TRUE, showWarnings = FALSE)

scripts <- c(
  "R/02_gestione_valori_mancanti.R",
  "R/03_calibrazione_alaton.R",
  "R/04_simulazione_montecarlo.R",
  "R/05_montecarlo_calendar_corrected.R",
  "R/06_montecarlo_correlato.R",
  "R/07_risultati_finali.R"
)

for (script in scripts) {
  message("
Running: ", script)
  source(script, echo = FALSE, encoding = "UTF-8")
}

figure_map <- c(
  "data/processed/seasonal_component.png" = "output/figures/seasonal_component.png",
  "data/processed/monthly_volatility.png" = "output/figures/monthly_volatility.png",
  "data/processed/temperature_simulation_calendar_corrected.png" = "output/figures/temperature_simulation_calendar_corrected.png",
  "data/processed/innovation_qq_plot.png" = "output/figures/innovation_qq_plot.png"
)

for (src in names(figure_map)) {
  if (file.exists(src)) file.copy(src, figure_map[[src]], overwrite = TRUE)
}

message("
Processed-data modelling pipeline completed successfully.")
