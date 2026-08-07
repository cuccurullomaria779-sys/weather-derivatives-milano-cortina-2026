# ============================================================
# FULL PROJECT PIPELINE
# ============================================================
# Requires the two locally acquired raw input files documented in
# data/raw/README.md. Raw third-party data are intentionally not
# redistributed in the public repository.
# ============================================================

required_raw <- c(
  "data/raw/Weather_Data_Milano_Case_Study.xlsx",
  "data/raw/ARPA_validation_2025_2026.xlsx"
)

missing_raw <- required_raw[!file.exists(required_raw)]

if (length(missing_raw) > 0) {
  stop(
    paste0(
      "Full pipeline requires local raw inputs. Missing: ",
      paste(missing_raw, collapse = ", "),
      ". See data/raw/README.md.
",
      "To reproduce the modelling stages from the published cleaned data, run source('run_from_processed.R')."
    )
  )
}

dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)
dir.create("output/figures", recursive = TRUE, showWarnings = FALSE)
dir.create("output/tables", recursive = TRUE, showWarnings = FALSE)

scripts <- c(
  "R/01_importazione_pulizia.R",
  "R/02_gestione_valori_mancanti.R",
  "R/03_calibrazione_alaton.R",
  "R/04_simulazione_montecarlo.R",
  "R/05_montecarlo_calendar_corrected.R",
  "R/06_montecarlo_correlato.R",
  "R/07_risultati_finali.R",
  "R/08_validazione_out_of_sample.R"
)

for (script in scripts) {
  message("
Running: ", script)
  source(script, echo = FALSE, encoding = "UTF-8")
}

# Mirror selected paper figures from processed outputs where needed.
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
Full pipeline completed successfully.")
