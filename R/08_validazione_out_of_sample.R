# ============================================================
# 08 - OUT-OF-SAMPLE VALIDATION
# Winter 2025-2026
# ============================================================
#
# MODEL FREEZE
#
# Calibration sample ends: 2025-11-10
# Validation bridge:       2025-11-11 -- 2025-11-30
# Contract validation:     2025-12-01 -- 2026-02-28
#
# IMPORTANT:
# No temperature-model parameters are re-estimated using
# realised temperatures from the validation period.
#
# Missing realised temperatures are reconstructed using
# cross-station regressions estimated ONLY on historical
# observations available before 2025-11-11.
#
# ============================================================

library(readxl)
library(dplyr)
library(tidyr)
library(tibble)
library(ggplot2)

# Public output directories
dir.create("output/figures", recursive = TRUE, showWarnings = FALSE)
dir.create("output/tables", recursive = TRUE, showWarnings = FALSE)

# ============================================================
# SETTINGS
# ============================================================

validation_file <-
  "data/raw/ARPA_validation_2025_2026.xlsx"

historical_file <-
  "data/processed/weather_daily_clean.rds"

start_validation <- as.Date("2025-11-11")
start_contract   <- as.Date("2025-12-01")
end_contract     <- as.Date("2026-02-28")

calibration_end <- as.Date("2025-11-10")

T_base <- 6
K      <- 92.18667
N      <- 200


# ============================================================
# 1. IMPORT REALISED ARPA TEMPERATURES
# ============================================================

actual_temperature_raw <- read_excel(
  validation_file,
  sheet = "Temperature_Actual",
  na = c("", "NA"),
  col_types = c(
    "text",     # station_code
    "text",     # station_name
    "date",     # date
    "numeric",  # temp_mean_c
    "numeric",  # temp_min_c
    "numeric"   # temp_max_c
  )
) %>%
  mutate(
    date = as.Date(date),
    station_code =
      as.character(station_code)
  ) %>%
  arrange(
    station_code,
    date
  )


# ============================================================
# 2. BASIC DATA-QUALITY CHECKS
# ============================================================

validation_quality_raw <-
  actual_temperature_raw %>%
  group_by(station_code) %>%
  summarise(
    first_date =
      min(date),
    
    last_date =
      max(date),
    
    observations =
      n(),
    
    unique_dates =
      n_distinct(date),
    
    missing_temperature =
      sum(is.na(temp_mean_c)),
    
    .groups = "drop"
  )

print(
  validation_quality_raw,
  width = Inf
)

# Expected:
# 110 rows per station
# 2025-11-11 -> 2026-02-28

stopifnot(
  all(
    validation_quality_raw$observations == 110
  )
)

stopifnot(
  all(
    validation_quality_raw$unique_dates == 110
  )
)

stopifnot(
  min(actual_temperature_raw$date) ==
    start_validation
)

stopifnot(
  max(actual_temperature_raw$date) ==
    end_contract
)


# ============================================================
# 3. SHOW MISSING REALISED TEMPERATURES
# ============================================================

validation_missing <-
  actual_temperature_raw %>%
  filter(
    is.na(temp_mean_c)
  ) %>%
  select(
    station_code,
    station_name,
    date
  )

print(
  validation_missing,
  n = Inf
)


# ============================================================
# 4. HISTORICAL DATA FOR VALIDATION IMPUTATION
# ============================================================

historical_temperature <-
  readRDS(
    historical_file
  ) %>%
  mutate(
    date = as.Date(date)
  ) %>%
  filter(
    date <= calibration_end
  ) %>%
  select(
    date,
    station_code,
    temp_mean_c
  )


# ============================================================
# 5. HISTORICAL DATA IN WIDE FORMAT
# ============================================================

historical_wide <-
  historical_temperature %>%
  pivot_wider(
    names_from = station_code,
    values_from = temp_mean_c
  ) %>%
  mutate(
    month =
      factor(
        as.integer(
          format(date, "%m")
        ),
        levels = 1:12
      )
  ) %>%
  arrange(date)


# ============================================================
# 6. FIT SPATIAL IMPUTATION MODELS
#    ESTIMATION SAMPLE: <= 2025-11-10 ONLY
# ============================================================

model_COR <- lm(
  COR ~ JUV + RHO + month,
  data = historical_wide
)

model_JUV <- lm(
  JUV ~ COR + RHO + month,
  data = historical_wide
)

model_RHO <- lm(
  RHO ~ COR + JUV + month,
  data = historical_wide
)


# ============================================================
# 7. VALIDATION DATA IN WIDE FORMAT
# ============================================================

actual_wide <-
  actual_temperature_raw %>%
  select(
    date,
    station_code,
    temp_mean_c
  ) %>%
  pivot_wider(
    names_from = station_code,
    values_from = temp_mean_c
  ) %>%
  mutate(
    month =
      factor(
        as.integer(
          format(date, "%m")
        ),
        levels = 1:12
      )
  ) %>%
  arrange(date)


# ============================================================
# 8. IMPUTE ONLY THE MISSING REALISED VALUES
# ============================================================

actual_wide <- actual_wide %>%
  mutate(
    
    COR_raw = COR,
    JUV_raw = JUV,
    RHO_raw = RHO,
    
    COR =
      if_else(
        is.na(COR),
        predict(
          model_COR,
          newdata = actual_wide
        ),
        COR
      ),
    
    JUV =
      if_else(
        is.na(JUV),
        predict(
          model_JUV,
          newdata = actual_wide
        ),
        JUV
      ),
    
    RHO =
      if_else(
        is.na(RHO),
        predict(
          model_RHO,
          newdata = actual_wide
        ),
        RHO
      )
  )


# ============================================================
# 9. RETURN TO LONG FORMAT
# ============================================================

actual_temperature <-
  actual_wide %>%
  select(
    date,
    COR,
    JUV,
    RHO,
    COR_raw,
    JUV_raw,
    RHO_raw
  ) %>%
  
  pivot_longer(
    cols = c(
      COR,
      JUV,
      RHO
    ),
    names_to =
      "station_code",
    values_to =
      "temp_mean_actual"
  ) %>%
  
  left_join(
    
    actual_wide %>%
      select(
        date,
        COR_raw,
        JUV_raw,
        RHO_raw
      ) %>%
      pivot_longer(
        cols = ends_with("_raw"),
        names_to =
          "station_raw",
        values_to =
          "temp_mean_actual_raw"
      ) %>%
      mutate(
        station_code =
          sub(
            "_raw$",
            "",
            station_raw
          )
      ) %>%
      select(
        date,
        station_code,
        temp_mean_actual_raw
      ),
    
    by = c(
      "date",
      "station_code"
    )
  ) %>%
  
  mutate(
    validation_imputed_flag =
      is.na(
        temp_mean_actual_raw
      ),
    
    validation_value_source =
      if_else(
        validation_imputed_flag,
        "Historical cross-station regression",
        "ARPA observed"
      )
  ) %>%
  
  arrange(
    station_code,
    date
  )


# ============================================================
# 10. CHECK IMPUTED VALUES
# ============================================================

validation_imputation_summary <-
  actual_temperature %>%
  filter(
    validation_imputed_flag
  ) %>%
  select(
    station_code,
    date,
    temp_mean_actual_raw,
    temp_mean_actual,
    validation_value_source
  )

print(
  validation_imputation_summary,
  n = Inf,
  width = Inf
)

stopifnot(
  sum(
    is.na(
      actual_temperature$temp_mean_actual
    )
  ) == 0
)


# ============================================================
# 11. REALISED CONTRACT WDD
# ============================================================

actual_contract <-
  actual_temperature %>%
  filter(
    date >= start_contract,
    date <= end_contract
  ) %>%
  mutate(
    WDD_daily =
      pmax(
        temp_mean_actual -
          T_base,
        0
      )
  )


# ============================================================
# 12. REALISED WDD BY STATION
# ============================================================

realised_wdd_station <-
  actual_contract %>%
  group_by(
    station_code
  ) %>%
  summarise(
    observations =
      n(),
    
    imputed_days =
      sum(
        validation_imputed_flag
      ),
    
    realised_WDD =
      sum(
        WDD_daily
      ),
    
    mean_temperature =
      mean(
        temp_mean_actual
      ),
    
    .groups =
      "drop"
  )

print(
  realised_wdd_station,
  width = Inf
)


# ============================================================
# 13. AGGREGATE REALISED WDD AND PAYOFF
# ============================================================

realised_wdd_summary <-
  realised_wdd_station %>%
  summarise(
    realised_WDD_agg =
      mean(realised_WDD)
  ) %>%
  mutate(
    realised_excess =
      pmax(
        realised_WDD_agg -
          K,
        0
      ),
    
    realised_payoff =
      N *
      realised_excess,
    
    contract_activated =
      realised_WDD_agg >
      K
  )

print(
  realised_wdd_summary,
  width = Inf
)


# ============================================================
# 14. LOAD EX-ANTE MONTE CARLO DISTRIBUTION
# ============================================================

simulated_wdd <-
  readRDS(
    "data/processed/wdd_mc_correlated_innovations_winter.rds"
  )

realised_WDD_agg <-
  realised_wdd_summary$realised_WDD_agg


# ============================================================
# 15. POSITION OF REALISED WDD WITHIN
#     EX-ANTE MONTE CARLO DISTRIBUTION
# ============================================================

realised_percentile <-
  mean(
    simulated_wdd$WDD_agg <=
      realised_WDD_agg
  )

simulated_q05 <-
  quantile(
    simulated_wdd$WDD_agg,
    0.05
  )

simulated_q50 <-
  quantile(
    simulated_wdd$WDD_agg,
    0.50
  )

simulated_q95 <-
  quantile(
    simulated_wdd$WDD_agg,
    0.95
  )

validation_distribution_summary <-
  tibble(
    realised_WDD_agg =
      realised_WDD_agg,
    
    simulated_mean =
      mean(
        simulated_wdd$WDD_agg
      ),
    
    simulated_sd =
      sd(
        simulated_wdd$WDD_agg
      ),
    
    simulated_q05 =
      simulated_q05,
    
    simulated_median =
      simulated_q50,
    
    simulated_q95 =
      simulated_q95,
    
    realised_percentile =
      realised_percentile,
    
    realised_percentile_pct =
      100 *
      realised_percentile,
    
    inside_90pct_interval =
      realised_WDD_agg >=
      simulated_q05 &
      realised_WDD_agg <=
      simulated_q95
  )

print(
  validation_distribution_summary,
  width = Inf
)


# ============================================================
# 16. COMPARE EXPECTED AND REALISED PAYOFF
# ============================================================

preferred_model_summary <-
  read.csv(
    "data/processed/montecarlo_summary_correlated_innovations_winter.csv"
  ) %>%
  as_tibble()

payoff_validation <-
  tibble(
    expected_payoff =
      preferred_model_summary$mean_payoff,
    
    realised_payoff =
      realised_wdd_summary$realised_payoff,
    
    payoff_difference =
      realised_payoff -
      expected_payoff,
    
    contract_activation_probability =
      preferred_model_summary$activation_probability,
    
    contract_activated_realised =
      realised_wdd_summary$contract_activated
  )

print(
  payoff_validation,
  width = Inf
)


# ============================================================
# 17. EX-POST WDD DISTRIBUTION PLOT
# ============================================================

wdd_validation_plot <-
  ggplot(
    simulated_wdd,
    aes(
      x = WDD_agg
    )
  ) +
  
  geom_histogram(
    aes(
      y =
        after_stat(density)
    ),
    bins = 45,
    fill = "#8ECAE6",
    color = "white",
    alpha = 0.85
  ) +
  
  geom_density(
    color = "#023047",
    linewidth = 1
  ) +
  
  geom_vline(
    xintercept = K,
    color = "#D62828",
    linetype = "dashed",
    linewidth = 0.9
  ) +
  
  geom_vline(
    xintercept =
      realised_WDD_agg,
    color = "#2A9D8F",
    linewidth = 1.1
  ) +
  
  annotate(
    "text",
    x = realised_WDD_agg,
    y = Inf,
    label =
      paste0(
        "Realised WDD = ",
        round(
          realised_WDD_agg,
          1
        )
      ),
    angle = 90,
    vjust = -0.5,
    hjust = 1.1,
    size = 3.6,
    color = "#2A9D8F"
  ) +
  
  labs(
    title =
      "Ex-post validation of the WDD forecast distribution",
    
    subtitle =
      "Realised winter 2025-2026 versus 10,000 ex-ante Monte Carlo scenarios",
    
    x =
      "Aggregate Warm Degree Days",
    
    y =
      "Density",
    
    caption =
      "Red dashed line: contractual strike | Green line: realised WDD"
  ) +
  
  theme_minimal(
    base_size = 12
  ) +
  
  theme(
    plot.title =
      element_text(
        face = "bold",
        size = 16
      ),
    
    panel.grid.minor =
      element_blank()
  )

wdd_validation_plot


# ============================================================
# 18. SAVE OUTPUTS
# ============================================================

write.csv(
  validation_quality_raw,
  "data/processed/oos_validation_quality.csv",
  row.names = FALSE
)

write.csv(
  validation_imputation_summary,
  "data/processed/oos_validation_imputation.csv",
  row.names = FALSE
)

write.csv(
  realised_wdd_station,
  "data/processed/oos_realised_wdd_station.csv",
  row.names = FALSE
)

write.csv(
  realised_wdd_summary,
  "data/processed/oos_realised_wdd_summary.csv",
  row.names = FALSE
)

write.csv(
  validation_distribution_summary,
  "data/processed/oos_distribution_validation.csv",
  row.names = FALSE
)

write.csv(
  payoff_validation,
  "data/processed/oos_payoff_validation.csv",
  row.names = FALSE
)

write.csv(
  realised_wdd_station,
  "output/tables/oos_realised_wdd_station.csv",
  row.names = FALSE
)

write.csv(
  realised_wdd_summary,
  "output/tables/oos_realised_wdd_summary.csv",
  row.names = FALSE
)

write.csv(
  validation_distribution_summary,
  "output/tables/oos_distribution_validation.csv",
  row.names = FALSE
)

write.csv(
  payoff_validation,
  "output/tables/oos_payoff_validation.csv",
  row.names = FALSE
)

saveRDS(
  actual_temperature,
  "data/processed/oos_actual_temperature.rds"
)

ggsave(
  filename =
    "data/processed/wdd_expost_validation.png",
  plot =
    wdd_validation_plot,
  width = 9,
  height = 6,
  dpi = 300
)

ggsave(
  filename =
    "output/figures/wdd_expost_validation.png",
  plot =
    wdd_validation_plot,
  width = 9,
  height = 6,
  dpi = 300
)

message(
  "Out-of-sample validation completed successfully."
)
