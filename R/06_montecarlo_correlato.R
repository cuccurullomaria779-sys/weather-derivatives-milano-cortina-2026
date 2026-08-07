# ============================================================
# 06 - MONTE CARLO CON SHOCK CORRELATI
# ============================================================

library(dplyr)
library(tidyr)
library(tibble)
library(purrr)
library(ggplot2)

weather_corrected <- readRDS(
  "data/processed/weather_alaton_calendar_corrected.rds"
)

seasonal_corrected <- read.csv(
  "data/processed/seasonal_parameters_calendar_corrected.csv"
)

mean_reversion_corrected <- read.csv(
  "data/processed/mean_reversion_calendar_corrected.csv"
)

monthly_volatility_corrected <- read.csv(
  "data/processed/monthly_volatility_calendar_corrected.csv"
)

calendar_corrected_summary <- read.csv(
  "data/processed/montecarlo_summary_calendar_corrected.csv"
) %>%
  tibble::as_tibble()

thesis_replication_summary <- read.csv(
  "data/processed/montecarlo_summary_thesis_replication.csv"
) %>%
  tibble::as_tibble()

weather_corrected <- weather_corrected %>%
  mutate(date = as.Date(date)) %>%
  arrange(station_code, date)

# ============================================================
# MATRICE DI CORRELAZIONE DEI RESIDUI
# ============================================================

residual_wide <- weather_corrected %>%
  select(date, station_code, seasonal_residual) %>%
  pivot_wider(
    names_from = station_code,
    values_from = seasonal_residual
  ) %>%
  arrange(date)

correlation_matrix <- residual_wide %>%
  select(COR, JUV, RHO) %>%
  cor(use = "complete.obs")

print(round(correlation_matrix, 4))
eigen_values <- eigen(correlation_matrix)$values
print(eigen_values)

stopifnot(all(eigen_values > 0))
chol_matrix <- chol(correlation_matrix)
# ============================================================
# PARAMETRI DEL CONTRATTO
# ============================================================

start_cov <- as.Date("2025-12-01")
end_cov   <- as.Date("2026-02-28")

T_base <- 6
K      <- 92.18667
N      <- 200

risk_free_rate <- 0.02
contract_years <- 0.25

n_paths <- 10000L
omega <- 2 * pi / 365

station_order <- c("COR", "JUV", "RHO")
# ============================================================
# PREPARAZIONE DEI PARAMETRI PER STAZIONE
# ============================================================

build_station_inputs <- function(station) {
  
  station_history <- weather_corrected %>%
    filter(station_code == station) %>%
    arrange(date)
  
  last_row <- station_history %>%
    filter(date < start_cov) %>%
    slice_tail(n = 1)
  
  seasonal_row <- seasonal_corrected %>%
    filter(station_code == station)
  
  a_row <- mean_reversion_corrected %>%
    filter(station_code == station)
  
  vol_row <- monthly_volatility_corrected %>%
    filter(station_code == station)
  
  simulation_dates <- seq.Date(
    from = last_row$date + 1,
    to = end_cov,
    by = "day"
  )
  
  t_future <- last_row$t + seq_len(length(simulation_dates))
  
  seasonal_future <-
    seasonal_row$A_calendar +
    seasonal_row$B_calendar * t_future +
    seasonal_row$C_calendar *
    sin(omega * t_future + seasonal_row$phi_calendar)
  
  seasonal_drift <-
    seasonal_row$B_calendar +
    omega * seasonal_row$C_calendar *
    cos(omega * t_future + seasonal_row$phi_calendar)
  
  future_months <- as.integer(format(simulation_dates, "%m"))
  
  sigma_future <- vol_row$sigma_mean[
    match(future_months, vol_row$month)
  ]
  
  list(
    station_code = station,
    last_observed_date = last_row$date,
    X0 = last_row$temp_mean_model,
    t0 = last_row$t,
    simulation_dates = simulation_dates,
    t_future = t_future,
    seasonal_future = seasonal_future,
    seasonal_drift = seasonal_drift,
    sigma_future = sigma_future,
    a = a_row$a_martingale
  )
}

station_inputs <- lapply(
  station_order,
  build_station_inputs
)

names(station_inputs) <- station_order
# ============================================================
# MONTE CARLO CON SHOCK CORRELATI
# ============================================================

simulate_correlated_temperatures <- function(
    station_inputs,
    chol_matrix,
    n_paths
) {
  
  simulation_dates <- station_inputs[[1]]$simulation_dates
  horizon <- length(simulation_dates)
  
  # matrici temperatura per ogni stazione
  temperature_paths <- list(
    COR = matrix(NA_real_, nrow = n_paths, ncol = horizon),
    JUV = matrix(NA_real_, nrow = n_paths, ncol = horizon),
    RHO = matrix(NA_real_, nrow = n_paths, ncol = horizon)
  )
  
  previous_temperature <- list(
    COR = rep(station_inputs$COR$X0, n_paths),
    JUV = rep(station_inputs$JUV$X0, n_paths),
    RHO = rep(station_inputs$RHO$X0, n_paths)
  )
  
  set.seed(20268)
  
  for (day_index in seq_len(horizon)) {
    
    z_uncorrelated <- matrix(
      rnorm(n_paths * 3),
      nrow = n_paths,
      ncol = 3
    )
    
    z_correlated <- z_uncorrelated %*% chol_matrix
    colnames(z_correlated) <- station_order
    
    for (station in station_order) {
      
      a <- station_inputs[[station]]$a
      sigma_t <- station_inputs[[station]]$sigma_future[day_index]
      drift_t <- station_inputs[[station]]$seasonal_drift[day_index]
      seasonal_t <- station_inputs[[station]]$seasonal_future[day_index]
      
      variance_factor <- sqrt(
        (1 - exp(-2 * a)) / (2 * a)
      )
      
      current_temperature <-
        previous_temperature[[station]] +
        drift_t +
        a * (
          seasonal_t -
            previous_temperature[[station]]
        ) +
        sigma_t *
        variance_factor *
        z_correlated[, station]
      
      temperature_paths[[station]][, day_index] <-
        current_temperature
      
      previous_temperature[[station]] <-
        current_temperature
    }
  }
  
  temperature_paths
}

temperature_paths_correlated <- simulate_correlated_temperatures(
  station_inputs = station_inputs,
  chol_matrix = chol_matrix,
  n_paths = n_paths
)
# ============================================================
# WDD PER STAZIONE E INDICE AGGREGATO
# ============================================================

simulation_dates <- station_inputs[[1]]$simulation_dates

contract_columns <-
  simulation_dates >= start_cov &
  simulation_dates <= end_cov

wdd_correlated <- tibble(
  path_id = seq_len(n_paths),
  WDD_COR = rowSums(
    pmax(
      temperature_paths_correlated$COR[, contract_columns, drop = FALSE] - T_base,
      0
    )
  ),
  WDD_JUV = rowSums(
    pmax(
      temperature_paths_correlated$JUV[, contract_columns, drop = FALSE] - T_base,
      0
    )
  ),
  WDD_RHO = rowSums(
    pmax(
      temperature_paths_correlated$RHO[, contract_columns, drop = FALSE] - T_base,
      0
    )
  )
) %>%
  mutate(
    WDD_agg = (WDD_COR + WDD_JUV + WDD_RHO) / 3,
    excess = pmax(WDD_agg - K, 0),
    payoff = N * excess
  )
# ============================================================
# RISULTATI DEL MODELLO CORRELATO
# ============================================================

montecarlo_correlated_summary <- wdd_correlated %>%
  summarise(
    simulations = n(),
    mean_WDD_RHO = mean(WDD_RHO),
    mean_WDD_COR = mean(WDD_COR),
    mean_WDD_JUV = mean(WDD_JUV),
    mean_WDD_agg = mean(WDD_agg),
    sd_WDD_agg = sd(WDD_agg),
    q05_WDD_agg = quantile(WDD_agg, 0.05),
    q50_WDD_agg = quantile(WDD_agg, 0.50),
    q95_WDD_agg = quantile(WDD_agg, 0.95),
    activation_probability = mean(payoff > 0),
    mean_payoff = mean(payoff),
    sd_payoff = sd(payoff),
    montecarlo_se_payoff = sd(payoff) / sqrt(n()),
    actuarial_price = mean(payoff) * exp(-risk_free_rate * contract_years)
  )

print(montecarlo_correlated_summary, width = Inf)
# ============================================================
# CONFRONTO COMPLETO
# ============================================================

model_comparison_extended <- bind_rows(
  
  thesis_replication_summary %>%
    transmute(
      model = "Thesis replication",
      mean_WDD_RHO,
      mean_WDD_COR,
      mean_WDD_JUV,
      mean_WDD_agg,
      sd_WDD_agg,
      activation_probability,
      mean_payoff,
      actuarial_price
    ),
  
  calendar_corrected_summary %>%
    transmute(
      model = "Calendar corrected",
      mean_WDD_RHO,
      mean_WDD_COR,
      mean_WDD_JUV,
      mean_WDD_agg,
      sd_WDD_agg,
      activation_probability,
      mean_payoff,
      actuarial_price
    ),
  
  montecarlo_correlated_summary %>%
    transmute(
      model = "Calendar corrected + correlated shocks",
      mean_WDD_RHO,
      mean_WDD_COR,
      mean_WDD_JUV,
      mean_WDD_agg,
      sd_WDD_agg,
      activation_probability,
      mean_payoff,
      actuarial_price
    )
)

print(model_comparison_extended, width = Inf)
# ============================================================
# GRAFICO DISTRIBUZIONE WDD CORRELATO
# ============================================================

wdd_correlated_plot <- ggplot(
  wdd_correlated,
  aes(x = WDD_agg)
) +
  geom_histogram(
    aes(y = after_stat(density)),
    bins = 45,
    fill = "#8ECAE6",
    color = "white"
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
  labs(
    title = "Aggregate WDD distribution",
    subtitle = "Calendar-corrected model with correlated shocks",
    x = "WDD aggregato",
    y = "Densità"
  ) +
  theme_minimal(base_size = 12)

wdd_correlated_plot
# ============================================================
# SALVATAGGIO
# ============================================================

saveRDS(
  wdd_correlated,
  "data/processed/wdd_mc_calendar_corrected_correlated.rds"
)

write.csv(
  as.data.frame(correlation_matrix),
  "data/processed/residual_correlation_matrix.csv"
)

write.csv(
  montecarlo_correlated_summary,
  "data/processed/montecarlo_summary_calendar_corrected_correlated.csv",
  row.names = FALSE
)

write.csv(
  model_comparison_extended,
  "data/processed/model_comparison_extended.csv",
  row.names = FALSE
)

ggsave(
  filename = "data/processed/wdd_distribution_correlated.png",
  plot = wdd_correlated_plot,
  width = 9,
  height = 6,
  dpi = 300
)

message("Monte Carlo correlato completato.")

print(round(correlation_matrix, 4))
print(montecarlo_correlated_summary, width = Inf)
print(model_comparison_extended, width = Inf)

# ============================================================
# CORRELAZIONE DELLE INNOVAZIONI STANDARDIZZATE
# ============================================================

innovation_long <- weather_corrected %>%
  
  left_join(
    seasonal_corrected %>%
      select(
        station_code,
        B_calendar,
        C_calendar,
        phi_calendar
      ),
    by = "station_code"
  ) %>%
  
  left_join(
    mean_reversion_corrected %>%
      select(
        station_code,
        a_martingale
      ),
    by = "station_code"
  ) %>%
  
  mutate(
    month = as.integer(
      format(date, "%m")
    )
  ) %>%
  
  left_join(
    monthly_volatility_corrected %>%
      select(
        station_code,
        month,
        sigma_mean
      ),
    by = c(
      "station_code",
      "month"
    )
  ) %>%
  
  group_by(station_code) %>%
  arrange(date, .by_group = TRUE) %>%
  
  mutate(
    lag_temperature =
      lag(temp_mean_model),
    
    lag_imputed_flag =
      lag(imputed_flag),
    
    seasonal_drift =
      B_calendar +
      omega *
      C_calendar *
      cos(
        omega * t +
          phi_calendar
      ),
    
    expected_temperature =
      lag_temperature +
      seasonal_drift +
      a_martingale *
      (
        temp_seasonal -
          lag_temperature
      ),
    
    innovation =
      temp_mean_model -
      expected_temperature,
    
    variance_factor =
      sqrt(
        (
          1 -
            exp(-2 * a_martingale)
        ) /
          (2 * a_martingale)
      ),
    
    standardized_innovation =
      innovation /
      (
        sigma_mean *
          variance_factor
      ),
    
    usable_for_correlation =
      !imputed_flag &
      !dplyr::coalesce(
        lag_imputed_flag,
        TRUE
      ) &
      is.finite(
        standardized_innovation
      )
  ) %>%
  
  ungroup() %>%
  filter(usable_for_correlation)
# ============================================================
# CONTROLLO DELLE INNOVAZIONI
# ============================================================

innovation_diagnostics <- innovation_long %>%
  group_by(station_code) %>%
  summarise(
    observations = n(),
    
    mean_innovation =
      mean(standardized_innovation),
    
    sd_innovation =
      sd(standardized_innovation),
    
    min_innovation =
      min(standardized_innovation),
    
    max_innovation =
      max(standardized_innovation),
    
    .groups = "drop"
  )

print(
  innovation_diagnostics,
  width = Inf
)
innovation_wide <- innovation_long %>%
  select(
    date,
    station_code,
    standardized_innovation
  ) %>%
  pivot_wider(
    names_from = station_code,
    values_from = standardized_innovation
  ) %>%
  arrange(date)

correlation_matrix_innovations <- innovation_wide %>%
  select(
    COR,
    JUV,
    RHO
  ) %>%
  cor(
    use = "complete.obs"
  )

print(
  round(
    correlation_matrix_innovations,
    4
  )
)

innovation_eigenvalues <-
  eigen(
    correlation_matrix_innovations
  )$values

print(innovation_eigenvalues)

stopifnot(
  all(innovation_eigenvalues > 0)
)

chol_matrix_innovations <-
  chol(
    correlation_matrix_innovations
  )
temperature_paths_correlated_innovations <-
  simulate_correlated_temperatures(
    station_inputs =
      station_inputs,
    
    chol_matrix =
      chol_matrix_innovations,
    
    n_paths =
      n_paths
  )
# ============================================================
# FUNZIONE DI COSTRUZIONE DEL WDD
# ============================================================

build_correlated_wdd <- function(
    temperature_paths,
    simulation_dates,
    start_cov,
    end_cov,
    T_base,
    K,
    N
) {
  
  contract_columns <-
    simulation_dates >= start_cov &
    simulation_dates <= end_cov
  
  tibble(
    path_id = seq_len(
      nrow(
        temperature_paths$COR
      )
    ),
    
    WDD_COR = rowSums(
      pmax(
        temperature_paths$COR[
          ,
          contract_columns,
          drop = FALSE
        ] -
          T_base,
        0
      )
    ),
    
    WDD_JUV = rowSums(
      pmax(
        temperature_paths$JUV[
          ,
          contract_columns,
          drop = FALSE
        ] -
          T_base,
        0
      )
    ),
    
    WDD_RHO = rowSums(
      pmax(
        temperature_paths$RHO[
          ,
          contract_columns,
          drop = FALSE
        ] -
          T_base,
        0
      )
    )
  ) %>%
    
    mutate(
      WDD_agg =
        (
          WDD_COR +
            WDD_JUV +
            WDD_RHO
        ) / 3,
      
      excess =
        pmax(
          WDD_agg - K,
          0
        ),
      
      payoff =
        N * excess
    )
}
wdd_correlated_innovations <- build_correlated_wdd(
  temperature_paths =
    temperature_paths_correlated_innovations,
  
  simulation_dates =
    simulation_dates,
  
  start_cov =
    start_cov,
  
  end_cov =
    end_cov,
  
  T_base =
    T_base,
  
  K =
    K,
  
  N =
    N
)
montecarlo_correlated_innovations_summary <-
  wdd_correlated_innovations %>%
  
  summarise(
    simulations = n(),
    
    mean_WDD_RHO =
      mean(WDD_RHO),
    
    mean_WDD_COR =
      mean(WDD_COR),
    
    mean_WDD_JUV =
      mean(WDD_JUV),
    
    mean_WDD_agg =
      mean(WDD_agg),
    
    sd_WDD_agg =
      sd(WDD_agg),
    
    q05_WDD_agg =
      quantile(WDD_agg, 0.05),
    
    q50_WDD_agg =
      quantile(WDD_agg, 0.50),
    
    q95_WDD_agg =
      quantile(WDD_agg, 0.95),
    
    activation_probability =
      mean(payoff > 0),
    
    mean_payoff =
      mean(payoff),
    
    sd_payoff =
      sd(payoff),
    
    montecarlo_se_payoff =
      sd(payoff) /
      sqrt(n()),
    
    actuarial_price =
      mean(payoff) *
      exp(
        -risk_free_rate *
          contract_years
      )
  )

print(
  montecarlo_correlated_innovations_summary,
  width = Inf
)
final_model_comparison <- bind_rows(
  
  thesis_replication_summary %>%
    transmute(
      model =
        "Thesis replication",
      mean_WDD_agg,
      sd_WDD_agg,
      activation_probability,
      mean_payoff,
      actuarial_price
    ),
  
  calendar_corrected_summary %>%
    transmute(
      model =
        "Calendar corrected - independent",
      mean_WDD_agg,
      sd_WDD_agg,
      activation_probability,
      mean_payoff,
      actuarial_price
    ),
  
  montecarlo_correlated_summary %>%
    transmute(
      model =
        "Correlated seasonal residuals",
      mean_WDD_agg,
      sd_WDD_agg,
      activation_probability,
      mean_payoff,
      actuarial_price
    ),
  
  montecarlo_correlated_innovations_summary %>%
    transmute(
      model =
        "Correlated standardized innovations",
      mean_WDD_agg,
      sd_WDD_agg,
      activation_probability,
      mean_payoff,
      actuarial_price
    )
)

print(
  final_model_comparison,
  width = Inf
)
write.csv(
  correlation_matrix_innovations,
  "data/processed/innovation_correlation_matrix.csv"
)

write.csv(
  innovation_diagnostics,
  "data/processed/innovation_diagnostics.csv",
  row.names = FALSE
)

write.csv(
  montecarlo_correlated_innovations_summary,
  "data/processed/montecarlo_summary_correlated_innovations.csv",
  row.names = FALSE
)

write.csv(
  final_model_comparison,
  "data/processed/final_model_comparison.csv",
  row.names = FALSE
)

saveRDS(
  wdd_correlated_innovations,
  "data/processed/wdd_mc_correlated_innovations.rds"
)

# ============================================================
# DIAGNOSTICA TEMPORALE DELLE INNOVAZIONI
# ============================================================

innovation_time_diagnostics <- innovation_long %>%
  group_by(station_code) %>%
  arrange(date, .by_group = TRUE) %>%
  summarise(
    observations = n(),
    
    autocorrelation_lag1 = cor(
      standardized_innovation[-1],
      standardized_innovation[-n()]
    ),
    
    autocorrelation_lag2 = cor(
      standardized_innovation[-c(1, 2)],
      standardized_innovation[-c(n() - 1, n())]
    ),
    
    autocorrelation_lag7 = cor(
      standardized_innovation[-seq_len(7)],
      standardized_innovation[-((n() - 6):n())]
    ),
    
    skewness =
      mean(
        (
          (
            standardized_innovation -
              mean(standardized_innovation)
          ) /
            sd(standardized_innovation)
        )^3
      ),
    
    excess_kurtosis =
      mean(
        (
          (
            standardized_innovation -
              mean(standardized_innovation)
          ) /
            sd(standardized_innovation)
        )^4
      ) - 3,
    
    .groups = "drop"
  )

print(
  innovation_time_diagnostics,
  width = Inf
)

# ============================================================
# TEST DI LJUNG-BOX
# ============================================================

ljung_box_results <- innovation_long %>%
  group_split(station_code) %>%
  purrr::map_dfr(
    function(data_station) {
      
      station <- first(
        data_station$station_code
      )
      
      test_result <- Box.test(
        data_station$standardized_innovation,
        lag = 20,
        type = "Ljung-Box",
        fitdf = 0
      )
      
      tibble(
        station_code = station,
        statistic = unname(test_result$statistic),
        degrees_freedom = unname(test_result$parameter),
        p_value = test_result$p.value
      )
    }
  )

print(
  ljung_box_results,
  width = Inf
)
# ============================================================
# QQ PLOT DELLE INNOVAZIONI STANDARDIZZATE
# ============================================================

innovation_qq_plot <- ggplot(
  innovation_long,
  aes(sample = standardized_innovation)
) +
  stat_qq(
    alpha = 0.35,
    size = 0.8
  ) +
  stat_qq_line(
    linewidth = 0.9
  ) +
  facet_wrap(
    ~ station_code,
    ncol = 3
  ) +
  labs(
    title = "Normality diagnostics of standardised innovations",
    subtitle = "QQ plot of standardised innovations",
    x = "Theoretical normal quantiles",
    y = "Observed quantiles"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    strip.text = element_text(face = "bold")
  )

innovation_qq_plot
write.csv(
  innovation_time_diagnostics,
  "data/processed/innovation_time_diagnostics.csv",
  row.names = FALSE
)

write.csv(
  ljung_box_results,
  "data/processed/innovation_ljung_box.csv",
  row.names = FALSE
)

ggsave(
  "data/processed/innovation_qq_plot.png",
  plot = innovation_qq_plot,
  width = 10,
  height = 4.5,
  dpi = 300
)
# ============================================================
# CORRELAZIONE DELLE INNOVAZIONI NEI MESI INVERNALI
# ============================================================

innovation_winter_wide <- innovation_long %>%
  filter(
    as.integer(format(date, "%m")) %in% c(12, 1, 2)
  ) %>%
  select(
    date,
    station_code,
    standardized_innovation
  ) %>%
  pivot_wider(
    names_from = station_code,
    values_from = standardized_innovation
  ) %>%
  arrange(date)

correlation_matrix_winter <- innovation_winter_wide %>%
  select(COR, JUV, RHO) %>%
  cor(use = "complete.obs")

print(
  round(correlation_matrix_winter, 4)
)



# ============================================================
# MONTE CARLO CON CORRELAZIONE INVERNALE DELLE INNOVAZIONI
# ============================================================

winter_eigenvalues <- eigen(
  correlation_matrix_winter
)$values

print(winter_eigenvalues)

stopifnot(
  all(winter_eigenvalues > 0)
)

chol_matrix_winter <- chol(
  correlation_matrix_winter
)

temperature_paths_correlated_winter <-
  simulate_correlated_temperatures(
    station_inputs = station_inputs,
    chol_matrix = chol_matrix_winter,
    n_paths = n_paths
  )

wdd_correlated_winter <- build_correlated_wdd(
  temperature_paths =
    temperature_paths_correlated_winter,
  
  simulation_dates =
    simulation_dates,
  
  start_cov =
    start_cov,
  
  end_cov =
    end_cov,
  
  T_base =
    T_base,
  
  K =
    K,
  
  N =
    N
)

# ============================================================
# RISULTATI DELLA SPECIFICAZIONE INVERNALE
# ============================================================

montecarlo_correlated_winter_summary <-
  wdd_correlated_winter %>%
  summarise(
    simulations = n(),
    
    mean_WDD_RHO = mean(WDD_RHO),
    mean_WDD_COR = mean(WDD_COR),
    mean_WDD_JUV = mean(WDD_JUV),
    
    mean_WDD_agg = mean(WDD_agg),
    sd_WDD_agg = sd(WDD_agg),
    
    q05_WDD_agg = quantile(WDD_agg, 0.05),
    q50_WDD_agg = quantile(WDD_agg, 0.50),
    q95_WDD_agg = quantile(WDD_agg, 0.95),
    
    activation_probability =
      mean(payoff > 0),
    
    mean_payoff =
      mean(payoff),
    
    sd_payoff =
      sd(payoff),
    
    montecarlo_se_payoff =
      sd(payoff) / sqrt(n()),
    
    actuarial_price =
      mean(payoff) *
      exp(
        -risk_free_rate *
          contract_years
      )
  )

print(
  montecarlo_correlated_winter_summary,
  width = Inf
)
# ============================================================
# CONFRONTO FINALE DELLE SPECIFICAZIONI
# ============================================================

# ============================================================
# CONFRONTO FINALE DELLE SPECIFICAZIONI
# ============================================================

final_model_comparison <- bind_rows(
  
  thesis_replication_summary %>%
    transmute(
      model = "Thesis replication",
      mean_WDD_agg,
      sd_WDD_agg,
      activation_probability,
      mean_payoff,
      actuarial_price
    ),
  
  calendar_corrected_summary %>%
    transmute(
      model = "Calendar corrected - independent",
      mean_WDD_agg,
      sd_WDD_agg,
      activation_probability,
      mean_payoff,
      actuarial_price
    ),
  
  montecarlo_correlated_summary %>%
    transmute(
      model = "Correlated seasonal residuals",
      mean_WDD_agg,
      sd_WDD_agg,
      activation_probability,
      mean_payoff,
      actuarial_price
    ),
  
  montecarlo_correlated_innovations_summary %>%
    transmute(
      model = "Correlated innovations - annual",
      mean_WDD_agg,
      sd_WDD_agg,
      activation_probability,
      mean_payoff,
      actuarial_price
    ),
  
  montecarlo_correlated_winter_summary %>%
    transmute(
      model = "Correlated innovations - winter",
      mean_WDD_agg,
      sd_WDD_agg,
      activation_probability,
      mean_payoff,
      actuarial_price
    )
)

# Prezzo del modello calendar-corrected con shock indipendenti
independent_price <- calendar_corrected_summary %>%
  pull(actuarial_price)

# ============================================================
# DIFFERENZE RISPETTO AL MODELLO INDIPENDENTE
# ============================================================

final_model_comparison <- final_model_comparison %>%
  mutate(
    comparable_with_corrected_model =
      model != "Thesis replication",
    
    price_difference_vs_independent =
      if_else(
        comparable_with_corrected_model,
        actuarial_price - independent_price,
        NA_real_
      ),
    
    price_change_vs_independent_pct =
      if_else(
        comparable_with_corrected_model,
        100 *
          (
            actuarial_price -
              independent_price
          ) /
          independent_price,
        NA_real_
      )
  )

print(
  final_model_comparison,
  width = Inf
)

print(
  final_model_comparison,
  width = Inf
)
independent_price <-
  calendar_corrected_summary$actuarial_price

final_model_comparison <- final_model_comparison %>%
  mutate(
    price_difference_vs_independent =
      actuarial_price -
      independent_price,
    
    price_change_vs_independent_pct =
      100 *
      (
        actuarial_price -
          independent_price
      ) /
      independent_price
  )

print(
  final_model_comparison,
  width = Inf
)
write.csv(
  correlation_matrix_winter,
  "data/processed/innovation_correlation_matrix_winter.csv"
)

write.csv(
  montecarlo_correlated_winter_summary,
  "data/processed/montecarlo_summary_correlated_innovations_winter.csv",
  row.names = FALSE
)

write.csv(
  final_model_comparison,
  "data/processed/final_model_comparison.csv",
  row.names = FALSE
)

saveRDS(
  wdd_correlated_winter,
  "data/processed/wdd_mc_correlated_innovations_winter.rds"
)

message(
  "Specificazione finale con correlazione invernale completata."
)
