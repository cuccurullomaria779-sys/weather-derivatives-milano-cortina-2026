# ============================================================
# 05 - MONTE CARLO CALENDAR-CORRECTED
# ============================================================

library(dplyr)
library(purrr)
library(tidyr)
library(tibble)
library(ggplot2)

weather_corrected <- readRDS(
  "data/processed/weather_alaton_calendar_corrected.rds"
)

seasonal_corrected <- read.csv(
  "data/processed/seasonal_parameters_calendar_corrected.csv"
)

weather_corrected <- weather_corrected %>%
  mutate(date = as.Date(date)) %>%
  left_join(
    seasonal_corrected,
    by = "station_code"
  ) %>%
  arrange(station_code, date)

# ============================================================
# MEAN REVERSION SUL CALENDARIO CONTINUO
# ============================================================

estimate_mean_reversion_corrected <- function(data_station) {
  
  estimation_base <- data_station %>%
    arrange(date) %>%
    mutate(
      lag_t = lag(t),
      
      cumulative_variance = map_dbl(
        seq_len(n()),
        function(i) {
          var(
            temp_mean_model[seq_len(i)]
          )
        }
      ),
      
      lag_cumulative_variance =
        lag(cumulative_variance),
      
      lag_temp =
        lag(temp_mean_model),
      
      lag_temp_seasonal =
        lag(temp_seasonal),
      
      lag_Y =
        (
          lag_temp_seasonal -
            lag_temp
        ) /
        lag_cumulative_variance
    )
  
  estimation_data <- estimation_base %>%
    filter(
      is.finite(lag_Y),
      !is.na(lag_temp),
      !is.na(lag_temp_seasonal)
    )
  
  numerator_martingale <- sum(
    estimation_data$lag_Y *
      (
        estimation_data$temp_mean_model -
          estimation_data$temp_seasonal
      )
  )
  
  denominator_martingale <- sum(
    estimation_data$lag_Y *
      (
        estimation_data$lag_temp -
          estimation_data$lag_temp_seasonal
      )
  )
  
  martingale_ratio <-
    numerator_martingale /
    denominator_martingale
  
  if (
    !is.finite(martingale_ratio) ||
    martingale_ratio <= 0
  ) {
    stop("Rapporto martingala non valido.")
  }
  
  a_martingale <-
    -log(martingale_ratio)
  
  B_station <- first(
    estimation_data$B_calendar
  )
  
  C_station <- first(
    estimation_data$C_calendar
  )
  
  phi_station <- first(
    estimation_data$phi_calendar
  )
  
  omega_station <- first(
    estimation_data$omega
  )
  
  numerator_score <- sum(
    estimation_data$lag_Y *
      (
        estimation_data$temp_mean_model -
          estimation_data$lag_temp -
          B_station -
          C_station *
          omega_station *
          cos(
            omega_station *
              estimation_data$lag_t +
              phi_station
          )
      )
  )
  
  denominator_score <- sum(
    estimation_data$lag_Y *
      (
        estimation_data$lag_temp_seasonal -
          estimation_data$lag_temp
      )
  )
  
  a_score <-
    numerator_score /
    denominator_score
  
  tibble(
    observations_estimation =
      nrow(estimation_data),
    
    a_martingale =
      a_martingale,
    
    a_score =
      a_score,
    
    difference_percentage =
      100 *
      (
        a_score -
          a_martingale
      ) /
      a_martingale,
    
    half_life_martingale_days =
      log(2) /
      a_martingale,
    
    half_life_score_days =
      log(2) /
      a_score
  )
}
mean_reversion_corrected <- weather_corrected %>%
  group_split(station_code) %>%
  map_dfr(
    function(data_station) {
      
      station <-
        first(data_station$station_code)
      
      estimate_mean_reversion_corrected(
        data_station
      ) %>%
        mutate(
          station_code = station,
          .before = 1
        )
    }
  ) %>%
  arrange(station_code)

print(
  mean_reversion_corrected,
  width = Inf
)

# ============================================================
# VOLATILITÀ MENSILE CALENDAR-CORRECTED
# ============================================================

estimate_volatility_corrected <- function(
    data_station,
    a_martingale
) {
  
  volatility_base <- data_station %>%
    arrange(date) %>%
    mutate(
      month =
        as.integer(format(date, "%m")),
      
      X =
        seasonal_residual,
      
      X_lag =
        lag(X),
      
      dX =
        X - X_lag,
      
      temp_lag =
        lag(temp_mean_model),
      
      seasonal_lag =
        lag(temp_seasonal)
    )
  
  estimation_1 <- volatility_base %>%
    group_by(month) %>%
    summarise(
      observations_estimation_1 =
        sum(!is.na(dX)),
      
      sigma_estimation_1 =
        sqrt(
          mean(
            dX^2,
            na.rm = TRUE
          )
        ),
      
      .groups = "drop"
    )
  
  estimation_2 <- volatility_base %>%
    filter(
      !is.na(temp_lag),
      !is.na(seasonal_lag)
    ) %>%
    mutate(
      predicted_adjusted =
        a_martingale *
        seasonal_lag +
        (1 - a_martingale) *
        temp_lag,
      
      observed_adjusted =
        temp_mean_model -
        (
          temp_seasonal -
            seasonal_lag
        ),
      
      innovation_residual =
        observed_adjusted -
        predicted_adjusted
    ) %>%
    group_by(month) %>%
    summarise(
      observations_estimation_2 =
        n(),
      
      sigma_estimation_2 =
        sqrt(
          mean(
            innovation_residual^2,
            na.rm = TRUE
          )
        ),
      
      .groups = "drop"
    )
  
  estimation_1 %>%
    left_join(
      estimation_2,
      by = "month"
    ) %>%
    mutate(
      sigma_mean =
        (
          sigma_estimation_1 +
            sigma_estimation_2
        ) / 2,
      
      month_name =
        month.name[month]
    ) %>%
    arrange(month)
}
monthly_volatility_corrected <- weather_corrected %>%
  group_split(station_code) %>%
  map_dfr(
    function(data_station) {
      
      station <-
        first(data_station$station_code)
      
      station_a <- mean_reversion_corrected %>%
        filter(
          station_code == station
        ) %>%
        pull(a_martingale)
      
      estimate_volatility_corrected(
        data_station,
        station_a
      ) %>%
        mutate(
          station_code = station,
          a_used = station_a,
          .before = 1
        )
    }
  ) %>%
  arrange(station_code, month)

print(
  monthly_volatility_corrected,
  n = Inf,
  width = Inf
)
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
# ============================================================
# FUNZIONE MONTE CARLO CALENDAR-CORRECTED
# ============================================================

simulate_station_corrected <- function(
    station,
    weather_data,
    seasonal_table,
    mean_reversion_table,
    volatility_table,
    start_cov,
    end_cov,
    n_paths,
    T_base,
    seed
) {
  
  station_history <- weather_data %>%
    filter(
      station_code == station
    ) %>%
    arrange(date)
  
  last_row <- station_history %>%
    filter(
      date < start_cov
    ) %>%
    slice_tail(n = 1)
  
  if (nrow(last_row) != 1) {
    stop(
      paste(
        "Stato iniziale non disponibile per",
        station
      )
    )
  }
  
  seasonal_row <- seasonal_table %>%
    filter(
      station_code == station
    )
  
  A <- seasonal_row$A_calendar
  B <- seasonal_row$B_calendar
  C <- seasonal_row$C_calendar
  phi <- seasonal_row$phi_calendar
  
  a <- mean_reversion_table %>%
    filter(
      station_code == station
    ) %>%
    pull(a_martingale)
  
  last_observed_date <-
    last_row$date
  
  t0 <-
    last_row$t
  
  # Stato effettivamente osservato al 10 novembre
  X0 <-
    last_row$temp_mean_model
  
  # Simuliamo anche i 20 giorni precedenti al contratto
  simulation_dates <- seq.Date(
    from = last_observed_date + 1,
    to = end_cov,
    by = "day"
  )
  
  horizon <-
    length(simulation_dates)
  
  t_future <-
    t0 + seq_len(horizon)
  
  seasonal_future <-
    A +
    B * t_future +
    C * sin(
      omega * t_future + phi
    )
  
  seasonal_drift <-
    B +
    omega * C *
    cos(
      omega * t_future + phi
    )
  
  future_months <-
    as.integer(
      format(
        simulation_dates,
        "%m"
      )
    )
  
  station_volatility <- volatility_table %>%
    filter(
      station_code == station
    )
  
  sigma_future <-
    station_volatility$sigma_mean[
      match(
        future_months,
        station_volatility$month
      )
    ]
  
  if (any(is.na(sigma_future))) {
    stop(
      paste(
        "Sigma mensile mancante per",
        station
      )
    )
  }
  
  variance_factor <- sqrt(
    (
      1 -
        exp(-2 * a)
    ) /
      (2 * a)
  )
  
  set.seed(seed)
  
  gaussian_shocks <- matrix(
    rnorm(
      n_paths * horizon
    ),
    nrow = n_paths,
    ncol = horizon
  )
  
  temperature_paths <- matrix(
    NA_real_,
    nrow = n_paths,
    ncol = horizon
  )
  
  previous_temperature <- rep(
    X0,
    n_paths
  )
  
  for (day_index in seq_len(horizon)) {
    
    current_temperature <-
      previous_temperature +
      seasonal_drift[day_index] +
      a *
      (
        seasonal_future[day_index] -
          previous_temperature
      ) +
      sigma_future[day_index] *
      variance_factor *
      gaussian_shocks[, day_index]
    
    temperature_paths[, day_index] <-
      current_temperature
    
    previous_temperature <-
      current_temperature
  }
  
  # Solo dicembre-febbraio contribuisce al WDD
  contract_columns <-
    simulation_dates >= start_cov &
    simulation_dates <= end_cov
  
  contract_temperatures <-
    temperature_paths[
      ,
      contract_columns,
      drop = FALSE
    ]
  
  wdd_values <- rowSums(
    pmax(
      contract_temperatures -
        T_base,
      0
    )
  )
  
  sample_ids <-
    seq_len(50)
  
  sample_matrix <-
    temperature_paths[
      sample_ids,
      ,
      drop = FALSE
    ]
  
  sample_paths <- expand_grid(
    path_id = sample_ids,
    day_index = seq_len(horizon)
  ) %>%
    mutate(
      station_code = station,
      
      date =
        simulation_dates[day_index],
      
      temp_sim =
        as.vector(
          t(sample_matrix)
        )
    ) %>%
    select(
      station_code,
      path_id,
      date,
      temp_sim
    )
  
  mean_temperature <- tibble(
    station_code = station,
    date = simulation_dates,
    t = t_future,
    temp_seasonal = seasonal_future,
    temp_mc_mean =
      colMeans(temperature_paths)
  )
  
  list(
    station_code = station,
    last_observed_date =
      last_observed_date,
    initial_temperature =
      X0,
    t0 = t0,
    WDD = tibble(
      path_id = seq_len(n_paths),
      WDD = wdd_values
    ),
    sample_paths = sample_paths,
    mean_temperature = mean_temperature
  )
}
simulation_COR_corrected <- simulate_station_corrected(
  station = "COR",
  weather_data = weather_corrected,
  seasonal_table = seasonal_corrected,
  mean_reversion_table = mean_reversion_corrected,
  volatility_table = monthly_volatility_corrected,
  start_cov = start_cov,
  end_cov = end_cov,
  n_paths = n_paths,
  T_base = T_base,
  seed = 20261
)

simulation_JUV_corrected <- simulate_station_corrected(
  station = "JUV",
  weather_data = weather_corrected,
  seasonal_table = seasonal_corrected,
  mean_reversion_table = mean_reversion_corrected,
  volatility_table = monthly_volatility_corrected,
  start_cov = start_cov,
  end_cov = end_cov,
  n_paths = n_paths,
  T_base = T_base,
  seed = 20262
)

simulation_RHO_corrected <- simulate_station_corrected(
  station = "RHO",
  weather_data = weather_corrected,
  seasonal_table = seasonal_corrected,
  mean_reversion_table = mean_reversion_corrected,
  volatility_table = monthly_volatility_corrected,
  start_cov = start_cov,
  end_cov = end_cov,
  n_paths = n_paths,
  T_base = T_base,
  seed = 20263
)
# ============================================================
# WDD E PAYOFF CALENDAR-CORRECTED
# ============================================================

wdd_corrected <- simulation_RHO_corrected$WDD %>%
  rename(WDD_RHO = WDD) %>%
  inner_join(
    simulation_COR_corrected$WDD %>%
      rename(WDD_COR = WDD),
    by = "path_id"
  ) %>%
  inner_join(
    simulation_JUV_corrected$WDD %>%
      rename(WDD_JUV = WDD),
    by = "path_id"
  ) %>%
  mutate(
    WDD_agg =
      (
        WDD_RHO +
          WDD_COR +
          WDD_JUV
      ) / 3,
    
    excess =
      pmax(
        WDD_agg - K,
        0
      ),
    
    payoff =
      N * excess
  )
montecarlo_corrected_summary <- wdd_corrected %>%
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
  montecarlo_corrected_summary,
  width = Inf
)
thesis_replication_summary <- read.csv(
  "data/processed/montecarlo_summary_thesis_replication.csv"
) %>%
  tibble::as_tibble()

model_comparison <- bind_rows(
  thesis_replication_summary %>%
    transmute(
      model =
        "Thesis replication",
      
      mean_WDD_RHO,
      mean_WDD_COR,
      mean_WDD_JUV,
      mean_WDD_agg,
      sd_WDD_agg,
      activation_probability,
      mean_payoff,
      actuarial_price
    ),
  
  montecarlo_corrected_summary %>%
    transmute(
      model =
        "Calendar corrected",
      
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

print(model_comparison)

sample_paths_corrected <- bind_rows(
  simulation_COR_corrected$sample_paths,
  simulation_JUV_corrected$sample_paths,
  simulation_RHO_corrected$sample_paths
)

mean_temperature_corrected <- bind_rows(
  simulation_COR_corrected$mean_temperature,
  simulation_JUV_corrected$mean_temperature,
  simulation_RHO_corrected$mean_temperature
)

station_colors <- c(
  "COR" = "#2A9D8F",
  "JUV" = "#E76F51",
  "RHO" = "#457B9D"
)

Sys.setlocale("LC_TIME", "English")

corrected_temperature_plot <- ggplot() +
  geom_line(
    data = sample_paths_corrected,
    aes(
      x = date,
      y = temp_sim,
      group = interaction(
        station_code,
        path_id
      ),
      color = station_code
    ),
    linewidth = 0.30,
    alpha = 0.18,
    show.legend = FALSE
  ) +
  geom_line(
    data = mean_temperature_corrected,
    aes(
      x = date,
      y = temp_mc_mean,
      color = station_code
    ),
    linewidth = 1.2
  ) +
  geom_line(
    data = mean_temperature_corrected,
    aes(
      x = date,
      y = temp_seasonal
    ),
    color = "#E9C46A",
    linewidth = 0.95,
    linetype = "22"
  ) +
  geom_vline(
    xintercept =
      as.numeric(start_cov),
    linetype = "dotted",
    linewidth = 0.8
  ) +
  facet_wrap(
    ~ station_code,
    ncol = 1
  ) +
  scale_color_manual(
    values = station_colors,
    name = "Station",
    labels = c(
      "COR" = "Corsico",
      "JUV" = "Viale Juvara",
      "RHO" = "Rho"
    )
  ) +
  scale_x_date(
    date_breaks = "1 month",
    date_labels = "%b"
  ) +
  labs(
    title =
      "Calendar-corrected Monte Carlo simulation",
    subtitle =
      "50 paths shown out of 10,000 simulated paths per station",
    caption =
      "Vertical line: contract start | Gold line: seasonal component",
    x = NULL,
    y = "Daily mean temperature (°C)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title =
      element_text(
        face = "bold",
        size = 17
      ),
    
    strip.text =
      element_text(
        face = "bold"
      ),
    
    legend.position =
      "top",
    
    panel.grid.minor =
      element_blank(),
    
    plot.caption =
      element_text(
        hjust = 0,
        face = "italic"
      )
  )

corrected_temperature_plot
saveRDS(
  wdd_corrected,
  "data/processed/wdd_mc_calendar_corrected.rds"
)

write.csv(
  mean_reversion_corrected,
  "data/processed/mean_reversion_calendar_corrected.csv",
  row.names = FALSE
)

write.csv(
  monthly_volatility_corrected,
  "data/processed/monthly_volatility_calendar_corrected.csv",
  row.names = FALSE
)

write.csv(
  montecarlo_corrected_summary,
  "data/processed/montecarlo_summary_calendar_corrected.csv",
  row.names = FALSE
)

write.csv(
  model_comparison,
  "data/processed/model_comparison.csv",
  row.names = FALSE
)

ggsave(
  filename =
    "data/processed/temperature_simulation_calendar_corrected.png",
  plot =
    corrected_temperature_plot,
  width = 10,
  height = 9,
  dpi = 300
)

message(
  "Monte Carlo calendar-corrected completato."
)
