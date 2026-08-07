# ============================================================
# 04 - SIMULAZIONE MONTE CARLO
# Versione 1: replica del Capitolo 4
# ============================================================

library(dplyr)
library(tidyr)
library(tibble)
library(ggplot2)

weather_replication <- readRDS(
  "data/processed/weather_alaton_thesis_replication.rds"
)

seasonal_parameters <- read.csv(
  "data/processed/seasonal_parameters_thesis_replication.csv"
)

mean_reversion <- read.csv(
  "data/processed/mean_reversion_thesis_replication.csv"
)

monthly_volatility <- readRDS(
  "data/processed/monthly_volatility_thesis_replication.rds"
)
# ============================================================
# PARAMETRI DELLA SIMULAZIONE E DEL CONTRATTO
# ============================================================

start_cov <- as.Date("2025-12-01")
end_cov   <- as.Date("2026-02-28")

future_dates <- seq.Date(
  from = start_cov,
  to = end_cov,
  by = "day"
)

length(future_dates)
n_paths <- 10000L

T_base <- 6
K      <- 92.18667
N      <- 200

risk_free_rate <- 0.02
contract_years <- 0.25

omega <- 2 * pi / 365
# ============================================================
# FUNZIONE DI SIMULAZIONE PER SINGOLA STAZIONE
# THESIS REPLICATION
# ============================================================

simulate_station_thesis <- function(
    station,
    weather_data,
    seasonal_table,
    mean_reversion_table,
    volatility_table,
    future_dates,
    n_paths,
    T_base,
    seed
) {
  
  # ----------------------------------------------------------
  # PARAMETRI STAGIONALI
  # ----------------------------------------------------------
  
  station_seasonal <- seasonal_table %>%
    filter(station_code == station)
  
  if (nrow(station_seasonal) != 1) {
    stop(
      paste(
        "Parametri stagionali mancanti o duplicati per",
        station
      )
    )
  }
  
  A <- station_seasonal$A_replication
  B <- station_seasonal$B_replication
  C <- station_seasonal$C_replication
  phi <- station_seasonal$phi_replication
  
  # ----------------------------------------------------------
  # PARAMETRO DI MEAN REVERSION
  # ----------------------------------------------------------
  
  a <- mean_reversion_table %>%
    filter(station_code == station) %>%
    pull(a_martingale)
  
  if (length(a) != 1 || !is.finite(a) || a <= 0) {
    stop(
      paste(
        "Parametro di mean reversion non valido per",
        station
      )
    )
  }
  
  # ----------------------------------------------------------
  # INDICE TEMPORALE INIZIALE
  # ----------------------------------------------------------
  
  station_history <- weather_data %>%
    filter(station_code == station) %>%
    arrange(date)
  
  t0 <- max(
    station_history$t_replication,
    na.rm = TRUE
  )
  
  last_observed_date <- max(
    station_history$date,
    na.rm = TRUE
  )
  
  # Stato iniziale sulla curva deterministica
  X0 <-
    A +
    B * t0 +
    C * sin(
      omega * t0 + phi
    )
  
  # Replica del codice originario:
  # 1 dicembre = t0 + 1
  horizon <- length(future_dates)
  
  t_future <- t0 + seq_len(horizon)
  
  # ----------------------------------------------------------
  # COMPONENTE STAGIONALE FUTURA
  # ----------------------------------------------------------
  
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
  
  # ----------------------------------------------------------
  # VOLATILITÀ MENSILE
  # ----------------------------------------------------------
  
  station_volatility <- volatility_table %>%
    filter(station_code == station) %>%
    select(month, sigma_mean)
  
  future_months <- as.integer(
    format(future_dates, "%m")
  )
  
  sigma_future <- station_volatility$sigma_mean[
    match(
      future_months,
      station_volatility$month
    )
  ]
  
  if (any(is.na(sigma_future))) {
    stop(
      paste(
        "Volatilità mensile mancante per",
        station
      )
    )
  }
  
  # ----------------------------------------------------------
  # INNOVAZIONI GAUSSIANE
  # ----------------------------------------------------------
  
  set.seed(seed)
  
  gaussian_shocks <- matrix(
    rnorm(
      n_paths * horizon
    ),
    nrow = n_paths,
    ncol = horizon
  )
  
  variance_factor <- sqrt(
    (
      1 -
        exp(-2 * a)
    ) /
      (2 * a)
  )
  
  # ----------------------------------------------------------
  # SIMULAZIONE DELLE TRAIETTORIE
  # ----------------------------------------------------------
  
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
  
  # ----------------------------------------------------------
  # CALCOLO DEL WDD PER PERCORSO
  # ----------------------------------------------------------
  
  wdd_values <- rowSums(
    pmax(
      temperature_paths - T_base,
      0
    )
  )
  
  wdd_result <- tibble(
    path_id = seq_len(n_paths),
    WDD = wdd_values
  )
  
  # ----------------------------------------------------------
  # MEDIA MONTE CARLO GIORNALIERA
  # ----------------------------------------------------------
  
  mean_temperature <- tibble(
    station_code = station,
    date = future_dates,
    t_replication = t_future,
    temp_seasonal = seasonal_future,
    temp_mc_mean = colMeans(
      temperature_paths
    )
  )
  
  # ----------------------------------------------------------
  # CAMPIONE DI 50 TRAIETTORIE PER I GRAFICI
  # ----------------------------------------------------------
  
  sample_path_ids <- seq_len(
    min(
      50,
      n_paths
    )
  )
  
  sample_matrix <- temperature_paths[
    sample_path_ids,
    ,
    drop = FALSE
  ]
  
  sample_paths <- expand_grid(
    path_id = sample_path_ids,
    day_index = seq_len(horizon)
  ) %>%
    mutate(
      station_code = station,
      date = future_dates[day_index],
      temp_sim = as.vector(
        t(sample_matrix)
      )
    ) %>%
    select(
      station_code,
      path_id,
      date,
      temp_sim
    )
  
  list(
    station_code = station,
    last_observed_date = last_observed_date,
    t0 = t0,
    initial_temperature = X0,
    WDD = wdd_result,
    mean_temperature = mean_temperature,
    sample_paths = sample_paths
  )
}
# ============================================================
# SIMULAZIONE DELLE TRE STAZIONI
# ============================================================

simulation_COR <- simulate_station_thesis(
  station = "COR",
  weather_data = weather_replication,
  seasonal_table = seasonal_parameters,
  mean_reversion_table = mean_reversion,
  volatility_table = monthly_volatility,
  future_dates = future_dates,
  n_paths = n_paths,
  T_base = T_base,
  seed = 20261
)

simulation_JUV <- simulate_station_thesis(
  station = "JUV",
  weather_data = weather_replication,
  seasonal_table = seasonal_parameters,
  mean_reversion_table = mean_reversion,
  volatility_table = monthly_volatility,
  future_dates = future_dates,
  n_paths = n_paths,
  T_base = T_base,
  seed = 20262
)

simulation_RHO <- simulate_station_thesis(
  station = "RHO",
  weather_data = weather_replication,
  seasonal_table = seasonal_parameters,
  mean_reversion_table = mean_reversion,
  volatility_table = monthly_volatility,
  future_dates = future_dates,
  n_paths = n_paths,
  T_base = T_base,
  seed = 20263
)
# ============================================================
# AUDIT DELLE DATE E DEGLI INDICI
# ============================================================

simulation_timing_audit <- tibble(
  station_code = c(
    "COR",
    "JUV",
    "RHO"
  ),
  
  last_observed_date = c(
    simulation_COR$last_observed_date,
    simulation_JUV$last_observed_date,
    simulation_RHO$last_observed_date
  ),
  
  first_simulated_date = start_cov,
  
  calendar_gap_days =
    as.integer(
      first_simulated_date -
        last_observed_date
    ),
  
  t0 = c(
    simulation_COR$t0,
    simulation_JUV$t0,
    simulation_RHO$t0
  ),
  
  first_simulated_t = t0 + 1
)

print(
  simulation_timing_audit,
  width = Inf
)
# ============================================================
# WDD DELLE TRE STAZIONI E INDICE AGGREGATO
# ============================================================

wdd_mc <- simulation_RHO$WDD %>%
  rename(
    WDD_RHO = WDD
  ) %>%
  inner_join(
    simulation_COR$WDD %>%
      rename(
        WDD_COR = WDD
      ),
    by = "path_id"
  ) %>%
  inner_join(
    simulation_JUV$WDD %>%
      rename(
        WDD_JUV = WDD
      ),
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

glimpse(wdd_mc)
# ============================================================
# STATISTICHE MONTE CARLO
# ============================================================

montecarlo_summary <- wdd_mc %>%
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
      quantile(
        WDD_agg,
        0.05
      ),
    
    q50_WDD_agg =
      quantile(
        WDD_agg,
        0.50
      ),
    
    q95_WDD_agg =
      quantile(
        WDD_agg,
        0.95
      ),
    
    activation_probability =
      mean(
        payoff > 0
      ),
    
    mean_payoff =
      mean(payoff),
    
    sd_payoff =
      sd(payoff),
    
    q05_payoff =
      quantile(
        payoff,
        0.05
      ),
    
    q50_payoff =
      quantile(
        payoff,
        0.50
      ),
    
    q95_payoff =
      quantile(
        payoff,
        0.95
      ),
    
    montecarlo_se_payoff =
      sd(payoff) /
      sqrt(n()),
    
    actuarial_price =
      mean(payoff) *
      exp(
        -risk_free_rate *
          contract_years
      ),
    
    actuarial_price_mc_se =
      montecarlo_se_payoff *
      exp(
        -risk_free_rate *
          contract_years
      )
  )

print(
  montecarlo_summary,
  width = Inf
)
# ============================================================
# AUDIT DI REPLICA DEL CAPITOLO 4
# ============================================================

thesis_benchmarks <- tibble(
  metric = c(
    "mean_WDD_agg",
    "mean_payoff",
    "actuarial_price"
  ),
  
  thesis_value = c(
    205.5,
    22657,
    22544
  )
)

replication_values <- tibble(
  metric = c(
    "mean_WDD_agg",
    "mean_payoff",
    "actuarial_price"
  ),
  
  replication_value = c(
    montecarlo_summary$mean_WDD_agg,
    montecarlo_summary$mean_payoff,
    montecarlo_summary$actuarial_price
  )
)

montecarlo_replication_audit <-
  thesis_benchmarks %>%
  left_join(
    replication_values,
    by = "metric"
  ) %>%
  mutate(
    absolute_difference =
      replication_value -
      thesis_value,
    
    percentage_difference =
      100 *
      absolute_difference /
      thesis_value
  )

print(
  montecarlo_replication_audit,
  width = Inf
)
# ============================================================
# GRAFICO DELLE TRAIETTORIE
# ============================================================

sample_paths_all <- bind_rows(
  simulation_COR$sample_paths,
  simulation_JUV$sample_paths,
  simulation_RHO$sample_paths
)

mean_temperature_all <- bind_rows(
  simulation_COR$mean_temperature,
  simulation_JUV$mean_temperature,
  simulation_RHO$mean_temperature
)

# ============================================================
# GRAFICO COLORATO DELLE TRAIETTORIE MONTE CARLO
# ============================================================

station_colors <- c(
  "COR" = "#2A9D8F",  # verde acqua
  "JUV" = "#E76F51",  # corallo
  "RHO" = "#457B9D"   # blu
)

temperature_simulation_plot <- ggplot() +
  
  # Campione di traiettorie simulate
  geom_line(
    data = sample_paths_all,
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
  
  # Temperatura media delle 10.000 simulazioni
  geom_line(
    data = mean_temperature_all,
    aes(
      x = date,
      y = temp_mc_mean,
      color = station_code
    ),
    linewidth = 1.20
  ) +
  
  # Componente stagionale deterministica
  geom_line(
    data = mean_temperature_all,
    aes(
      x = date,
      y = temp_seasonal
    ),
    color = "#E9C46A",
    linewidth = 0.95,
    linetype = "22"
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
      "Monte Carlo temperature simulation",
    subtitle =
      "50 paths shown out of 10,000 simulated paths per station — December 2025 / February 2026",
    caption =
      "Thick line: simulated mean temperature | Gold dashed line: seasonal component",
    x = NULL,
    y = "Daily mean temperature (°C)"
  ) +
  
  theme_minimal(
    base_size = 12
  ) +
  
  theme(
    plot.title = element_text(
      face = "bold",
      size = 17
    ),
    
    plot.subtitle = element_text(
      size = 11
    ),
    
    strip.text = element_text(
      face = "bold",
      size = 12
    ),
    
    panel.grid.minor = element_blank(),
    
    legend.position = "top",
    
    legend.title = element_text(
      face = "bold"
    ),
    
    plot.caption = element_text(
      hjust = 0,
      face = "italic"
    ),
    
    panel.spacing = grid::unit(
      1,
      "lines"
    )
  )

temperature_simulation_plot
# ============================================================
# DISTRIBUZIONE DEL WDD AGGREGATO
# ============================================================

wdd_distribution_plot <- ggplot(
  wdd_mc,
  aes(
    x = WDD_agg
  )
) +
  geom_histogram(
    aes(
      y = after_stat(density)
    ),
    bins = 45
  ) +
  geom_density(
    linewidth = 0.9
  ) +
  geom_vline(
    xintercept = K,
    linetype = "dashed",
    linewidth = 0.8
  ) +
  labs(
    title =
      "Distribuzione Monte Carlo del WDD aggregato",
    subtitle =
      "Linea tratteggiata: strike storico",
    x = "WDD aggregato",
    y = "Densità"
  ) +
  theme_minimal(
    base_size = 11
  )

wdd_distribution_plot
# ============================================================
# SALVATAGGIO
# ============================================================

saveRDS(
  wdd_mc,
  "data/processed/wdd_mc_thesis_replication.rds"
)

saveRDS(
  mean_temperature_all,
  "data/processed/temperature_mc_mean_thesis_replication.rds"
)

write.csv(
  simulation_timing_audit,
  "data/processed/simulation_timing_audit.csv",
  row.names = FALSE
)

write.csv(
  montecarlo_summary,
  "data/processed/montecarlo_summary_thesis_replication.csv",
  row.names = FALSE
)

write.csv(
  montecarlo_replication_audit,
  "data/processed/montecarlo_replication_audit.csv",
  row.names = FALSE
)

ggsave(
  filename =
    "data/processed/temperature_simulation_thesis_replication.png",
  plot =
    temperature_simulation_plot,
  width = 9,
  height = 8,
  dpi = 300
)

ggsave(
  filename =
    "data/processed/wdd_distribution_thesis_replication.png",
  plot =
    wdd_distribution_plot,
  width = 9,
  height = 6,
  dpi = 300
)

ggsave(
  filename =
    "data/processed/temperature_simulation_thesis_replication_color.png",
  plot =
    temperature_simulation_plot,
  width = 10,
  height = 9,
  dpi = 300
)

message(
  "Monte Carlo della tesi completato correttamente."
)

print(
  simulation_timing_audit,
  width = Inf
)

print(
  montecarlo_summary,
  width = Inf
)

print(
  montecarlo_replication_audit,
  width = Inf
)