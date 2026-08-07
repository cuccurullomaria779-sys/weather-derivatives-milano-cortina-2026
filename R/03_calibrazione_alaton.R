# ============================================================
# 03 - CALIBRAZIONE DEL MODELLO DI ALATON
# Parte 1: componente stagionale
# ============================================================

library(dplyr)
library(purrr)
library(tibble)
library(ggplot2)

weather_model <- readRDS(
  "data/processed/weather_model_ready.rds"
)

weather_model <- weather_model %>%
  mutate(
    date = as.Date(date)
  ) %>%
  arrange(
    station_code,
    date
  )
# ============================================================
# INDICE TEMPORALE E FREQUENZA ANNUALE
# ============================================================

weather_model <- weather_model %>%
  group_by(station_code) %>%
  mutate(
    t = as.integer(date - min(date)) + 1,
    omega = 2 * pi / 365
  ) %>%
  ungroup()

weather_model %>%
  group_by(station_code) %>%
  summarise(
    first_t = min(t),
    last_t = max(t),
    observations = n(),
    distinct_t = n_distinct(t),
    .groups = "drop"
  )

# ============================================================
# FUNZIONE DI STIMA DELLA COMPONENTE STAGIONALE
# ============================================================

fit_seasonal_model <- function(data_station) {
  
  seasonal_model <- lm(
    temp_mean_model ~
      t +
      sin(omega * t) +
      cos(omega * t),
    data = data_station
  )
  
  coefficients_model <- coef(seasonal_model)
  
  a1 <- unname(coefficients_model["(Intercept)"])
  a2 <- unname(coefficients_model["t"])
  a3 <- unname(coefficients_model["sin(omega * t)"])
  a4 <- unname(coefficients_model["cos(omega * t)"])
  
  # Trasformazione dalla forma seno-coseno alla forma
  # A + B*t + C*sin(omega*t + phi)
  
  A <- a1
  B <- a2
  C <- sqrt(a3^2 + a4^2)
  phi <- atan2(a4, a3)
  
  fitted_temperature <- predict(
    seasonal_model,
    newdata = data_station
  )
  
  residuals_temperature <-
    data_station$temp_mean_model -
    fitted_temperature
  
  list(
    model = seasonal_model,
    
    parameters = tibble(
      A = A,
      B = B,
      C = C,
      phi = phi,
      omega = 2 * pi / 365,
      r_squared = summary(seasonal_model)$r.squared,
      adjusted_r_squared =
        summary(seasonal_model)$adj.r.squared,
      residual_sd = sigma(seasonal_model)
    ),
    
    fitted_data = data_station %>%
      mutate(
        temp_seasonal = fitted_temperature,
        seasonal_residual = residuals_temperature
      )
  )
}

# ============================================================
# STIMA PER RHO, CORSICO E JUVARA
# ============================================================

station_datasets <- weather_model %>%
  group_split(station_code)

station_codes <- weather_model %>%
  distinct(station_code) %>%
  arrange(station_code) %>%
  pull(station_code)

seasonal_results <- station_datasets %>%
  map(fit_seasonal_model)

names(seasonal_results) <- station_codes

names(seasonal_results)

# ============================================================
# PARAMETRI DELLA COMPONENTE STAGIONALE
# ============================================================

seasonal_parameters <- imap_dfr(
  seasonal_results,
  function(result, station) {
    
    result$parameters %>%
      mutate(
        station_code = station,
        .before = 1
      )
  }
)

print(
  seasonal_parameters,
  width = Inf
)

# ============================================================
# DATASET COMPLETO CON FITTED E RESIDUI
# ============================================================

weather_alaton <- map_dfr(
  seasonal_results,
  "fitted_data"
) %>%
  arrange(
    station_code,
    date
  )

glimpse(weather_alaton)

# ============================================================
# CONTROLLO DELLA PARAMETRIZZAZIONE
# ============================================================

seasonal_check <- weather_alaton %>%
  left_join(
    seasonal_parameters %>%
      select(
        station_code,
        A,
        B,
        C,
        phi
      ),
    by = "station_code"
  ) %>%
  mutate(
    temp_seasonal_formula =
      A +
      B * t +
      C * sin(
        omega * t + phi
      ),
    
    transformation_error =
      temp_seasonal_formula -
      temp_seasonal
  ) %>%
  group_by(station_code) %>%
  summarise(
    max_absolute_error =
      max(
        abs(transformation_error),
        na.rm = TRUE
      ),
    .groups = "drop"
  )

print(seasonal_check)

# ============================================================
# GRAFICO OSSERVATO VS COMPONENTE STAGIONALE
# ============================================================

seasonal_plot <- ggplot(
  weather_alaton,
  aes(x = date)
) +
  geom_line(
    aes(
      y = temp_mean_model,
      group = station_code
    ),
    linewidth = 0.25,
    alpha = 0.35
  ) +
  geom_line(
    aes(
      y = temp_seasonal,
      group = station_code
    ),
    linewidth = 0.8
  ) +
  facet_wrap(
    ~ station_code,
    ncol = 1,
    scales = "free_y"
  ) +
  labs(
    title =
      "Temperature giornaliere e componente stagionale stimata",
    subtitle =
      "Modello di Alaton — stazioni dell’area milanese",
    x = NULL,
    y = "Temperatura media giornaliera (°C)"
  ) +
  theme_minimal(base_size = 11)

seasonal_plot

# ============================================================
# SINTESI DEI RESIDUI STAGIONALI
# ============================================================

residual_summary <- weather_alaton %>%
  group_by(station_code) %>%
  summarise(
    mean_residual =
      mean(seasonal_residual),
    
    sd_residual =
      sd(seasonal_residual),
    
    min_residual =
      min(seasonal_residual),
    
    max_residual =
      max(seasonal_residual),
    
    residual_autocorrelation_lag1 =
      cor(
        seasonal_residual[-1],
        seasonal_residual[-n()]
      ),
    
    .groups = "drop"
  )

print(
  residual_summary,
  width = Inf
)

# ============================================================
# SALVATAGGIO DEI RISULTATI
# ============================================================

saveRDS(
  seasonal_results,
  "data/processed/seasonal_models.rds"
)

saveRDS(
  weather_alaton,
  "data/processed/weather_alaton_seasonal.rds"
)

write.csv(
  seasonal_parameters,
  "data/processed/seasonal_parameters.csv",
  row.names = FALSE
)

write.csv(
  residual_summary,
  "data/processed/seasonal_residual_summary.csv",
  row.names = FALSE
)

ggsave(
  filename =
    "data/processed/seasonal_component.png",
  plot = seasonal_plot,
  width = 10,
  height = 9,
  dpi = 300
)

message(
  "Componente stagionale del modello di Alaton stimata correttamente."
)

print(seasonal_parameters, width = Inf)
print(seasonal_check)
print(residual_summary, width = Inf)

# ============================================================
# AUDIT - CONFRONTO CON LA CALIBRAZIONE DEL CAPITOLO 4
# ============================================================

chapter4_parameters <- tibble::tribble(
  ~station_code, ~A_ch4,   ~B_ch4,    ~C_ch4,    ~phi_ch4,
  "RHO",         14.90102, 0.000153,  10.92118,  -0.68943,
  "COR",         14.31865, 0.000121,  10.82893,  -0.67746,
  "JUV",         15.61407, 0.000249,  10.36778,  -0.83243
)
# ============================================================
# FUNZIONE DI REPLICA DEL PROCEDIMENTO ORIGINARIO
# ============================================================

fit_thesis_replication <- function(data_station) {
  
  data_replication <- data_station %>%
    filter(!is.na(temp_mean_c)) %>%
    arrange(date) %>%
    mutate(
      t_replication = row_number(),
      omega_replication = 2 * pi / 365
    )
  
  replication_model <- lm(
    temp_mean_c ~
      t_replication +
      sin(omega_replication * t_replication) +
      cos(omega_replication * t_replication),
    data = data_replication
  )
  
  coefficients_replication <- coef(replication_model)
  
  a1 <- unname(coefficients_replication[[1]])
  a2 <- unname(coefficients_replication[[2]])
  a3 <- unname(coefficients_replication[[3]])
  a4 <- unname(coefficients_replication[[4]])
  
  tibble(
    observations_replication = nrow(data_replication),
    A_replication = a1,
    B_replication = a2,
    C_replication = sqrt(a3^2 + a4^2),
    phi_replication = atan2(a4, a3),
    r_squared_replication =
      summary(replication_model)$r.squared
  )
}

# ============================================================
# PARAMETRI DELLA REPLICA
# ============================================================

thesis_replication_parameters <- weather_model %>%
  group_by(station_code) %>%
  group_modify(
    ~ fit_thesis_replication(.x)
  ) %>%
  ungroup()

print(
  thesis_replication_parameters,
  width = Inf
)

# ============================================================
# CONFRONTO COMPLETO
# ============================================================

calendar_corrected_parameters <- seasonal_parameters %>%
  transmute(
    station_code,
    A_calendar = A,
    B_calendar = B,
    C_calendar = C,
    phi_calendar = phi,
    r_squared_calendar = r_squared
  )

seasonal_parameter_audit <- chapter4_parameters %>%
  left_join(
    thesis_replication_parameters,
    by = "station_code"
  ) %>%
  left_join(
    calendar_corrected_parameters,
    by = "station_code"
  ) %>%
  mutate(
    difference_A_replication =
      A_replication - A_ch4,
    
    difference_B_replication =
      B_replication - B_ch4,
    
    difference_C_replication =
      C_replication - C_ch4,
    
    difference_phi_replication =
      phi_replication - phi_ch4,
    
    difference_A_calendar =
      A_calendar - A_ch4,
    
    difference_B_calendar =
      B_calendar - B_ch4,
    
    difference_C_calendar =
      C_calendar - C_ch4,
    
    difference_phi_calendar =
      phi_calendar - phi_ch4
  )

print(
  seasonal_parameter_audit,
  width = Inf
)

# ============================================================
# SALVATAGGIO DELLE DUE VERSIONI
# ============================================================

saveRDS(
  weather_alaton,
  "data/processed/weather_alaton_calendar_corrected.rds"
)

write.csv(
  calendar_corrected_parameters,
  "data/processed/seasonal_parameters_calendar_corrected.csv",
  row.names = FALSE
)

write.csv(
  thesis_replication_parameters,
  "data/processed/seasonal_parameters_thesis_replication.csv",
  row.names = FALSE
)

write.csv(
  seasonal_parameter_audit,
  "data/processed/seasonal_parameter_audit.csv",
  row.names = FALSE
)

message(
  "Audit completato: replica della tesi e versione corretta salvate separatamente."
)

# ============================================================
# DATASET UFFICIALE DI REPLICA DEL CAPITOLO 4
# ============================================================

replication_parameters <- read.csv(
  "data/processed/seasonal_parameters_thesis_replication.csv"
)

weather_replication <- weather_model %>%
  filter(
    !is.na(temp_mean_c)
  ) %>%
  group_by(station_code) %>%
  arrange(
    date,
    .by_group = TRUE
  ) %>%
  mutate(
    # Replica dell'indice utilizzato negli script originari:
    # una unità per ogni osservazione disponibile
    t_replication = row_number(),
    omega_replication = 2 * pi / 365
  ) %>%
  ungroup() %>%
  left_join(
    replication_parameters %>%
      select(
        station_code,
        A_replication,
        B_replication,
        C_replication,
        phi_replication
      ),
    by = "station_code"
  ) %>%
  mutate(
    temp_seasonal_replication =
      A_replication +
      B_replication * t_replication +
      C_replication *
      sin(
        omega_replication * t_replication +
          phi_replication
      ),
    
    residual_replication =
      temp_mean_c -
      temp_seasonal_replication
  ) %>%
  arrange(
    station_code,
    date
  )

glimpse(weather_replication)
replication_seasonal_check <- weather_replication %>%
  group_by(station_code) %>%
  summarise(
    observations = n(),
    
    mean_residual =
      mean(residual_replication),
    
    sd_residual =
      sd(residual_replication),
    
    residual_autocorrelation_lag1 =
      cor(
        residual_replication[-1],
        residual_replication[-n()]
      ),
    
    .groups = "drop"
  )

print(
  replication_seasonal_check,
  width = Inf
)
# ============================================================
# FUNZIONE DI STIMA DEL PARAMETRO DI MEAN REVERSION
# ============================================================

estimate_mean_reversion <- function(data_station) {
  
  data_station <- data_station %>%
    arrange(date) %>%
    mutate(
      # Lag dell'indice temporale
      lag_t =
        lag(t_replication),
      
      # Varianza cumulata della temperatura
      cumulative_variance =
        purrr::map_dbl(
          seq_len(n()),
          function(i) {
            stats::var(
              temp_mean_c[seq_len(i)]
            )
          }
        ),
      
      lag_cumulative_variance =
        lag(cumulative_variance),
      
      # Lag della temperatura osservata e stagionale
      lag_temp =
        lag(temp_mean_c),
      
      lag_temp_seasonal =
        lag(temp_seasonal_replication),
      
      # Variabile strumentale utilizzata nella tesi
      lag_Y =
        (
          lag_temp_seasonal -
            lag_temp
        ) /
        lag_cumulative_variance
    )
  
  estimation_data <- data_station %>%
    slice(
      -(1:2)
    ) %>%
    filter(
      is.finite(lag_Y),
      !is.na(temp_mean_c),
      !is.na(temp_seasonal_replication),
      !is.na(lag_temp),
      !is.na(lag_temp_seasonal)
    )
  
  # ----------------------------------------------------------
  # STIMATORE MARTINGALA
  # ----------------------------------------------------------
  
  numerator_martingale <- sum(
    estimation_data$lag_Y *
      (
        estimation_data$temp_mean_c -
          estimation_data$temp_seasonal_replication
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
    stop(
      "Rapporto non valido nello stimatore martingala."
    )
  }
  
  a_martingale <-
    -log(martingale_ratio)
  
  # ----------------------------------------------------------
  # STIMATORE SCORE
  # ----------------------------------------------------------
  
  B_station <-
    first(
      estimation_data$B_replication
    )
  
  C_station <-
    first(
      estimation_data$C_replication
    )
  
  phi_station <-
    first(
      estimation_data$phi_replication
    )
  
  omega_station <-
    first(
      estimation_data$omega_replication
    )
  
  numerator_score <- sum(
    estimation_data$lag_Y *
      (
        estimation_data$temp_mean_c -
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
    
    difference_absolute =
      a_score -
      a_martingale,
    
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
# ============================================================
# STIMA DELLA MEAN REVERSION PER LE TRE STAZIONI
# ============================================================

mean_reversion_results <- weather_replication %>%
  group_split(station_code) %>%
  map_dfr(
    function(data_station) {
      
      station <-
        first(
          data_station$station_code
        )
      
      estimate_mean_reversion(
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
  mean_reversion_results,
  width = Inf
)
# ============================================================
# CONTROLLI SUI PARAMETRI STIMATI
# ============================================================

stopifnot(
  all(
    is.finite(
      mean_reversion_results$a_martingale
    )
  ),
  
  all(
    is.finite(
      mean_reversion_results$a_score
    )
  ),
  
  all(
    mean_reversion_results$a_martingale > 0
  ),
  
  all(
    mean_reversion_results$a_score > 0
  )
)

message(
  "Parametri di mean reversion stimati correttamente."
)
# ============================================================
# SALVATAGGIO DELLA MEAN REVERSION
# ============================================================

saveRDS(
  weather_replication,
  "data/processed/weather_alaton_thesis_replication.rds"
)

write.csv(
  replication_seasonal_check,
  "data/processed/replication_seasonal_check.csv",
  row.names = FALSE
)

write.csv(
  mean_reversion_results,
  "data/processed/mean_reversion_thesis_replication.csv",
  row.names = FALSE
)

message(
  paste(
    "Replica della componente stagionale e",
    "mean reversion salvate correttamente."
  )
)
print(
  mean_reversion_results,
  width = Inf
)

# ============================================================
# STIMA DELLA VOLATILITÀ MENSILE
# ============================================================

estimate_monthly_volatility <- function(
    data_station,
    a_martingale
) {
  
  sigma_base <- data_station %>%
    arrange(date) %>%
    mutate(
      month = as.integer(
        format(date, "%m")
      ),
      
      # Processo destagionalizzato
      X = residual_replication,
      
      # I lag vengono calcolati sulla serie cronologica completa,
      # prima del raggruppamento mensile, come negli script
      # ufficiali del Capitolo 4
      X_lag = lag(X),
      dX = X - X_lag,
      
      temp_lag =
        lag(temp_mean_c),
      
      temp_seasonal_lag =
        lag(temp_seasonal_replication)
    )
  
  # ----------------------------------------------------------
  # STIMA 1: QUADRATIC VARIATION
  # ----------------------------------------------------------
  
  sigma_estimation_1 <- sigma_base %>%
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
  
  # ----------------------------------------------------------
  # STIMA 2: RESIDUI DEL MODELLO DISCRETO
  # ----------------------------------------------------------
  
  sigma_estimation_2 <- sigma_base %>%
    filter(
      !is.na(temp_lag),
      !is.na(temp_seasonal_lag)
    ) %>%
    mutate(
      predicted_adjusted =
        a_martingale *
        temp_seasonal_lag +
        (1 - a_martingale) *
        temp_lag,
      
      observed_adjusted =
        temp_mean_c -
        (
          temp_seasonal_replication -
            temp_seasonal_lag
        ),
      
      innovation_residual =
        observed_adjusted -
        predicted_adjusted
    ) %>%
    group_by(month) %>%
    summarise(
      observations_estimation_2 = n(),
      
      sigma_estimation_2 =
        sqrt(
          mean(
            innovation_residual^2,
            na.rm = TRUE
          )
        ),
      
      .groups = "drop"
    )
  
  # ----------------------------------------------------------
  # PARAMETRO MENSILE FINALE
  # ----------------------------------------------------------
  
  sigma_estimation_1 %>%
    left_join(
      sigma_estimation_2,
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
    select(
      month,
      month_name,
      observations_estimation_1,
      observations_estimation_2,
      sigma_estimation_1,
      sigma_estimation_2,
      sigma_mean
    ) %>%
    arrange(month)
}

# ============================================================
# VOLATILITÀ DI RHO, CORSICO E JUVARA
# ============================================================

monthly_volatility_results <- weather_replication %>%
  group_split(station_code) %>%
  map_dfr(
    function(data_station) {
      
      station <-
        first(
          data_station$station_code
        )
      
      station_a <-
        mean_reversion_results %>%
        filter(
          station_code == station
        ) %>%
        pull(
          a_martingale
        )
      
      estimate_monthly_volatility(
        data_station = data_station,
        a_martingale = station_a
      ) %>%
        mutate(
          station_code = station,
          a_used = station_a,
          .before = 1
        )
    }
  ) %>%
  arrange(
    station_code,
    month
  )

print(
  monthly_volatility_results,
  n = Inf,
  width = Inf
)

# ============================================================
# CONTROLLI SULLA VOLATILITÀ
# ============================================================

stopifnot(
  nrow(monthly_volatility_results) == 36,
  
  all(
    is.finite(
      monthly_volatility_results$sigma_estimation_1
    )
  ),
  
  all(
    is.finite(
      monthly_volatility_results$sigma_estimation_2
    )
  ),
  
  all(
    is.finite(
      monthly_volatility_results$sigma_mean
    )
  ),
  
  all(
    monthly_volatility_results$sigma_mean > 0
  )
)

message(
  "Volatilità mensili stimate correttamente."
)

# ============================================================
# VOLATILITÀ DELLA FINESTRA CONTRATTUALE
# ============================================================

winter_volatility <- monthly_volatility_results %>%
  filter(
    month %in% c(12, 1, 2)
  ) %>%
  mutate(
    contract_order = case_when(
      month == 12 ~ 1L,
      month == 1  ~ 2L,
      month == 2  ~ 3L
    )
  ) %>%
  arrange(
    station_code,
    contract_order
  ) %>%
  select(
    station_code,
    month,
    month_name,
    a_used,
    sigma_estimation_1,
    sigma_estimation_2,
    sigma_mean
  )

print(
  winter_volatility,
  n = Inf,
  width = Inf
)
# ============================================================
# GRAFICO DELLA VOLATILITÀ MENSILE
# ============================================================

monthly_volatility_plot <- ggplot(
  monthly_volatility_results,
  aes(
    x = month,
    y = sigma_mean,
    group = station_code
  )
) +
  geom_line(
    linewidth = 0.8
  ) +
  geom_point(
    size = 2
  ) +
  facet_wrap(
    ~ station_code,
    ncol = 1
  ) +
  scale_x_continuous(
    breaks = 1:12,
    labels = month.abb
  ) +
  labs(
    title =
      "Monthly temperature volatility",
    subtitle =
      "Average of quadratic-variation and residual-based estimators",
    x = NULL,
    y = expression(
      sigma[m]
    )
  ) +
  theme_minimal(
    base_size = 11
  )

monthly_volatility_plot

# ============================================================
# SALVATAGGIO DELLA VOLATILITÀ
# ============================================================

saveRDS(
  monthly_volatility_results,
  "data/processed/monthly_volatility_thesis_replication.rds"
)

write.csv(
  monthly_volatility_results,
  "data/processed/monthly_volatility_thesis_replication.csv",
  row.names = FALSE
)

write.csv(
  winter_volatility,
  "data/processed/winter_volatility_thesis_replication.csv",
  row.names = FALSE
)

ggsave(
  filename =
    "data/processed/monthly_volatility.png",
  plot =
    monthly_volatility_plot,
  width = 9,
  height = 8,
  dpi = 300
)

message(
  paste(
    "Calibrazione Alaton completata:",
    "stagionalità, mean reversion e volatilità mensile."
  )
)


