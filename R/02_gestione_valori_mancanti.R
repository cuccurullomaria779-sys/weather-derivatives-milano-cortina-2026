# ============================================================
# 02 - GESTIONE DEI VALORI MANCANTI
# ============================================================

library(dplyr)
library(tidyr)

# Importo il dataset prodotto dallo script 01
weather_daily <- readRDS(
  "data/processed/weather_daily_clean.rds"
)

weather_daily <- weather_daily %>%
  mutate(date = as.Date(date)) %>%
  arrange(station_code, date)

# ============================================================
# IDENTIFICAZIONE DELLE SEQUENZE DI DATI MANCANTI
# ============================================================

missing_runs <- weather_daily %>%
  group_by(station_code) %>%
  arrange(date, .by_group = TRUE) %>%
  mutate(
    is_missing = is.na(temp_mean_c),
    
    new_missing_run =
      is_missing &
      (
        !lag(is_missing, default = FALSE) |
          date != lag(date) + 1
      ),
    
    missing_run_id = cumsum(new_missing_run)
  ) %>%
  filter(is_missing) %>%
  group_by(station_code, missing_run_id) %>%
  summarise(
    start_date = min(date),
    end_date = max(date),
    missing_days = n(),
    .groups = "drop"
  ) %>%
  arrange(station_code, start_date)

print(missing_runs, n = Inf)

# ============================================================
# DATASET GIORNALIERO IN FORMATO WIDE
# ============================================================

temperature_wide <- weather_daily %>%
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
    month = factor(
      format(date, "%m"),
      levels = sprintf("%02d", 1:12)
    )
  ) %>%
  arrange(date)

glimpse(temperature_wide)

# ============================================================
# FUNZIONE DI IMPUTAZIONE SPAZIALE
# ============================================================

impute_station <- function(data, target, predictor_1, predictor_2) {
  
  formula_both <- as.formula(
    paste(
      target,
      "~",
      predictor_1,
      "+",
      predictor_2,
      "+ month"
    )
  )
  
  formula_predictor_1 <- as.formula(
    paste(
      target,
      "~",
      predictor_1,
      "+ month"
    )
  )
  
  formula_predictor_2 <- as.formula(
    paste(
      target,
      "~",
      predictor_2,
      "+ month"
    )
  )
  
  # Modello principale: utilizza entrambe le stazioni
  fit_both <- lm(
    formula_both,
    data = data,
    na.action = na.exclude
  )
  
  # Modelli alternativi: una sola stazione
  fit_predictor_1 <- lm(
    formula_predictor_1,
    data = data,
    na.action = na.exclude
  )
  
  fit_predictor_2 <- lm(
    formula_predictor_2,
    data = data,
    na.action = na.exclude
  )
  
  prediction_both <- predict(
    fit_both,
    newdata = data
  )
  
  prediction_1 <- predict(
    fit_predictor_1,
    newdata = data
  )
  
  prediction_2 <- predict(
    fit_predictor_2,
    newdata = data
  )
  
  observed_temperature <- data[[target]]
  
  model_temperature <- coalesce(
    observed_temperature,
    prediction_both,
    prediction_1,
    prediction_2
  )
  
  tibble(
    date = data$date,
    
    station_code = target,
    
    temp_mean_model = model_temperature,
    
    imputed_flag =
      is.na(observed_temperature) &
      !is.na(model_temperature),
    
    imputation_method = case_when(
      !is.na(observed_temperature) ~ "observed",
      
      is.na(observed_temperature) &
        !is.na(prediction_both) ~
        paste0(
          "regression_",
          predictor_1,
          "_",
          predictor_2
        ),
      
      is.na(observed_temperature) &
        is.na(prediction_both) &
        !is.na(prediction_1) ~
        paste0(
          "regression_",
          predictor_1
        ),
      
      is.na(observed_temperature) &
        is.na(prediction_both) &
        is.na(prediction_1) &
        !is.na(prediction_2) ~
        paste0(
          "regression_",
          predictor_2
        ),
      
      TRUE ~ "not_imputed"
    )
  )
}

# ============================================================
# IMPUTAZIONE DI RHO, CORSICO E JUVARA
# ============================================================

rho_model <- impute_station(
  data = temperature_wide,
  target = "RHO",
  predictor_1 = "COR",
  predictor_2 = "JUV"
)

corsico_model <- impute_station(
  data = temperature_wide,
  target = "COR",
  predictor_1 = "RHO",
  predictor_2 = "JUV"
)

juvara_model <- impute_station(
  data = temperature_wide,
  target = "JUV",
  predictor_1 = "RHO",
  predictor_2 = "COR"
)

temperature_model <- bind_rows(
  rho_model,
  corsico_model,
  juvara_model
)

# ============================================================
# DATASET DEFINITIVO PER LA MODELLAZIONE
# ============================================================

weather_model <- weather_daily %>%
  left_join(
    temperature_model,
    by = c(
      "station_code",
      "date"
    )
  ) %>%
  arrange(
    station_code,
    date
  )

glimpse(weather_model)
# ============================================================
# CONTROLLO DELLE IMPUTAZIONI
# ============================================================

imputation_summary <- weather_model %>%
  group_by(station_code) %>%
  summarise(
    observations = n(),
    
    original_missing =
      sum(is.na(temp_mean_c)),
    
    imputed_values =
      sum(imputed_flag),
    
    remaining_missing =
      sum(is.na(temp_mean_model)),
    
    .groups = "drop"
  )

print(imputation_summary)

stopifnot(
  sum(is.na(weather_model$temp_mean_model)) == 0
)

message(
  "Imputazione completata: nessuna temperatura media mancante."
)
saveRDS(
  weather_model,
  "data/processed/weather_model_ready.rds"
)

write.csv(
  imputation_summary,
  "data/processed/imputation_summary.csv",
  row.names = FALSE
)

message(
  "Dataset pronto per la calibrazione del modello di Alaton."
)
  # ============================================================
  # VALIDAZIONE INCROCIATA DEL METODO DI IMPUTAZIONE
  # ============================================================
  
  validate_imputation <- function(
    data,
    target,
    predictor_1,
    predictor_2,
    k = 5,
    seed = 2026
  ) {
    
    validation_data <- data %>%
      filter(
        !is.na(.data[[target]]),
        !is.na(.data[[predictor_1]]),
        !is.na(.data[[predictor_2]])
      )
    
    set.seed(seed)
    
    validation_data <- validation_data %>%
      mutate(
        fold = sample(
          rep(1:k, length.out = n())
        )
      )
    
    predictions <- lapply(
      1:k,
      function(current_fold) {
        
        training_data <- validation_data %>%
          filter(fold != current_fold)
        
        test_data <- validation_data %>%
          filter(fold == current_fold)
        
        formula_geographic <- as.formula(
          paste(
            target,
            "~",
            predictor_1,
            "+",
            predictor_2,
            "+ month"
          )
        )
        
        formula_baseline <- as.formula(
          paste(
            target,
            "~ month"
          )
        )
        
        geographic_model <- lm(
          formula_geographic,
          data = training_data
        )
        
        baseline_model <- lm(
          formula_baseline,
          data = training_data
        )
        
        test_data %>%
          transmute(
            actual = .data[[target]],
            
            predicted_geographic = predict(
              geographic_model,
              newdata = test_data
            ),
            
            predicted_baseline = predict(
              baseline_model,
              newdata = test_data
            )
          )
      }
    ) %>%
      bind_rows()
    
    rmse_geographic <- sqrt(
      mean(
        (
          predictions$actual -
            predictions$predicted_geographic
        )^2
      )
    )
    
    rmse_baseline <- sqrt(
      mean(
        (
          predictions$actual -
            predictions$predicted_baseline
        )^2
      )
    )
    
    tibble(
      station_code = target,
      
      observations_validation =
        nrow(predictions),
      
      rmse_geographic =
        rmse_geographic,
      
      rmse_month_baseline =
        rmse_baseline,
      
      improvement_pct =
        100 *
        (
          rmse_baseline -
            rmse_geographic
        ) /
        rmse_baseline,
      
      mae_geographic =
        mean(
          abs(
            predictions$actual -
              predictions$predicted_geographic
          )
        ),
      
      bias_geographic =
        mean(
          predictions$predicted_geographic -
            predictions$actual
        ),
      
      r_squared =
        cor(
          predictions$actual,
          predictions$predicted_geographic
        )^2
    )
  }
  
  # ============================================================
  # VALIDAZIONE PER LE TRE STAZIONI
  # ============================================================
  
  validation_results <- bind_rows(
    
    validate_imputation(
      data = temperature_wide,
      target = "RHO",
      predictor_1 = "COR",
      predictor_2 = "JUV"
    ),
    
    validate_imputation(
      data = temperature_wide,
      target = "COR",
      predictor_1 = "RHO",
      predictor_2 = "JUV"
    ),
    
    validate_imputation(
      data = temperature_wide,
      target = "JUV",
      predictor_1 = "RHO",
      predictor_2 = "COR"
    )
  )
  
  print(validation_results)
  
  write.csv(
    validation_results,
    "data/processed/imputation_validation.csv",
    row.names = FALSE
  )
  imputed_observations <- weather_model %>%
    filter(imputed_flag) %>%
    select(
      station_code,
      station_name,
      date,
      temp_mean_c,
      temp_mean_model,
      imputation_method
    ) %>%
    arrange(
      station_code,
      date
    )
  
  print(
    imputed_observations,
    n = Inf
  )
  
  weather_model %>%
    group_by(station_code) %>%
    summarise(
      min_observed =
        min(temp_mean_c, na.rm = TRUE),
      
      max_observed =
        max(temp_mean_c, na.rm = TRUE),
      
      min_imputed =
        min(
          temp_mean_model[imputed_flag],
          na.rm = TRUE
        ),
      
      max_imputed =
        max(
          temp_mean_model[imputed_flag],
          na.rm = TRUE
        ),
      
      .groups = "drop"
    )
