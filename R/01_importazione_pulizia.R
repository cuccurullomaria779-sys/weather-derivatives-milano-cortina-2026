# ============================================================
# 01 - IMPORTAZIONE DEL DATASET METEOROLOGICO
# ============================================================

library(readxl)
library(dplyr)

# File Excel unificato
file_path <- "data/raw/Weather_Data_Milano_Case_Study.xlsx"

# Dati giornalieri delle temperature
weather_daily <- read_excel(
  path = file_path,
  sheet = "Temperature_Daily",
  na = "NA",
  col_types = c(
    "text",     # station_code
    "text",     # station_name
    "date",     # date
    "numeric",  # temp_mean_c
    "numeric",  # temp_min_c
    "numeric"   # temp_max_c
  )
)

# Anagrafica delle stazioni
stations <- read_excel(
  path = file_path,
  sheet = "Stations",
  col_types = c("text", "text", "text", "text")
)

glimpse(weather_daily)

# Numero di osservazioni per stazione
weather_daily %>%
  count(station_code)

# Periodo disponibile per ogni stazione
weather_daily %>%
  group_by(station_code) %>%
  summarise(
    first_date = min(date, na.rm = TRUE),
    last_date = max(date, na.rm = TRUE),
    observations = n(),
    .groups = "drop"
  )

# Valori mancanti nelle temperature
weather_daily %>%
  group_by(station_code) %>%
  summarise(
    missing_mean = sum(is.na(temp_mean_c)),
    missing_min = sum(is.na(temp_min_c)),
    missing_max = sum(is.na(temp_max_c)),
    .groups = "drop"
  )

# Duplicati stazione-data
duplicates <- weather_daily %>%
  count(station_code, date) %>%
  filter(n > 1)

duplicates

weather_daily <- weather_daily %>%
  arrange(station_code, date)

# ============================================================
# STANDARDIZZAZIONE DEL DATASET
# ============================================================

weather_daily <- weather_daily %>%
  mutate(
    # Converto data-ora in semplice data
    date = as.Date(date),
    
    # Uniformo eventuali spazi o differenze nei codici
    station_code = trimws(toupper(station_code)),
    station_name = trimws(station_name)
  ) %>%
  arrange(station_code, date)

glimpse(weather_daily)

# ============================================================
# CONTROLLO QUALITÀ DEI DATI
# ============================================================

data_quality <- weather_daily %>%
  group_by(station_code, station_name) %>%
  summarise(
    first_date = min(date, na.rm = TRUE),
    last_date = max(date, na.rm = TRUE),
    
    observations = n(),
    
    # Numero teorico di giorni compresi nell'intervallo
    expected_days = as.integer(
      max(date, na.rm = TRUE) - min(date, na.rm = TRUE)
    ) + 1,
    
    # Eventuali giornate completamente assenti dal dataset
    missing_dates = expected_days - n_distinct(date),
    
    # Valori mancanti nelle temperature
    missing_mean = sum(is.na(temp_mean_c)),
    missing_min = sum(is.na(temp_min_c)),
    missing_max = sum(is.na(temp_max_c)),
    
    # Eventuali duplicati sulla data
    duplicate_dates = observations - n_distinct(date),
    
    .groups = "drop"
  )

print(data_quality)

# ============================================================
# OSSERVAZIONI CON TEMPERATURA MANCANTE
# ============================================================

missing_observations <- weather_daily %>%
  filter(
    is.na(temp_mean_c) |
      is.na(temp_min_c) |
      is.na(temp_max_c)
  ) %>%
  arrange(station_code, date)

print(missing_observations, n = Inf)

missing_by_year <- missing_observations %>%
  mutate(year = format(date, "%Y")) %>%
  count(station_code, year, name = "missing_observations")

print(missing_by_year, n = Inf)

# ============================================================
# CONTROLLI DI COERENZA
# ============================================================

stopifnot(
  nrow(weather_daily) == 11739,
  n_distinct(weather_daily$station_code) == 3,
  nrow(duplicates) == 0
)

message("Importazione e controlli preliminari completati correttamente.")

# ============================================================
# SALVATAGGIO DEI DATI PULITI
# ============================================================

dir.create(
  "data/processed",
  recursive = TRUE,
  showWarnings = FALSE
)

saveRDS(
  weather_daily,
  "data/processed/weather_daily_clean.rds"
)

saveRDS(
  stations,
  "data/processed/stations.rds"
)

write.csv(
  data_quality,
  "data/processed/data_quality.csv",
  row.names = FALSE
)

message("Dataset pulito salvato correttamente.")

