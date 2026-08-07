# Raw data

Raw meteorological files are **not redistributed in this public repository**.

The analysis expects the following local files:

1. `Weather_Data_Milano_Case_Study.xlsx`
   - historical daily temperatures used by `R/01_importazione_pulizia.R`;
   - sheets expected: `Temperature_Daily` and `Stations`.

2. `ARPA_validation_2025_2026.xlsx`
   - realised validation temperatures used by `R/08_validazione_out_of_sample.R`;
   - sheet expected: `Temperature_Actual`;
   - validation period: 11 Nov 2025 – 28 Feb 2026.

Temperature observations were obtained from the ARPA Lombardia regional meteorological monitoring system.
Users wishing to rerun the complete data-ingestion and validation pipeline should acquire the corresponding
source data directly from the provider and place the two workbooks in this directory.

The repository includes cleaned/processed model inputs and published outputs under `data/processed/`, so the
main modelling and pricing stages can be reproduced without redistributing raw third-party files by running:

```r
source("run_from_processed.R")
```
