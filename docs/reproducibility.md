# Reproducibility

## Option A -- full pipeline

Acquire the two raw workbooks described in `data/raw/README.md`, then run:

```r
source("install_packages.R")
source("run_all.R")
```

This executes scripts `01` through `08`.

## Option B -- public processed-data pipeline

The repository publishes the cleaned historical input and intermediate model objects needed to rebuild the modelling
and pricing stages without redistributing raw weather files:

```r
source("install_packages.R")
source("run_from_processed.R")
```

This executes scripts `02` through `07`.

## Reference checks

After a run, execute:

```r
source("tests/reference_checks.R")
```

The checks use tolerances because Monte Carlo output can vary slightly across runs and software environments.
