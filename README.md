# Weather Derivatives for Milano–Cortina 2026

[![R](https://img.shields.io/badge/R-4.x-276DC3?logo=r&logoColor=white)](https://www.r-project.org/)
[![License: MIT](https://img.shields.io/badge/Code%20License-MIT-blue.svg)](LICENSE)

A reproducible actuarial and quantitative-finance case study on a multi-station temperature derivative,
combining **model replication**, **calendar-consistency audit**, **spatial dependence**, **Monte Carlo pricing**
and an **ex-post validation exercise** on the realised 2025–2026 winter.

> **Working paper:** [Calendar Consistency and Spatial Dependence in Weather Derivatives Pricing](paper/Calendar_Consistency_and_Spatial_Dependence_Weather_Derivatives_Milano_Cortina_2026.pdf)

![Ex-post validation](output/figures/wdd_expost_validation.png)

## Research question

How sensitive is the technical value of a multi-station temperature derivative to calendar-time construction
and spatial dependence, and how well does the preferred ex-ante distribution accommodate the subsequently
realised winter?

## Case-study contract

The contract is a stylised **Warm Degree Days (WDD)** hedge for indoor ice facilities in the Milano–Cortina
2026 economic context. It is not an official Olympic product.

| Parameter | Value |
|---|---:|
| Coverage period | 1 Dec 2025 -- 28 Feb 2026 |
| Base temperature | 6 °C |
| Strike | 92.18667 WDD |
| Notional | EUR 200 per WDD |
| Discount rate | 2% |
| Monte Carlo paths | 10,000 |

For station `i`:

```text
WDD_i = sum max(T_i,t - 6, 0)
```

The aggregate index is the arithmetic mean of Rho, Corsico and Viale Juvara, and the payoff is:

```text
Payoff = 200 * max(WDD_agg - 92.18667, 0)
```

## Main model results

| Model | Mean WDD | WDD SD | Activation | Expected payoff | Technical value |
|---|---:|---:|---:|---:|---:|
| Thesis replication | 208.2 | 27.1 | 100.0% | EUR 23,207 | EUR 23,092 |
| Calendar corrected -- independent | 94.5 | 22.2 | 51.6% | EUR 2,003 | EUR 1,993 |
| Correlated seasonal residuals | 94.6 | 36.3 | 48.7% | EUR 3,119 | EUR 3,103 |
| Correlated innovations -- annual | 94.6 | 35.9 | 48.7% | EUR 3,086 | EUR 3,071 |
| **Correlated innovations -- winter** | **94.5** | **35.4** | **48.8%** | **EUR 3,041** | **EUR 3,026** |

The preferred specification is the **calendar-corrected model with winter-correlated standardised innovations**.

## Ex-post validation: winter 2025–2026

The estimation sample ends on **10 November 2025**. Realised temperatures through **28 February 2026** are then
used for a one-season out-of-sample consistency check.

| Metric | Ex-ante preferred model | Realised outcome |
|---|---:|---:|
| Aggregate WDD | mean 94.5 | **128.43** |
| 90% predictive interval | 42.77 -- 158.09 | **inside** |
| Realised percentile | -- | **83.27th** |
| Activation probability | 48.81% | **activated** |
| Payoff | expected EUR 3,040.76 | **EUR 7,249.33** |

The realised winter was warmer than the central forecast, but remained well inside the preferred model's 90%
predictive interval. A single winter is not sufficient to establish long-run calibration; the result is interpreted as
a favourable one-season consistency check rather than definitive validation.

## Why the model changes matter

1. **Calendar consistency changes the expected index level.** Removing missing dates and reconstructing time from row
   counts compressed station calendars differently and materially shifted the seasonal component.
2. **Spatial dependence changes dispersion and option value.** In the corrected model, winter correlation raises the
   technical value from approximately EUR 1,993 to EUR 3,026 while leaving the mean WDD almost unchanged.

## Repository structure

```text
weather-derivatives-milano-cortina-2026/
├── README.md
├── run_all.R
├── run_from_processed.R
├── install_packages.R
├── R/
│   ├── 01_importazione_pulizia.R
│   ├── 02_gestione_valori_mancanti.R
│   ├── 03_calibrazione_alaton.R
│   ├── 04_simulazione_montecarlo.R
│   ├── 05_montecarlo_calendar_corrected.R
│   ├── 06_montecarlo_correlato.R
│   ├── 07_risultati_finali.R
│   └── 08_validazione_out_of_sample.R
├── data/
│   ├── raw/README.md
│   └── processed/
├── output/
│   ├── figures/
│   └── tables/
├── paper/
├── docs/
└── tests/
```

## Reproducibility

Install dependencies once:

```r
source("install_packages.R")
```

### Public processed-data pipeline

Because raw third-party meteorological files are not redistributed, the modelling and pricing stages can be rebuilt
from the published cleaned dataset:

```r
source("run_from_processed.R")
```

### Full end-to-end pipeline

After locally acquiring the two raw workbooks described in [`data/raw/README.md`](data/raw/README.md):

```r
source("run_all.R")
```

Then check the headline results:

```r
source("tests/reference_checks.R")
```

See [`docs/reproducibility.md`](docs/reproducibility.md) for details.

## Data policy

Temperature observations are sourced from the ARPA Lombardia regional meteorological monitoring system.
Raw third-party files are intentionally excluded from the public package; acquisition instructions are provided under
[`data/raw/`](data/raw/). Cleaned inputs, intermediate objects and published numerical outputs are retained for
reproducibility and auditability.

## Interpretation of the reported value

The reported **EUR 3,026** is a discounted technical/actuarial value under the simulation measure. It is not presented
as a unique no-arbitrage market price or commercial premium. The analysis does not include a calibrated market price
of weather risk, transaction costs, commercial margins, capital charges or counterparty-risk adjustments.

## Citation

Citation metadata are provided in [`CITATION.cff`](CITATION.cff).

## Disclaimer

This repository and the associated paper are independent research work by Maria Cuccurullo. Milano–Cortina 2026 is
used as the economic context for the case study. The project is not affiliated with, endorsed by, or produced on behalf
of Olympic or Paralympic organisations.

The MIT license applies to the original software code in this repository and does not grant rights over third-party data.
