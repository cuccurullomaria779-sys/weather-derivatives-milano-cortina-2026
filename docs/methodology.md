# Methodology overview

The project is organised around four linked modelling questions.

## 1. Replication audit

The thesis implementation is replicated first. Missing dates had been removed before sequential model time was
reconstructed, which compressed the calendar differently across stations and shifted seasonal curves.

## 2. Calendar-consistent temperature model

The corrected specification preserves daily calendar time, imputes missing daily mean temperatures explicitly,
and models station temperature using an Alaton-type seasonal mean-reverting process with monthly volatility.

## 3. Spatial dependence

Dependence is estimated from standardised daily temperature innovations. The preferred specification uses the
December--February correlation matrix and Cholesky-correlated Gaussian innovations in Monte Carlo simulation.

## 4. Ex-post validation

The calibration sample ends on 10 Nov 2025. Realised temperatures from 11 Nov 2025 through 28 Feb 2026 are used
only for the validation exercise. The realised aggregate WDD is positioned within the ex-ante 10,000-path distribution.

### Preferred model

- Mean aggregate WDD: 94.52
- WDD standard deviation: 35.36
- Activation probability: 48.81%
- Expected payoff: EUR 3,040.76
- Discounted technical value: EUR 3,025.59

### Realised winter 2025–2026

- Realised aggregate WDD: 128.43
- Realised percentile: 83.27th
- 90% predictive interval: 42.77–158.09
- Contract activated: yes
- Realised payoff: EUR 7,249.33
