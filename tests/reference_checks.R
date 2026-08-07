# ============================================================
# REFERENCE CHECKS
# ============================================================

comparison <- read.csv("data/processed/final_model_comparison.csv", stringsAsFactors = FALSE)
validation <- read.csv("data/processed/oos_distribution_validation.csv", stringsAsFactors = FALSE)
payoff <- read.csv("data/processed/oos_realised_wdd_summary.csv", stringsAsFactors = FALSE)

preferred <- comparison[comparison$model == "Correlated innovations - winter", ]

check_close <- function(actual, expected, tolerance, label) {
  if (length(actual) != 1L || is.na(actual) || abs(actual - expected) > tolerance) {
    stop(sprintf("%s failed: actual=%s expected=%s tolerance=%s", label, actual, expected, tolerance))
  }
  message(sprintf("PASS: %s = %.4f", label, actual))
}

check_close(preferred$mean_WDD_agg, 94.520469, 1.0, "preferred mean WDD")
check_close(preferred$sd_WDD_agg, 35.362258, 1.0, "preferred WDD SD")
check_close(preferred$activation_probability, 0.4881, 0.03, "activation probability")
check_close(preferred$actuarial_price, 3025.589709, 200, "technical value")
check_close(validation$realised_WDD_agg, 128.433333, 0.2, "realised aggregate WDD")
check_close(validation$realised_percentile_pct, 83.27, 0.2, "realised percentile")
check_close(payoff$realised_payoff, 7249.332667, 10, "realised payoff")

if (!isTRUE(validation$inside_90pct_interval)) stop("Realised WDD should be inside the 90% predictive interval")
if (!isTRUE(payoff$contract_activated)) stop("Contract should be activated in realised data")

message("All reference checks passed.")
