# ============================================================
# 07 - FINAL RESULTS OF THE CASE STUDY
# ============================================================
#
# Preferred specification:
# Calendar corrected + winter-correlated standardised innovations
#
# This script:
# 1. loads the final model comparison;
# 2. builds the preferred-model summary;
# 3. exports the winter correlation matrix in long format;
# 4. creates the final model-comparison figure for the paper.
#
# ============================================================


# ============================================================
# 0. PACKAGES
# ============================================================

library(dplyr)
library(tibble)
library(ggplot2)


# ============================================================
# 1. OUTPUT DIRECTORIES
# ============================================================

dir.create(
  "output/figures",
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  "output/tables",
  recursive = TRUE,
  showWarnings = FALSE
)


# ============================================================
# 2. LOAD FINAL MODEL COMPARISON
# ============================================================

final_model_comparison <- read.csv(
  "data/processed/final_model_comparison.csv"
) %>%
  as_tibble()

print(
  final_model_comparison,
  width = Inf
)


# ============================================================
# 3. LOAD PREFERRED MODEL
# ============================================================

final_model <- read.csv(
  "data/processed/montecarlo_summary_correlated_innovations_winter.csv"
) %>%
  as_tibble()


# ============================================================
# 4. DISCOUNTING PARAMETERS
# ============================================================

risk_free_rate <- 0.02
contract_years <- 0.25


# ============================================================
# 5. PREFERRED MODEL SUMMARY
# ============================================================

preferred_model_summary <- final_model %>%
  transmute(
    
    model =
      "Calendar corrected + winter-correlated innovations",
    
    simulations,
    
    mean_WDD_agg,
    sd_WDD_agg,
    q05_WDD_agg,
    q50_WDD_agg,
    q95_WDD_agg,
    
    activation_probability,
    
    mean_payoff,
    actuarial_price,
    
    actuarial_price_mc_se =
      montecarlo_se_payoff *
      exp(
        -risk_free_rate *
          contract_years
      ),
    
    actuarial_price_ci_lower =
      actuarial_price -
      1.96 *
      actuarial_price_mc_se,
    
    actuarial_price_ci_upper =
      actuarial_price +
      1.96 *
      actuarial_price_mc_se
  )


print(
  preferred_model_summary,
  width = Inf
)


# ============================================================
# 6. SAVE PREFERRED MODEL SUMMARY
# ============================================================

write.csv(
  preferred_model_summary,
  "data/processed/preferred_model_summary.csv",
  row.names = FALSE
)

write.csv(
  preferred_model_summary,
  "output/tables/preferred_model_summary.csv",
  row.names = FALSE
)


# ============================================================
# 7. WINTER CORRELATION MATRIX
# ============================================================

winter_correlation <- read.csv(
  "data/processed/innovation_correlation_matrix_winter.csv",
  row.names = 1
)

winter_correlation_long <- as.data.frame(
  as.table(
    as.matrix(
      winter_correlation
    )
  )
) %>%
  as_tibble() %>%
  rename(
    station_1 = Var1,
    station_2 = Var2,
    correlation = Freq
  )


print(
  winter_correlation_long,
  width = Inf
)


# ============================================================
# 8. SAVE WINTER CORRELATION MATRIX
# ============================================================

write.csv(
  winter_correlation_long,
  "data/processed/winter_correlation_long.csv",
  row.names = FALSE
)

write.csv(
  winter_correlation_long,
  "output/tables/winter_correlation_long.csv",
  row.names = FALSE
)


# ============================================================
# 9. CHECK VARIABLES NEEDED FOR FINAL FIGURE
# ============================================================

required_columns <- c(
  "model",
  "actuarial_price"
)

missing_columns <- setdiff(
  required_columns,
  names(final_model_comparison)
)

if (length(missing_columns) > 0) {
  
  stop(
    paste0(
      "Missing columns in final_model_comparison.csv: ",
      paste(
        missing_columns,
        collapse = ", "
      )
    )
  )
}


# ============================================================
# 10. CLEAN MODEL LABELS FOR THE PAPER
# ============================================================

plot_data <- final_model_comparison %>%
  
  mutate(
    
    model_original =
      model,
    
    model_lower =
      tolower(model),
    
    model_label =
      case_when(
        
        grepl(
          "thesis",
          model_lower
        ) ~
          "Thesis replication",
        
        grepl(
          "calendar",
          model_lower
        ) &
          grepl(
            "independent",
            model_lower
          ) ~
          "Calendar corrected - independent",
        
        grepl(
          "seasonal",
          model_lower
        ) ~
          "Correlated seasonal residuals",
        
        grepl(
          "annual",
          model_lower
        ) ~
          "Correlated innovations - annual",
        
        grepl(
          "winter",
          model_lower
        ) ~
          "Correlated innovations - winter",
        
        TRUE ~
          model
      )
  )


# ============================================================
# 11. MODEL ORDER
# ============================================================

model_order <- c(
  "Thesis replication",
  "Calendar corrected - independent",
  "Correlated seasonal residuals",
  "Correlated innovations - annual",
  "Correlated innovations - winter"
)

plot_data <- plot_data %>%
  mutate(
    
    model_label =
      factor(
        model_label,
        levels = rev(
          model_order
        )
      ),
    
    price_label =
      paste0(
        "EUR ",
        format(
          round(
            actuarial_price,
            0
          ),
          big.mark = ",",
          scientific = FALSE,
          trim = TRUE
        )
      )
  )


# ============================================================
# 12. FINAL MODEL-COMPARISON FIGURE
# ============================================================

model_price_plot <- ggplot(
  plot_data,
  aes(
    x = actuarial_price,
    y = model_label
  )
) +
  
  geom_col(
    width = 0.62,
    fill = "#4F86A6"
  ) +
  
  geom_text(
    aes(
      label = price_label
    ),
    hjust = -0.10,
    size = 3.5
  ) +
  
  scale_x_continuous(
    labels = function(x) {
      
      paste0(
        "EUR ",
        format(
          x,
          big.mark = ",",
          scientific = FALSE,
          trim = TRUE
        )
      )
    },
    
    expand = expansion(
      mult = c(
        0,
        0.18
      )
    )
  ) +
  
  labs(
    
    title =
      "Technical value across model specifications",
    
    subtitle =
      "Replication, calendar correction and spatial dependence",
    
    x =
      "Technical-actuarial value",
    
    y =
      NULL,
    
    caption =
      "The thesis-replication result is shown for audit purposes and is not directly comparable as a pure dependence sensitivity."
  ) +
  
  theme_minimal(
    base_size = 12
  ) +
  
  theme(
    
    plot.title =
      element_text(
        face = "bold",
        size = 16
      ),
    
    plot.subtitle =
      element_text(
        size = 10.5
      ),
    
    axis.text.y =
      element_text(
        size = 9.5
      ),
    
    axis.title.x =
      element_text(
        margin = margin(
          t = 8
        )
      ),
    
    panel.grid.major.y =
      element_blank(),
    
    panel.grid.minor =
      element_blank(),
    
    plot.caption =
      element_text(
        size = 8,
        hjust = 0
      )
  )


print(
  model_price_plot
)


# ============================================================
# 13. SAVE FINAL FIGURE
# ============================================================

ggsave(
  filename =
    "output/figures/model_price_comparison.png",
  
  plot =
    model_price_plot,
  
  width = 9,
  height = 5.5,
  dpi = 300
)


# Optional copy in processed outputs
ggsave(
  filename =
    "data/processed/model_price_comparison.png",
  
  plot =
    model_price_plot,
  
  width = 9,
  height = 5.5,
  dpi = 300
)


# ============================================================
# 14. FINAL CONSOLE SUMMARY
# ============================================================

message(
  "\n============================================================"
)

message(
  "FINAL CASE-STUDY OUTPUTS COMPLETED"
)

message(
  "============================================================"
)

message(
  paste0(
    "Preferred-model mean WDD: ",
    round(
      preferred_model_summary$mean_WDD_agg,
      1
    )
  )
)

message(
  paste0(
    "Preferred-model WDD SD: ",
    round(
      preferred_model_summary$sd_WDD_agg,
      1
    )
  )
)

message(
  paste0(
    "Activation probability: ",
    round(
      100 *
        preferred_model_summary$activation_probability,
      1
    ),
    "%"
  )
)

message(
  paste0(
    "Expected payoff: EUR ",
    format(
      round(
        preferred_model_summary$mean_payoff,
        0
      ),
      big.mark = ",",
      scientific = FALSE
    )
  )
)

message(
  paste0(
    "Technical value: EUR ",
    format(
      round(
        preferred_model_summary$actuarial_price,
        0
      ),
      big.mark = ",",
      scientific = FALSE
    )
  )
)

message(
  "\nFigure saved to:"
)

message(
  "output/figures/model_price_comparison.png"
)