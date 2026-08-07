required_packages <- c(
  "readxl",
  "dplyr",
  "tidyr",
  "purrr",
  "tibble",
  "ggplot2"
)

missing_packages <- required_packages[!vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)]

if (length(missing_packages) > 0) {
  install.packages(missing_packages)
} else {
  message("All required packages are already installed.")
}
