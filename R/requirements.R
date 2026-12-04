# R/requirements.R
# Install all CRAN packages required for the report, slides, and R scripts

required_packages <- c(
  # Data manipulation & visualization
  "readr", "dplyr", "tidyr", "purrr", "stringr",
  "forcats", "tibble", "lubridate", "ggplot2", "scales", "here",
  # Statistical modeling & spatial analysis
  "diptest", "survival", "broom", "sf", "tigris", "spdep",
  # Text mining
  "tidytext", "stopwords",
  # Reporting, tables & local Ollama API
  "DT", "knitr", "kableExtra", "httr"
)

missing_packages <- setdiff(required_packages, rownames(installed.packages()))
if (length(missing_packages) > 0) {
  install.packages(missing_packages)
}