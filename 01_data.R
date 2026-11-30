# =============================================================================
# 01_data.R
# Data preparation for "An Analysis and Implementation of Large Bayesian
# Vector Auto Regressions"
# =============================================================================

library(tidyverse)
library(lubridate)
library(dplyr)
library(tidyr)
library(vars)
library(zoo)
library(tseries)

# -----------------------------------------------------------------------------
# 7.2 Data
# -----------------------------------------------------------------------------

# If you need to download it again, uncomment and run the code below
# library(fredr)
# fredr_set_key(Sys.getenv("FRED_API_KEY"))  # [CHANGED]: read key from .Renviron
# # OLD: fredr_set_key("API_KEY")
# small_vars <- c(
#   "PAYEMS",    # Total nonfarm employment
#   "CPIAUCSL",  # Consumer Price Index
#   "FEDFUNDS"   # Federal funds rate
# )
# fred_data <- map_dfr(small_vars, ~fredr(
#   series_id = .x,
#   observation_start = as.Date("1960-01-01"),
#   observation_end = as.Date("2025-01-01"),
#   frequency = "m")) |>
#   dplyr::select(date, series_id, value) |>
#   pivot_wider(names_from = series_id, values_from = value) |>
#   arrange(date)
# write.csv(fred_data, "fred_data_19_25.csv")

# Read the stored data
fred_data <- read.csv("fred_data_19_25.csv")
fred_data$date <- as.Date(fred_data$date)

fred_data <- fred_data |>
  dplyr::group_by(date) |>
  dplyr::summarise(dplyr::across(c(PAYEMS, CPIAUCSL, FEDFUNDS),
                                 ~ dplyr::first(na.omit(.x)))) |>
  dplyr::ungroup() |>
  dplyr::arrange(date)

# Filter to pre-pandemic period
fred_data <- fred_data |>
  filter(date <= as.Date("2020-01-01"))

# First apply log transformations where needed
fred_data <- fred_data |>
  mutate(
    PAYEMS_LOG = log(PAYEMS),     # Log transform employment
    CPIAUCSL_LOG = log(CPIAUCSL)  # Log transform CPI
    # FEDFUNDS is kept in levels
  )

# Check for and handle missing values in the log-transformed data
if(any(is.na(fred_data[, c("PAYEMS_LOG", "CPIAUCSL_LOG", "FEDFUNDS")]))) {
  cat("Warning: Missing values detected. Applying na.approx for interpolation.\n")
  fred_data <- fred_data |>
    mutate(across(c(PAYEMS_LOG, CPIAUCSL_LOG, FEDFUNDS),
                  ~zoo::na.approx(.x, na.rm = FALSE)))
}

# Differencing transformations to achieve stationarity
fred_data <- fred_data |>
  mutate(
    PAYEMS = c(NA, diff(PAYEMS_LOG)),
    CPIAUCSL = c(NA, diff(CPIAUCSL_LOG) * 100),
    FEDFUNDS = c(NA, diff(FEDFUNDS))
  ) |>
  drop_na(PAYEMS, CPIAUCSL, FEDFUNDS)

# Drop the intermediate log columns
fred_data <- fred_data[, !(names(fred_data) %in% c("PAYEMS_LOG", "CPIAUCSL_LOG"))]

# Convert to time series format (needed for VAR/BVAR functions)
# Change start date to account for observations lost in differencing
first_year <- year(min(fred_data$date))
first_month <- month(min(fred_data$date))

stopifnot(!any(duplicated(fred_data$date)),
          nrow(fred_data) == length(seq(min(fred_data$date),
                                        max(fred_data$date), by = "month")))
Y_small_ts <- ts(fred_data[, c("PAYEMS", "CPIAUCSL", "FEDFUNDS")],
                 start = c(first_year, first_month), frequency = 12)

colnames(Y_small_ts) <- c("Employment Growth", "Monthly Inflation",
                          "Interest Rate Change")

cat("Min monthly inflation:", round(min(Y_small_ts[, 2]), 3),
    "at", time(Y_small_ts)[which.min(Y_small_ts[, 2])], "\n")
cat("Largest fed funds change:", round(max(abs(Y_small_ts[, 3])), 3),
    "at", time(Y_small_ts)[which.max(abs(Y_small_ts[, 3]))], "\n")

saveRDS(Y_small_ts, "Y_small_ts.rds")
