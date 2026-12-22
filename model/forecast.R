## Daily chlorophyll-a concentration at Falling Creek and Beaverdam Reservoirs
## 34 days ahead

## Using simple ARIMA model with process uncertainty only

rm(list = ls())

#### 1. Load required packages ####

library(readr)
library(dplyr)
library(challengetools)
library(forecast)

#### 2. Define challenge settings ####

# Read in all challenge settings from challenge.yaml
challenge <- challenge_settings()
# Project ID should be for the VERA project (vera4cast)
project_id <- challenge$project_id
# The theme variable names the files 
# (I chose chla because that is the variable I am forecasting)
theme <- challenge$theme

### 3. Define model settings ####

# Model ID. Must match challenge-model.yaml (model_id variable)
model_id <- "example_amw_chla"
# Number of days ahead for the forecast
# Does not need to be limited to 34 days for forecast without climate variables,
# but still using this as example
horizon <- 34

# Define variable(s) being forecasted
# I got this information from using the helper function read_targets()
variables <- trimws(strsplit(Sys.getenv("VARIABLES", "Chla_ugL_mean"), ",")[[1]])
# Defines when a variable should be skipped based on recent data availability
max_stale_days <- as.integer(Sys.getenv("MAX_STALE_DAYS", "30"))

# Define reference data (today because we have observations from yesterday)
reference_date <- as.Date(Sys.getenv("REFERENCE_DATE", format(Sys.time(), "%Y-%m-%d", tz = "UTC")))

# Define the date of the GEFS ensemble you want to use because
# a new forecast ensemble is produced every day
# Not needed right now because I'm not using climate data
#init_date <- reference_date - 1

# Define file path for this forecast
file <- file.path("forecasts", paste0(theme, "-", reference_date, "-", model_id, ".csv.gz"))

# Quit the session if the file already exists
if (file.exists(file) && Sys.getenv("FORCE") != "1") {
  message(file, " exists already; not making it again (FORCE=1 replaces it).")
  quit(save = "no", status = 0)
}

# Define training days
# Using default of one year
train_days <- as.integer(Sys.getenv("TRAIN_DAYS", "365"))

#### 4. Define weather data to download ####

## This is not necessary as of now because I am not using
## weather data, but I am keeping the section for clarity

# Define path to python environment
# This is used for downloading NOAA data
#python <- tools_python()

# Define weather variables to use
# Find list using weather_variables()
# Using the default of 2m air temperature for now
# weather_variables <- trimws(strsplit(Sys.getenv("WEATHER_VARIABLES", "temperature_2m"), ",")[[1]])

# For fixing naming conventions
#weather_columns <- sub(":", "_", weather_variables, fixed = TRUE)

#### 5. Download targets ####

## Don't change this section

# Download specified targets
targets <- read_targets() |>
  filter(variable %in% variables, !is.na(observation), as.Date(datetime) <= reference_date)

# Standardizing z and z_ref if not already correct
for (column in c("z", "z_ref")) if (!column %in% names(targets)) targets[[column]] <- NA

# Formatting targets
targets <- targets |>
  mutate(date = as.Date(datetime), z = as.numeric(z), z_ref = as.character(z_ref)) |>
  select(site_id, variable, z, z_ref, date, chla = observation)

# Last observation (should probably be yesterday)
last_observed <- max(targets$date)

# One series per site, variable, and position/depth
series_keys <- c("site_id", "variable", "z", "z_ref")

# Dataframe of variables actively being measured by site, variable, and position/depth
active <- targets |>
  summarise(last = max(date), .by = all_of(series_keys)) |>
  filter(last >= last_observed - max_stale_days) |>
  select(all_of(series_keys))

# Keeps active variables in the targets dataframe
targets <- inner_join(targets, active, by = series_keys)

message("Targets: ", nrow(targets), " observations in ", nrow(active), " series (site, variable, position) at ",
        n_distinct(targets$site_id), " reservoirs, the latest on ", last_observed)

#### 6. Download weather data ####

## Don't change this section

## Commenting out because I don't need weather data for my initial forecast

# Site information needed to download site-specific weather data
#sites <- read_csv(challenge_url("sites_url"), show_col_types = FALSE, progress = FALSE) |>
#  filter(site_id %in% unique(targets$site_id))

# Historical weather data
#air_history <- weather_history(sites, last_observed, days = train_days, variables = weather_variables,
#                               python = python)

# Weather forecast
#air_forecast <- tryCatch(
#  weather_forecast(sites, init_date, horizon = horizon + 1, variables = weather_variables,
#                   max_back = 0, python = python),
#  challengetools_not_ready = function(e) {
#    message("No forecast for ", reference_date, " was made; a later run will try again.")
#    quit(save = "no", status = 0)
#  }
#) |>
#  filter(as.Date(date) > reference_date)

#message("Forecast for ", reference_date, " from the GEFS run of ", init_date, ": ",
#        n_distinct(air_forecast$ensemble_member), " members, ",
#        n_distinct(air_forecast$date), " days")

#### 7. Fit model and make forecast ####

## Fit simple ARIMA model for each site
## Forecasts from ARIMAs
## Not climate at this stage

# Make new training dataframe
# Right now, it's the same as the targets dataframe
# because I'm not using weather data
training <- targets

# Helper function for labels for each time series
label <- function(d) paste0(d$site_id[1], " ", d$variable[1],
                            if (!is.na(d$z[1])) paste0(" z=", d$z[1], " ", d$z_ref[1]))

# Fit models
models <- training |>
  # Group by time series key
  group_by(across(all_of(series_keys))) |>
  group_map(function(d, key) {
    # Do not fit if too few observations
    if (nrow(d) < 30) {
      message(label(key), ": only ", nrow(d), " days, skipped")
      return(NULL)
    }
    # Fit ARIMA with model selection
    fit <- auto.arima(ts(d$chla), seasonal = TRUE, stepwise = TRUE)
    message(label(key), ": ARIMA(", paste(fit$arma[1:3], collapse = ","), 
            ") AIC = ", round(AIC(fit), 1),
            ", residual sd =", round(sqrt(fit$sigma2), 2),
            ", ", nrow(d), " days")
    # Save output
    list(key = key, fit = fit, sigma = sqrt(fit$sigma2))
    }) |>
  # Remove models that weren't run because of too little data
  Filter(f = Negate(is.null))

# Set seed
set.seed(as.integer(reference_date))   # the same forecast every time it is made for a day

# Make forecast
forecast <- do.call(rbind, lapply(models, function(m) {
  fc <- forecast(m$fit, h = horizon)
  
  # Extract point forecast and prediction interval (95%)
  pred_mean <- as.numeric(fc$mean)
  pred_lower <- as.numeric(fc$lower[, "95%"])
  pred_upper <- as.numeric(fc$upper[, "95%"])
  
  # Calculate sigma from the prediction interval
  pred_sigma <- (pred_upper - pred_lower) / (2 * 1.96)
  
  # Create forecast dates
  pred_dates <- seq(reference_date + 1, by = 1, length.out = horizon)
  
  # Save output
  data.frame(
    datetime = rep(pred_dates, 2),
    prediction = c(pred_mean, pred_sigma),
    parameter = rep(c("mu", "sigma"), each = horizon),
    site_id = m$key$site_id,
    variable = m$key$variable,
    z = m$key$z,
    z_ref = m$key$z_ref
  )
}))

#### 8. Format forecast ####

forecast <- forecast |>
  transmute(
    project_id = project_id,
    model_id = model_id,
    reference_datetime = reference_date,
    datetime,
    duration = "P1D",
    site_id,
    variable,
    z,
    z_ref,
    family = "normal",
    parameter,
    prediction
  )

#### 9. Write file ####

## Don't change this section

# <theme>-<reference date>-<model_id>.csv.gz (the name is free: the challenge reads the model id and, in the folder challenge-model.yaml names.
dir.create("forecasts", showWarnings = FALSE)
write_csv(forecast, file, na = "")   # empty cells, not the text NA, for a missing z and z_ref
message("Wrote ", file, " (", nrow(forecast), " rows)")
