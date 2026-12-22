# Example forecast for the VERA Forecasting Challenge (version 2): daily water temperature
# at the surface of Falling Creek and Beaverdam Reservoirs (the variable
# `Temp_C_mean_shallowest`), up to 34 days ahead, as a 31-member ensemble.
#
# The model is a regression of water temperature on air temperature, driven by the NOAA
# GEFS weather ensemble from dynamical.org:
#
#   1. Weather. `challengetools::weather_history()` and `weather_forecast()` (which run `challenge
#      weather`) read daily weather at each reservoir (by default the 2 m air
#      temperature, but any of GEFS's 27 variables: see WEATHER_VARIABLES below) from
#      dynamical.org (https://dynamical.org), whose datasets anyone can read over HTTPS
#      with no account. For the weather the reservoirs had, it uses the "NOAA GEFS analysis" (the
#      model's best estimate of past weather, 3-hourly since 2000); for the weather to
#      come, the 31 ensemble members of the "NOAA GEFS forecast, 35 day" run of the day
#      before. Both are the same GEFS model, so a relationship fitted to one carries over.
#   2. Fit. At each reservoir, a linear regression of the observed water temperature on that
#      weather (lm(water ~ air temperature)) over the past year.
#   3. Forecast. Each GEFS member's weather goes through the regression, plus a random
#      draw from the regression's residuals, to make one member of the water temperature
#      forecast. The 31 members are submitted as an ensemble: the weather uncertainty comes
#      from GEFS and the model's own uncertainty from the residuals.
#
# No delay. The forecast is dated today (UTC) and uses yesterday's GEFS run, so it can be
# submitted the day it is made. GEFS runs 35 days, so yesterday's run reaches 34 days after
# today: the forecast's whole horizon (the challenge accepts up to 35); the day it shares with today is dropped. If yesterday's run is not complete yet (it is
# added to the dataset in one update a day, at about 06:45 UTC: run this after about 07:00 UTC)
# no file is made and the script ends
# quietly; a later run makes it. A file that already exists is never overwritten, because
# the challenge ignores changes to a file it has read.
#
# Replace the "Forecast" section with your own model; keep the rest, which reads the
# targets and the weather and writes the file in the format the challenge expects.
#
# Run from the repository root:  Rscript model/forecast.R
# Needs the R packages readr, dplyr and challengetools (the shared tools for submitting to a
# challenge: remotes::install_github("rqthomas/challenge-ci", ref = "v0.2.0-rc.4", subdir = "tools/r")), and Python
# with the packages in requirements.txt (pip install -r requirements.txt) for the weather.
#
# Environment variables (all optional)
#   REFERENCE_DATE  the day the forecast starts from, YYYY-MM-DD (default: today, UTC). The
#                   weather is the GEFS run of the day before; the file is named for this date.
#   FORCE           set to 1 to replace a file that already exists (it is kept by default)
#   TARGETS_URL     where to read the challenge's targets (default: the published file)
#   SITES_URL       the challenge's site list, with each reservoir's latitude and longitude
#   PYTHON          the Python to run (default: python3)
#   WEATHER_VARIABLES  the GEFS variables to regress on, comma separated (default:
#                   temperature_2m). Names come from `challenge weather list`; add
#                   :max, :min, :mean or :sum to choose the daily statistic, e.g.
#                   temperature_2m,downward_short_wave_radiation_flux_surface,wind_u_10m
#   TRAIN_DAYS      days of history for the regression (default: 365)
#   VARIABLES       the variables to forecast, comma separated (default:
#                   Temp_C_mean_shallowest,Temp_C_mean). A variable measured at several positions
#                   gets one forecast per position, with its z and z_ref.
#   MAX_STALE_DAYS  skip a position not observed for this many days before the latest one (default: 30)
#   S3_KEY, S3_SECRET  a key that can read the challenge's bucket. Set both when the
#                   bucket is private (ask the challenge for a read-only key); the
#                   targets are then downloaded with the key instead of by URL.
#                   This needs the paws.storage package.
#   (challengetools reads these and challenge.yaml: see ?challengetools::challenge_url)

library(readr)
library(dplyr)
library(challengetools)

# Where the challenge is: challenge.yaml (not this code) names it ------------------
# It gives the project_id, the theme (the prefix of the file names) and the challenge's
# configuration file, a path or any https:// address. challengetools reads the addresses of the
# targets and the sites from that file, so they can be on any store or host. Each can be set
# instead in challenge.yaml or in the environment (TARGETS_URL, SITES_URL; CHALLENGE_CONFIG
# for the configuration file), and the environment wins.
challenge <- challenge_settings()
project_id <- challenge$project_id    # the challenge's project_id
theme <- challenge$theme              # prefix of the file name, from the challenge

model_id <- "example_air2water"       # must match challenge-model.yaml
horizon <- 34                         # days ahead of the reference date (yesterday's run reaches 34)
# The variables to forecast, comma separated in VARIABLES. Temp_C_mean_shallowest is the daily water
# temperature within 2 m of the surface: one series per site, with no depth (z and z_ref empty).
# Temp_C_mean is measured at several positions: each has a z and a z_ref (a depth below the
# surface, `depth_m`, or a height above the sediment, `height_m`), and each is its own series.
variables <- trimws(strsplit(Sys.getenv("VARIABLES", "Temp_C_mean_shallowest,Temp_C_mean"), ",")[[1]])
# A position that has not been observed for this many days before the latest observation is skipped.
max_stale_days <- as.integer(Sys.getenv("MAX_STALE_DAYS", "30"))

# The forecast is dated today (UTC) and uses yesterday's weather run, so it has no delay.
reference_date <- as.Date(Sys.getenv("REFERENCE_DATE", format(Sys.time(), "%Y-%m-%d", tz = "UTC")))
init_date <- reference_date - 1       # the GEFS run the forecast uses
file <- file.path("forecasts", paste0(theme, "-", reference_date, "-", model_id, ".csv.gz"))
if (file.exists(file) && Sys.getenv("FORCE") != "1") {
  message(file, " exists already; not making it again (FORCE=1 replaces it).")
  quit(save = "no", status = 0)
}
train_days <- as.integer(Sys.getenv("TRAIN_DAYS", "365"))
python <- tools_python()             # the Python that has challenge-tools (PYTHON, else python3)
# The weather variables to download and regress on: any names `challenge weather list` prints.
weather_variables <- trimws(strsplit(Sys.getenv("WEATHER_VARIABLES", "temperature_2m"), ",")[[1]])
# The columns they come back in: "temperature_2m:max" is the column temperature_2m_max.
weather_columns <- sub(":", "_", weather_variables, fixed = TRUE)

# Targets: the observed water temperature -----------------------------------------
# read_targets() reads the challenge's targets file (parquet or CSV, by its address): a public store
# by its URL, a private one with S3_KEY and S3_SECRET.
targets <- read_targets() |>
  filter(variable %in% variables, !is.na(observation), as.Date(datetime) <= reference_date)
# A variable measured at a position has `z` and `z_ref` columns; for the others they are empty (NA).
for (column in c("z", "z_ref")) if (!column %in% names(targets)) targets[[column]] <- NA
targets <- targets |>
  mutate(date = as.Date(datetime), z = as.numeric(z), z_ref = as.character(z_ref)) |>
  select(site_id, variable, z, z_ref, date, water_temperature = observation)
last_observed <- max(targets$date)
# One series per site, variable and position (z, z_ref). Keep the ones still being observed.
series_keys <- c("site_id", "variable", "z", "z_ref")
active <- targets |>
  summarise(last = max(date), .by = all_of(series_keys)) |>
  filter(last >= last_observed - max_stale_days) |>
  select(all_of(series_keys))
targets <- inner_join(targets, active, by = series_keys)    # (a missing z matches a missing z)
message("Targets: ", nrow(targets), " observations in ", nrow(active), " series (site, variable, position) at ",
        n_distinct(targets$site_id), " reservoirs, the latest on ", last_observed)

# Weather: NOAA GEFS from dynamical.org -------------------------------------------
# The reservoirs' coordinates come from the challenge's site list. Only the sites that have this
# variable are forecast (the site list also has Tunnel Branch, a stream, which has no such series).
sites <- read_csv(challenge_url("sites_url"), show_col_types = FALSE, progress = FALSE) |>
  filter(site_id %in% unique(targets$site_id))

# The weather each reservoir had over the past year (the regression's input), from the GEFS analysis ...
air_history <- weather_history(sites, last_observed, days = train_days, variables = weather_variables,
                               python = python)
# ... and the weather yesterday's GEFS run forecasts: one value per variable, ensemble member
# and day. Only that run is used (max_back = 0). It reaches horizon + 1 days after itself, the
# first of which is today, the reference date, so that day is dropped. If the run is not complete
# in the dataset yet, there is nothing to do now: a later run makes the forecast.
air_forecast <- tryCatch(
  weather_forecast(sites, init_date, horizon = horizon + 1, variables = weather_variables,
                   max_back = 0, python = python),
  challengetools_not_ready = function(e) {
    message("No forecast for ", reference_date, " was made; a later run will try again.")
    quit(save = "no", status = 0)
  }
) |>
  filter(as.Date(date) > reference_date)
message("Forecast for ", reference_date, " from the GEFS run of ", init_date, ": ",
        n_distinct(air_forecast$ensemble_member), " members, ",
        n_distinct(air_forecast$date), " days")

# Forecast ----------------------------------------------------------------------
# One regression per series (site, variable and position): water temperature on the weather
# variables. A position with too few days in common with the weather is skipped.
training <- inner_join(targets, air_history |> mutate(date = as.Date(date)),
                       by = c("site_id", "date"))
label <- function(d) paste0(d$site_id[1], " ", d$variable[1],
                            if (!is.na(d$z[1])) paste0(" z=", d$z[1], " ", d$z_ref[1]))
models <- training |>
  group_by(across(all_of(series_keys))) |>
  group_map(function(d, key) {
    if (nrow(d) < 30) {
      message(label(key), ": only ", nrow(d), " days, skipped")
      return(NULL)
    }
    fit <- lm(reformulate(weather_columns, response = "water_temperature"), data = d)
    message(label(key), ": ", paste(names(coef(fit)), round(coef(fit), 3), sep = " = ", collapse = ", "),
            "  (R2 ", round(summary(fit)$r.squared, 2), ", residual sd ", round(sigma(fit), 2),
            ", ", nrow(d), " days)")
    list(key = key, fit = fit, sigma = sigma(fit))
  }) |>
  Filter(f = Negate(is.null))

set.seed(as.integer(reference_date))   # the same forecast every time it is made for a day
forecast <- do.call(rbind, lapply(models, function(m) {
  d <- filter(air_forecast, site_id == m$key$site_id)
  # Each member's weather through the regression, plus a draw from the residuals.
  d$prediction <- predict(m$fit, newdata = d) + rnorm(nrow(d), 0, m$sigma)
  # The series' own variable and position go on every row.
  d$variable <- m$key$variable
  d$z <- m$key$z
  d$z_ref <- m$key$z_ref
  d
}))

# Standard format ---------------------------------------------------------------
# One row per series (site, variable, position), date and ensemble member (the member number is the
# `parameter`).
# See the challenge's "How to forecast" page for the full description of the columns.
forecast <- forecast |>
  transmute(
    project_id = project_id,   # optional label: leave this column out to share the file with other challenges
    model_id = model_id,
    reference_datetime = reference_date,
    datetime = as.Date(date),
    duration = "P1D",
    site_id,
    variable,
    z,        # the depth or height of the position; empty (NA) for a variable without one
    z_ref,    # what z is measured from (`depth_m` or `height_m`); empty exactly when z is empty
    family = "ensemble",
    parameter = ensemble_member,
    prediction
  )

# Write the file ----------------------------------------------------------------
# <theme>-<reference date>-<model_id>.csv.gz (the name is free: the challenge reads the model id and, in the folder challenge-model.yaml names.
dir.create("forecasts", showWarnings = FALSE)
write_csv(forecast, file, na = "")   # empty cells, not the text NA, for a missing z and z_ref
message("Wrote ", file, " (", nrow(forecast), " rows)")
