library(tidyhydat)
library(lubridate)
library(dplyr)
library(readr)
library(stringr)
library(ggplot2)

stations = c("08EF001")  # Example station number

####### Functions

GraphIDRatio <- function(data) {
  ggplot(data, aes(x = daily_peak, y = instant_peak)) +
    geom_point() +
    geom_smooth(method = "lm", se = FALSE, color = "blue") +
    labs(title = "Instantaneous Peak vs Daily Peak",
         x = "Daily Peak Flow",
         y = "Instantaneous Peak Flow") +
    theme_minimal()
}


IDLinearRegression <- function(data) {
  
  # Filter to only years with both daily and instantaneous values for regression
  complete_data <- data |>
    filter(!is.na(instant_peak))  # Filter out NA values

  regr_inst <- lm(instant_peak ~ daily_peak, data = complete_data)
  regr_var  <- summary(regr_inst)
  #extract m and b ( equation y= mx +b)

  m = coef(regr_var)[2,"Estimate"]
  B = coef(regr_var)[1,"Estimate"]

## fill missing instantaneous with regression equation, 
    # if filled in, add interp in inst_code and place in a new tibble called filled_data

  filled_data <- data |> 
    mutate(
      was_missing = is.na(instant_peak),  # Track which values were originally missing
      instant_peak = ifelse(was_missing, round((m * daily_peak + B),0), instant_peak),
      inst_code = ifelse(was_missing, "interp", inst_code)
    ) |>
    mutate(
      inst_datetime = if_else(was_missing, as.POSIXct(NA), inst_datetime)
    ) |>
    select(-was_missing)  # Remove the helper column

  return(filled_data)
}


for(stn in stations) {
  station <- hy_stations(station_number = stn)

  annual_stats <- hy_annual_stats(station_number = stn)
  instant_peaks <- hy_annual_instant_peaks(station_number = stn)

  daily_peaks_data <- annual_stats |>
    filter(Sum_stat == "MAX" & Parameter == "Flow") |>
    select(year = Year, daily_peak = Value)

  instant_peaks_data <- instant_peaks |>
    filter(Parameter == "Flow", PEAK_CODE == "MAX") |>
    mutate(year = year(Datetime)) |>
    select(year, instant_peak = Value, inst_code = Symbol, inst_datetime = Datetime)

  # Combine the data with left join to keep all daily peaks
  combined_peaks <- daily_peaks_data |>
    left_join(instant_peaks_data, by = "year") |>
    arrange(year)

  # Graph the relationship
  id_graph <- GraphIDRatio(combined_peaks)
  print(id_graph)

  # Fill missing instantaneous peaks using linear regression

  filled_peaks <- combined_peaks |>
    select(year, daily_peak, instant_peak, inst_code, inst_datetime) |>
    IDLinearRegression() |>
    select(year, dmax = daily_peak, imax = instant_peak, inst_code, inst_datetime) |> # nolint
    arrange(desc(year))

  filled_peaks |> print(n = 30)
}

