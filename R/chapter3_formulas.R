# Shared helpers (pipsa_print, plotting, model helpers) live in R/utils.R

#' Moving Average of a Time Series
#'
#' Computes the centered moving average of an array with a specific order.
#'
#' @param arr Numeric vector or time series.
#' @param order Integer order of the moving average.
#' @return A filtered time series object.
#' @examples
#' pipsa_moving_average(c(10, 12, 15, 14, 18, 20, 22), order = 3)
#' @export
pipsa_moving_average <- function(arr, order) {
  tmparr <- c(1)

  for (i in 1:order) {
    tmparr[i] <- 1
  }

  if (order %% 2 == 0) {
    tmparr[1] <- 0.5
    tmparr[order + 1] <- 0.5
  }

  stats::filter(arr, tmparr / order)
}

#' Classical Time Series Decomposition & Trend Fitting
#'
#' Performs seasonal decomposition
#' using moving averages
#' and fits a linear trend to deseasonalized data.
#'
#' @param data_array Numeric vector of time series observations.
#' @param initial_year Starting year for the time series.
#' @param freq Seasonal frequency (e.g., 4 for quarterly, 12 for monthly).
#' @return Displays plots and prints trend equation to console.
#' Also returns a list containing
#' the original time series, trend, seasonal indices,
#' deseasonalized data, and trend model.
#' @examples
#' data_vals <- c(10, 15, 8, 20, 12, 18, 9, 25)
#' pipsa_time_series(data_vals, 2020, 4)
#' @section All-in-one:
#' Gives in one call the results of [pipsa_create_timeseries()] and
#' [pipsa_moving_average()], plus the seasonal indices and the trend line.
#' @export
pipsa_time_series <- function(data_array, initial_year, freq) {
  # time series data
  ts_data <- ts(data_array, start = c(initial_year, 1), frequency = freq)

  trend <- pipsa_moving_average(ts_data, freq)

  plot(ts_data, main = "Original Time Series", ylab = "Values", xlab = "Time")

  season_random <- ts_data / trend

  raw_seasonal_indices <- colMeans(
    matrix(
      season_random,
      ncol = freq, byrow = TRUE
    ),
    na.rm = TRUE
  )

  seasonal_indices <- raw_seasonal_indices / mean(raw_seasonal_indices)

  random_component <- season_random / seasonal_indices

  deseasonalized_data <- ts_data / seasonal_indices

  time_index <- seq_along(ts_data)
  trend_model <- lm(deseasonalized_data ~ time_index)

  trend_line <- ts(
    predict.lm(trend_model),
    start = c(initial_year, 1), frequency = freq
  )

  cat("\n-------- TIME SERIES DECOMPOSITION SUMMARY --------\n")

  cat("\nADJUSTED SEASONAL INDICES (Multiplicative):\n")
  print(round(seasonal_indices, 4))
  cat(
    "Note: Values > 1 indicate peaks, < 1 indicate troughs for that period.\n"
  )

  cat("\nLINEAR TREND MODEL (On Deseasonalized Data):\n")
  coeffs <- coef(trend_model)
  cat(sprintf("Equation: Y = %.4f + %.4f * t\n", coeffs[1], coeffs[2]))
  cat(sprintf("Intercept (Beta_0): %.4f\n", coeffs[1]))
  cat(sprintf("Slope     (Beta_1): %.4f\n", coeffs[2]))
  cat(sprintf("R-squared:          %.4f\n", summary(trend_model)$r.squared))

  cat("\nFORMULA:\n")
  pipsa_obtain_function_from_model(trend_model)
  cat("----------------------------------\n\n")

  plot(deseasonalized_data,
    main = "Deseasonalized Data with Trend Line",
    ylab = "Deseasonalized Values", xlab = "Time"
  )
  lines(trend_line, col = 6, lwd = 2)

  list(
    ts_data = ts_data,
    trend = trend,
    seasonal_indices = seasonal_indices,
    deseasonalized_data = deseasonalized_data,
    trend_model = trend_model,
    random_component = random_component
  )
}
#' auto_correlation for a Specific Lag
#'
#' Calculates the correlation between a time
#' series and itself lagged by n periods.
#'
#' @param data Numeric vector of observations.
#' @param n Integer lag/frequency; a vector gives one value per lag.
#' @param method `"pearson"` (default) correlates the first N - n values with
#'   the last N - n values; `"acf"` uses R's `acf()` estimate instead.
#' @return Numeric correlation value, with its sign (a negative value means
#'   the series moves in the opposite direction n periods later). With several
#'   lags, a vector named `lag_1`, `lag_2`, ...
#' @examples
#' pipsa_auto_correl(c(1, 3, 2, 5, 4, 7, 6, 9), n = 2)
#' pipsa_auto_correl(c(1, 5, 1, 5, 1, 5, 1, 5), n = 1) # -1
#' pipsa_auto_correl(c(1, 3, 2, 5, 4, 7, 6, 9), n = 1:3)
#' @export
pipsa_auto_correl <- function(data, n, method = c("pearson", "acf")) {
  method <- match.arg(method)
  if (length(n) > 1) {
    res <- sapply(n, function(k) pipsa_auto_correl(data, k, method))
    names(res) <- paste0("lag_", n)
    return(res)
  }
  if (method == "acf") {
    return(stats::acf(as.numeric(data), lag.max = n, plot = FALSE)$acf[n + 1])
  }
  # Remove the last n data points
  xx1 <- head(data, -n)
  # Remove the first n data points
  xx2 <- tail(data, -n)
  # correlation, keeping its sign (sqrt(R^2) would always be positive)
  cor(xx1, xx2)
}

#' Find Dominant Frequency by Maximum auto_correlation
#'
#' Checks auto_correlation for lags from 1 up to 12
#' (or length-1) to find the frequency with the highest correlation.
#'
#' @param data Numeric vector of time series observations.
#' @return Prints the highest correlation frequency to console.
#' @examples
#' pipsa_calculate_correl(c(1, 4, 2, 8, 2, 4, 2, 8, 3, 5, 2, 9))
#' @export
pipsa_calculate_correl <- function(data) {
  biggest <- 0
  bigfreq <- 1
  top <- 12

  # each lag needs at least 3 pairs of observations (2 always correlate)
  if (length(data) - 3 < top) {
    top <- length(data) - 3
  }

  for (i in 1:top) {
    current <- pipsa_auto_correl(data, i)

    if (current > biggest) {
      biggest <- current
      bigfreq <- i
    }
  }

  print(
    paste(
      "The frequency will be: ", bigfreq,
      ", with correlation: ", round(biggest, 5)
    )
  )
}

#' Deflate Nominal Monetary Series to Real Values
#'
#' Converts nominal monetary observations
#' into real base-year values using CPI index figures.
#'
#' @param nominal_values Numeric vector of
#' observed nominal figures across time periods.
#' @param cpi_index Numeric vector of
#' Consumer Price Index values (base year = 100).
#' @return A data frame containing
#' Nominal Values, CPI, Real Values, and Purchasing Power factor.
#' @examples
#' nominal_values <- c(100, 150) # Grows by 50% (100 -> 150)
#' cpi_index <- c(100, 200) # CPI doubles (100 -> 200)
#' pipsa_calculate_deflation(nominal_values, cpi_index)
#' @export
pipsa_calculate_deflation <- function(nominal_values, cpi_index) {
  if (length(nominal_values) != length(cpi_index)) {
    stop(
      "Nominal values vector and CPI index vector must have the same length."
    )
  }

  cpi_proportion <- cpi_index / 100
  real_values <- nominal_values / cpi_proportion
  purchasing_power_factor <- 1 / cpi_proportion

  data.frame(
    Nominal = nominal_values,
    CPI = cpi_index,
    Real_Value = real_values,
    Purchasing_Power = purchasing_power_factor
  )
}


### SEASONAL DECOMPOSITION, FORECASTS & INDEX NUMBERS

#' Create a time series
#'
#' Wraps the observations in a `ts` object with its start and number of
#' seasons per year, ready for the decomposition functions.
#'
#' @section Theory & Exam Note:
#' No formula: wraps the observations X_1, ..., X_N in a "ts" object that
#' knows its calendar. frequency = k = observations per year (4 =
#' quarterly, 12 = monthly). The decomposition functions need it.
#' Example: create_timeseries(c(5, 7, 6, 9), start = c(2020, 1),
#' frequency = 4) -> first datum = 1st quarter of 2020.
#'
#' @param data Observations in time order.
#' @param start Year and season of the first observation, `c(year, season)`.
#' @param frequency Seasons per year.
#' @return A ts object.
#' @examples
#' pipsa_create_timeseries(c(5, 7, 6, 8), start = c(2024, 1), frequency = 4)
#' @export
pipsa_create_timeseries <- function(data, start, frequency) {
  # Step 1: Build the time series
  time_series <- stats::ts(data, start = start, frequency = frequency)
  return(time_series)
}

#' Multiplicative seasonal decomposition
#'
#' Decomposes a time series with the multiplicative model X = T * C * E * A:
#' moving-average trend, seasonal indices (IVE), deseasonalised series and
#' linear trend. Works for any start season and incomplete years.
#'
#' @section Theory & Exam Note:
#' Multiplicative model  X_t = T * C * E * A  (trend T, cycle C, seasonal
#' E, accidental A). UMA method:
#' 1) T * C = centered moving average of order k (k = frequency)
#' 2) E * A = X_t / (T * C)
#' 3) raw seasonal index of each season = mean of its E * A values
#' 4) IVE (seasonal variation indices) = raw indices * k / sum(raw)
#' so the k indices ADD UP TO k (average index = 1)
#' 5) deseasonalised series D_t = X_t / IVE_season
#' 6) trend line D_t = a + b * t (t = 1..N) by least squares
#' Forecast = (a + b * t) * IVE_season  (see forecast_timeseries).
#'
#' @param x_ts Time series (`ts` object) with all values > 0 and at least two
#'   full years.
#' @return List(type, k, N, start_position, Trend_Cycle, Seasonal_Irregular,
#'   Seasonal_Indices, IVE, Deseasonalized_Series, Trend_Coefficients c(a, b),
#'   Fitted_Trend).
#' @examples
#' sales <- ts(c(120, 80, 95, 150, 130, 88, 101, 162, 141, 93, 110, 175),
#'   start = c(2021, 1), frequency = 4
#' )
#' pipsa_decompose_multiplicative(sales)$Seasonal_Indices
#' @export
pipsa_decompose_multiplicative <- function(x_ts) {
  # Step 1: Period k, number of data N, values and season (1..k) of each datum
  k <- stats::frequency(x_ts)
  N <- length(x_ts)
  x_values <- as.numeric(x_ts)
  season <- as.integer(stats::cycle(x_ts))
  # Step 2: Trend-cycle = centered moving average of order k
  weights <- if (k %% 2 == 0) c(0.5, rep(1, k - 1), 0.5) / k else rep(1 / k, k)
  trend_cycle <- as.numeric(stats::filter(x_values, weights, sides = 2))
  # Step 3: Seasonal * irregular = X_t / (T*C), averaged by season
  seasonal_irregular <- x_values / trend_cycle
  raw_indices <- as.numeric(tapply(seasonal_irregular, season, mean, na.rm = TRUE))
  # Step 4: IVE: the k indices add up to k
  IVE <- raw_indices * k / sum(raw_indices)
  # Step 5: Deseasonalised series and its trend line D_t = a + b*t
  deseasonalized <- x_values / IVE[season]
  t_values <- 1:N
  b <- sum((t_values - mean(t_values)) * (deseasonalized - mean(deseasonalized))) / sum((t_values - mean(t_values))^2)
  a <- mean(deseasonalized) - b * mean(t_values)
  # Step 6: Give the calendar back to the series
  to_ts <- function(values) stats::ts(values, start = stats::start(x_ts), frequency = k)
  return(list(
    type = "multiplicative", k = k, N = N, start_position = season[1],
    Trend_Cycle = to_ts(trend_cycle), Seasonal_Irregular = to_ts(seasonal_irregular),
    Seasonal_Indices = IVE, IVE = IVE, Deseasonalized_Series = to_ts(deseasonalized),
    Trend_Coefficients = c(a = a, b = b), Fitted_Trend = to_ts(a + b * t_values)
  ))
}

#' Additive seasonal decomposition
#'
#' Decomposes a time series with the additive model X = T + E + A:
#' moving-average trend, seasonal effects, deseasonalised series and linear
#' trend.
#'
#' @section Theory & Exam Note:
#' Additive model  X_t = T + E + A  (trend-cycle T, seasonal E, accidental
#' A). Same method as the multiplicative one, with differences:
#' 1) T = centered moving average of order k (k = frequency)
#' 2) E + A = X_t - T
#' 3) raw seasonal index of each season = mean of its E + A values
#' 4) IVE = raw indices - mean(raw indices)  -> they ADD UP TO 0
#' 5) deseasonalised series D_t = X_t - IVE_season
#' 6) trend line D_t = a + b * t (t = 1..N) by least squares
#' Forecast = (a + b * t) + IVE_season  (see forecast_timeseries).
#'
#' @param x_ts Time series (`ts` object) with at least two full years.
#' @return List(type, k, N, start_position, Trend_Cycle, Seasonal_Irregular,
#'   Seasonal_Indices, IVE, Deseasonalized_Series, Trend_Coefficients c(a, b),
#'   Fitted_Trend).
#' @examples
#' sales <- ts(c(120, 80, 95, 150, 130, 88, 101, 162, 141, 93, 110, 175),
#'   start = c(2021, 1), frequency = 4
#' )
#' pipsa_decompose_additive(sales)$Seasonal_Indices
#' @export
pipsa_decompose_additive <- function(x_ts) {
  # Step 1: Period k, number of data N, values and season (1..k) of each datum
  k <- stats::frequency(x_ts)
  N <- length(x_ts)
  x_values <- as.numeric(x_ts)
  season <- as.integer(stats::cycle(x_ts))
  # Step 2: Trend-cycle = centered moving average of order k
  weights <- if (k %% 2 == 0) c(0.5, rep(1, k - 1), 0.5) / k else rep(1 / k, k)
  trend_cycle <- as.numeric(stats::filter(x_values, weights, sides = 2))
  # Step 3: Seasonal + irregular = X_t - T, averaged by season
  seasonal_irregular <- x_values - trend_cycle
  raw_indices <- as.numeric(tapply(seasonal_irregular, season, mean, na.rm = TRUE))
  # Step 4: IVE: the k indices add up to 0
  IVE <- raw_indices - mean(raw_indices)
  # Step 5: Deseasonalised series and its trend line D_t = a + b*t
  deseasonalized <- x_values - IVE[season]
  t_values <- 1:N
  b <- sum((t_values - mean(t_values)) * (deseasonalized - mean(deseasonalized))) / sum((t_values - mean(t_values))^2)
  a <- mean(deseasonalized) - b * mean(t_values)
  # Step 6: Give the calendar back to the series
  to_ts <- function(values) stats::ts(values, start = stats::start(x_ts), frequency = k)
  return(list(
    type = "additive", k = k, N = N, start_position = season[1],
    Trend_Cycle = to_ts(trend_cycle), Seasonal_Irregular = to_ts(seasonal_irregular),
    Seasonal_Indices = IVE, IVE = IVE, Deseasonalized_Series = to_ts(deseasonalized),
    Trend_Coefficients = c(a = a, b = b), Fitted_Trend = to_ts(a + b * t_values)
  ))
}

#' Forecast from a seasonal decomposition
#'
#' Forecasts future periods by extending the linear trend and applying the
#' seasonal index (or effect) of each season.
#'
#' @section Theory & Exam Note:
#' Extends the trend line D_t = a + b * t to t = N+1, N+2, ... and puts the
#' seasonality back:
#' multiplicative:  forecast_t = (a + b * t) * IVE_season(t)
#' additive      :  forecast_t = (a + b * t) + IVE_season(t)
#' season(t) = position inside the year of time t (the series does not
#' have to start in season 1).
#' Dependencies: a decomposition object (it is the input).
#'
#' @param decomp_obj Result of `pipsa_decompose_multiplicative()` or
#'   `pipsa_decompose_additive()`.
#' @param periods_future Number of future periods to forecast.
#' @return Data.frame with t, Trend, Seasonal_Index, Forecast.
#' @examples
#' sales <- ts(c(120, 80, 95, 150, 130, 88, 101, 162, 141, 93, 110, 175),
#'   start = c(2021, 1), frequency = 4
#' )
#' decomp <- pipsa_decompose_multiplicative(sales)
#' pipsa_forecast_timeseries(decomp, 4)
#' @export
pipsa_forecast_timeseries <- function(decomp_obj, periods_future) {
  # Step 1: Future times N+1, N+2, ...
  future_t <- decomp_obj$N + 1:periods_future
  # Step 2: Trend line a + b*t
  future_trend <- decomp_obj$Trend_Coefficients[["a"]] + decomp_obj$Trend_Coefficients[["b"]] * future_t
  # Step 3: Season of each future time and its index IVE
  future_season <- (decomp_obj$start_position - 1 + future_t - 1) %% decomp_obj$k + 1
  future_ive <- unname(decomp_obj$IVE[future_season])
  # Step 4: Put the seasonality back
  if (decomp_obj$type == "multiplicative") forecast_values <- future_trend * future_ive else forecast_values <- future_trend + future_ive
  return(data.frame(t = future_t, Trend = future_trend, Seasonal_Index = future_ive, Forecast = forecast_values))
}

#' Simple index numbers
#'
#' Computes the simple index of each period relative to a base period
#' (base = 100 by default).
#'
#' @section Theory & Exam Note:
#' Simple index number: value of each period relative to the BASE period:
#' I_t = X_t / X_base * 100
#' The base period always has index 100. I_t = 125 means +25% with
#' respect to the base.
#'
#' @param x Values of the series, in time order.
#' @param base_index Position of the base period in `x` (default 1, the first
#'   one).
#' @param base Value of the index in the base period (default 100).
#' @return A vector with the index of every period.
#' @examples
#' pipsa_simple_index(c(80, 100, 120), base_index = 2)
#' @export
pipsa_simple_index <- function(x, base_index = 1, base = 100) {
  # Step 1: I_t = X_t / X_base * 100
  index_values <- as.numeric(x) / x[base_index] * base
  return(index_values)
}
