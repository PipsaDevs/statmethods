# Shared helpers (pipsa_print, plotting, model helpers) live in R/utils.R

#' Quantile
#'
#' Calculates the quantile of a numeric vector
#'
#' @param x The vector with raw numeric values
#' @param y The desired quantile(s), either in percentage or in decimal
#'   format; a vector gives several quantiles at once
#' @param ni Optional absolute frequencies n_i of each value in `x` (non-negative
#'   integers); each value is then counted `ni` times.
#' @return The quantile y of x
#' @examples
#' pipsa_quantile(c(1, 1, 2, 5, -54, 9, 67), 0.25)
#' pipsa_quantile(c(1, 1, 2, 5, -54, 9, 67), c(25, 50, 75))
#' pipsa_quantile(c(1, 2, 3), 0.5, ni = c(5, 1, 1)) # 1
#' @export
pipsa_quantile <- function(x, y, ni = NULL) {
  if (!is.null(ni)) x <- rep(x, ni)
  y <- ifelse(y > 1, y / 100, y)

  quantile(x, y, type = 2)
}

#' Percentile
#'
#' Alias function of the quantile function
#' @export
pipsa_percentile <- function(x, y) {
  # alias function
  pipsa_quantile(x, y)
}

#' Quartile
#'
#' Calculates the quartile of a numeric vector
#'
#' @param x The vector with raw numeric values
#' @param y The desired quartile in 1:4
#' @return The quartile y of x
#' @examples
#' pipsa_quartile(c(1, 1, 2, 5, -54, 9, 67), 1)
#' @export
pipsa_quartile <- function(x, y) {
  if (!y %in% 1:4) {
    print("That quartile value doesn't exist! Setting it to zero...")
    y <- 0
  }
  y <- y / 4
  pipsa_quantile(x, y)
}

#' Decile
#'
#' Calculates the decile of a numeric vector
#'
#' @param x The vector with raw numeric values
#' @param y The desired decile
#' @return The decile y of x
#' @examples
#' pipsa_decile(c(1, 1, 2, 5, -54, 9, 67), 4)
#' @export
pipsa_decile <- function(x, y) {
  pipsa_quantile(x, y / 10)
}

#' Absolute frequency
#'
#' Computes the absolute frequency table of a vector with straight raw values
#'
#' @param x A vector of values.
#' @return A frequency table (`table` object) with counts of each unique value.
#' @examples
#' res <- pipsa_absolute_freq(c(1, 2, 2, 3, 3, 3, 4))
#' res == c(1, 2, 3, 1) # TRUE
#' @export
pipsa_absolute_freq <- function(x) table(x)

#' Statistical mode
#'
#' Computes the mode (most frequent value) of a numeric sample.
#'
#' @param x A numeric vector.
#' @param ni Optional absolute frequencies n_i of each value in `x` (non-negative
#'   integers); each value is then counted `ni` times.
#' @param all Logical; if `TRUE`, return every mode when several values share
#'   the highest frequency (default `FALSE`: only the smallest one).
#' @return The mode of the vector provided
#' @examples
#' pipsa_stat_mode(c(1, 2, 2, 3, 3, 4))
#' pipsa_stat_mode(c(1, 2, 2, 3, 3, 4), all = TRUE) # 2 3
#' pipsa_stat_mode(c(1, 2, 3), ni = c(4, 9, 2)) # 2
#' @export
pipsa_stat_mode <- function(x, ni = NULL, all = FALSE) {
  if (!is.null(ni)) x <- rep(x, ni)
  tbl <- pipsa_absolute_freq(x)
  if (all) {
    return(as.numeric(names(tbl)[tbl == max(tbl)]))
  }
  as.numeric(names(tbl)[which.max(tbl)])
}

#' Interquartile range
#'
#' Computes the Interquartile Range of a given array
#'
#' @param x A vector of values
#' @param ni Optional absolute frequencies n_i of each value in `x` (non-negative
#'   integers); each value is then counted `ni` times.
#' @return The Interquartile Range of said array
#' @examples
#' pipsa_iqr(c(1, 2, 3, 4, 5))
#' pipsa_iqr(c(1, 2, 3), ni = c(2, 5, 3))
#' @export
pipsa_iqr <- function(x, ni = NULL) {
  if (!is.null(ni)) x <- rep(x, ni)
  q <- quantile(x, c(0.25, 0.75), type = 2)
  iqr <- q[2] - q[1]
  iqr
}

#' Absolute frequency of a number
#'
#' Counts how many times a specific value appears in a sample.
#'
#' @param x A vector of values.
#' @param y The specific value to count.
#' @return An integer representing the count of `y` in `x`.
#' @examples
#' pipsa_absolute_freq_of_number(c(1, 2, 2, 3, 4), 2)
#' @export
pipsa_absolute_freq_of_number <- function(x, y) {
  length(which(x == y))
}

#' Relative frequency
#'
#' Computes the relative frequency distribution (f_i = n_i / N) of a sample.
#'
#' @param x A vector of values.
#' @return A frequency table (`table` object) of proportions summing to 1.
#' @examples
#' pipsa_relative_freq(c(1, 2, 2, 3, 4))
#' @export
pipsa_relative_freq <- function(x) prop.table(table(x))

#' Relative frequency of a specific number
#'
#' Computes the relative frequency proportion
#' (f_i = n_i / N) of a specific value.
#'
#' @param x A vector of values.
#' @param y The specific value whose relative frequency is to be found.
#' @return A numeric proportion between 0 and 1.
#' @examples
#' pipsa_relative_freq_of_number(c(1, 2, 2, 3, 4), 2)
#' @export
pipsa_relative_freq_of_number <- function(x, y) {
  table <- prop.table(table(x))
  as.numeric(table)[which(names(table) == y)]
}

#' Cumulative absolute frequency
#'
#' Computes cumulative absolute frequencies (N_i = sum_{j<=i} n_j).
#'
#' @param x A vector of values.
#' @return A cumulative sum vector of counts.
#' @examples
#' pipsa_cum_absolute_freq(c(1, 2, 2, 3, 4))
#' @export
pipsa_cum_absolute_freq <- function(x) cumsum(table(x))

#' Cumulative relative frequency
#'
#' Computes cumulative relative frequencies (F_i = N_i / N).
#'
#' @param x A vector of values.
#' @return A cumulative sum vector of proportions ending at 1.
#' @examples
#' pipsa_cum_relative_freq(c(1, 2, 2, 3, 4))
#' @export
pipsa_cum_relative_freq <- function(x) cumsum(prop.table(table(x)))

# Position measures are all covered by R
# Dispersion measures

#' Mean deviation w.r.t. a point
#'
#' Computes the mean absolute deviation
#' of a sample with respect to a point p
#' (defaults to the mean).
#'
#' @param x A numeric vector.
#' @param p A reference numeric value (defaults to mean(x)).
#' @return The mean absolute deviation.
#' @examples
#' pipsa_mean_deviation(c(1, 2, 3, 4, 5))
#' @export
pipsa_mean_deviation <- function(x, p = mean(x)) {
  mean(abs(x - p))
}

#' Mean Squared Error
#'
#' Computes the mean squared error
#' of a sample with respect to a point p
#' (defaults to the mean).
#'
#' @param x A numeric vector.
#' @param p A reference numeric value (defaults to mean(x)).
#' @return The mean squared error.
#' @examples
#' pipsa_mse(c(1, 2, 3, 4, 5))
#' @export
pipsa_mse <- function(x, p = mean(x)) {
  mean((x - p)^2)
}

#' Population Variance
#'
#' Computes the population variance (divided by N, not quasi-variance N-1).
#'
#' @param x A numeric vector.
#' @param ni Optional absolute frequencies n_i of each value in `x` (non-negative
#'   integers); each value is then counted `ni` times.
#' @return The population variance.
#' @examples
#' pipsa_variance(c(1, 2, 3, 4, 5))
#' pipsa_variance(c(0, 1, 2), ni = c(3, 5, 2))
#' @export
pipsa_variance <- function(x, ni = NULL) {
  if (!is.null(ni)) x <- rep(x, ni)
  mean((x - mean(x))^2)
}

#' Population Standard Deviation
#'
#' Computes the population standard deviation (sqrt of population variance).
#'
#' @param x A numeric vector.
#' @param ni Optional absolute frequencies n_i of each value in `x` (non-negative
#'   integers); each value is then counted `ni` times.
#' @return The population standard deviation.
#' @examples
#' pipsa_std_deviation(c(1, 2, 3, 4, 5))
#' pipsa_std_deviation(c(0, 1, 2), ni = c(3, 5, 2))
#' @export
pipsa_std_deviation <- function(x, ni = NULL) {
  if (!is.null(ni)) x <- rep(x, ni)
  sqrt(pipsa_variance(x))
}

#' Standardized variable
#'
#' Transforms data into standardized values: z = (x - mean) / std_dev.
#'
#' @param x A numeric vector.
#' @return A numeric vector of standardized z-scores.
#' @examples
#' pipsa_std_variable(c(10, 20, 30, 40, 50))
#' @export
pipsa_std_variable <- function(x) {
  (x - mean(x)) / pipsa_std_deviation(x)
}

#' Coefficient of variation
#'
#' Computes the Pearson coefficient of variation: cv = std_dev / |mean|.
#'
#' @param x A numeric vector.
#' @param ni Optional absolute frequencies n_i of each value in `x` (non-negative
#'   integers); each value is then counted `ni` times.
#' @return The coefficient of variation.
#' @examples
#' pipsa_cv(c(10, 20, 30, 40, 50))
#' pipsa_cv(c(10, 20, 30), ni = c(1, 4, 2))
#' @export
pipsa_cv <- function(x, ni = NULL) {
  if (!is.null(ni)) x <- rep(x, ni)
  pipsa_std_deviation(x) / abs(mean(x))
}

# Moments & Shape measures

#' Moment of order r w.r.t. constant c
#'
#' Computes the sample moment of order
#' r with respect to constant c: mean((x - c)^r).
#'
#' @param x A numeric vector.
#' @param r Integer order of the moment; a vector gives several orders at once.
#' @param c Reference numeric constant.
#' @param ni Optional absolute frequencies n_i of each value in `x` (non-negative
#'   integers); each value is then counted `ni` times.
#' @return The moment value (one per order in `r`).
#' @examples
#' pipsa_moment(c(1, 2, 3, 4, 5), r = 2, c = 0)
#' pipsa_moment(c(1, 2, 3, 4, 5), r = 1:4, c = 0)
#' @export
pipsa_moment <- function(x, r, c, ni = NULL) {
  if (!is.null(ni)) x <- rep(x, ni)
  if (length(r) > 1) {
    return(sapply(r, function(k) mean((x - c)^k)))
  }
  mean((x - c)^r)
}

#' Ordinary moment
#'
#' Computes the ordinary moment of order r (w.r.t. origin 0): a_r = mean(x^r).
#'
#' @param x A numeric vector.
#' @param r Integer order of the moment; a vector gives several orders at once.
#' @param ni Optional absolute frequencies n_i of each value in `x` (non-negative
#'   integers); each value is then counted `ni` times.
#' @return The ordinary moment value (one per order in `r`).
#' @examples
#' pipsa_ord_moment(c(1, 2, 3, 4, 5), r = 2)
#' pipsa_ord_moment(c(0, 1, 2), r = 1:4, ni = c(3, 5, 2))
#' @export
pipsa_ord_moment <- function(x, r, ni = NULL) pipsa_moment(x, r, 0, ni)

#' Central moment
#'
#' Computes the central moment of order r
#'  (w.r.t. the mean): m_r = mean((x - mean)^r).
#'
#' @param x A numeric vector.
#' @param r Integer order of the moment; a vector gives several orders at once.
#' @param ni Optional absolute frequencies n_i of each value in `x` (non-negative
#'   integers); each value is then counted `ni` times.
#' @return The central moment value (one per order in `r`).
#' @examples
#' pipsa_cnt_moment(c(1, 2, 3, 4, 5), r = 2)
#' pipsa_cnt_moment(c(0, 1, 2), r = 2:4, ni = c(3, 5, 2))
#' @export
pipsa_cnt_moment <- function(x, r, ni = NULL) {
  if (!is.null(ni)) x <- rep(x, ni)
  pipsa_moment(x, r, mean(x))
}

#' Pearson's skewness coefficient
#'
#' Computes Pearson's mode skewness coefficient: (mean - mode) / std_deviation.
#'
#' @param x A numeric vector.
#' @param interpretation Set to FALSE by default,
#' set to TRUE if you want the interpretation of the value
#' you want to print the type of skewness
#' @return The Pearson skewness coefficient.
#' @examples
#' pipsa_p_skewness(c(1, 2, 2, 3, 4))
#' @export
pipsa_p_skewness <- function(x, interpretation = FALSE) {
  skewness <- (mean(x) - pipsa_stat_mode(x)) / pipsa_std_deviation(x)

  if (interpretation == TRUE) {
    if (skewness > 0) {
      pipsa_print(skewness, "> 0, RIGHT / POSITIVE SKEW", 5, TRUE)
    } else if (skewness == 0) {
      pipsa_print(skewness, "= 0, SYMMETRIC", 5, TRUE)
    } else {
      pipsa_print(skewness, "< 0, LEFT / NEGATIVE SKEW", 5, TRUE)
    }
  }
  skewness
}

#' Fisher's skewness coefficient
#'
#' Computes Fisher's skewness coefficient: m_3 / (std_dev^3).
#'
#' @param x A numeric vector.
#' @param interpretation Set to FALSE by default,
#' set to TRUE if you want the interpretation of the value
#' @param ni Optional absolute frequencies n_i of each value in `x` (non-negative
#'   integers); each value is then counted `ni` times.
#' @return The Fisher skewness coefficient.
#' @examples
#' pipsa_f_skewness(c(1, 2, 3, 4, 5))
#' pipsa_f_skewness(c(0, 1, 2), ni = c(6, 3, 1))
#' @export
pipsa_f_skewness <- function(x, interpretation = FALSE, ni = NULL) {
  if (!is.null(ni)) x <- rep(x, ni)
  skewness <- pipsa_cnt_moment(x, 3) / (pipsa_std_deviation(x)^3)

  if (interpretation == TRUE) {
    if (skewness > 0) {
      pipsa_print(skewness, "> 0, RIGHT / POSITIVE SKEW", 5, TRUE)
    } else if (skewness == 0) {
      pipsa_print(skewness, "= 0, SYMMETRIC", 5, TRUE)
    } else {
      pipsa_print(skewness, "< 0, LEFT / NEGATIVE SKEW", 5, TRUE)
    }
  }
  skewness
}

#' Fisher's kurtosis coefficient
#'
#' Computes Fisher's excess kurtosis: (m_4 / (std_dev^4)) - 3. Mesokurtic = 0.
#'
#' @param x A numeric vector.
#' @param interpretation Set to FALSE by default, set to TRUE to also print
#'   whether the distribution is leptokurtic, mesokurtic or platykurtic.
#' @param ni Optional absolute frequencies n_i of each value in `x` (non-negative
#'   integers); each value is then counted `ni` times.
#' @return The excess kurtosis value.
#' @examples
#' pipsa_kurtosis(c(1, 2, 3, 4, 5))
#' pipsa_kurtosis(c(0, 1, 2), ni = c(2, 6, 2))
#' @export
pipsa_kurtosis <- function(x, interpretation = FALSE, ni = NULL) {
  if (!is.null(ni)) x <- rep(x, ni)
  g <- (pipsa_cnt_moment(x, 4) / (pipsa_std_deviation(x)^4)) - 3
  if (interpretation == TRUE) {
    if (g > 0) {
      pipsa_print(g, "> 0, LEPTOKURTIC / MORE PEAKED THAN NORMAL", 5, TRUE)
    } else if (g == 0) {
      pipsa_print(g, "= 0, MESOKURTIC / SAME PEAKEDNESS AS THE NORMAL", 5, TRUE)
    } else {
      pipsa_print(g, "< 0, PLATYKURTIC / LESS PEAKED THAN NORMAL", 5, TRUE)
    }
  }
  g
}

#' Detect Moderate and Extreme Outliers using Interquartile Range
#'
#' @param x A numeric vector of observations.
#' @param ni Optional absolute frequencies n_i of each value in `x` (non-negative
#'   integers); each value is then counted `ni` times.
#' @param exclusive Logical; if `TRUE`, `moderate_outliers` only holds values
#'   between the 1.5*IQR and 3*IQR fences, as in the course definition. The
#'   default `FALSE` also lists the extreme outliers there.
#' @return A list containing moderate and extreme outliers.
#' @examples
#' pipsa_detect_outliers(c(1, 2, 3, 4, 5, 100, 200))
#' pipsa_detect_outliers(c(1:8, 17, 40), exclusive = TRUE) # 17 moderate, 40 extreme
#' @export
pipsa_detect_outliers <- function(x, ni = NULL, exclusive = FALSE) {
  if (!is.null(ni)) x <- rep(x, ni)
  q1 <- pipsa_quantile(x, 0.25)
  q3 <- pipsa_quantile(x, 0.75)
  iqr <- q3 - q1

  mod_lower <- q1 - 1.5 * iqr
  mod_upper <- q3 + 1.5 * iqr
  ext_lower <- q1 - 3.0 * iqr
  ext_upper <- q3 + 3.0 * iqr

  mod_outliers <- x[x < mod_lower | x > mod_upper]
  ext_outliers <- x[x < ext_lower | x > ext_upper]
  if (exclusive) {
    mod_outliers <- mod_outliers[!(mod_outliers %in% ext_outliers)]
  }

  list(
    iqr = iqr,
    moderate_bounds = c(lower = mod_lower, upper = mod_upper),
    extreme_bounds = c(lower = ext_lower, upper = ext_upper),
    moderate_outliers = mod_outliers,
    extreme_outliers = ext_outliers
  )
}

#' Root mean square (rms)
#'
#' Computes the root mean square AKA the quadratic mean
#'
#' @param x Raw data vector
#' @param ni Optional absolute frequencies n_i of each value in `x` (non-negative
#'   integers); each value is then counted `ni` times.
#' @return The root mean square, sqrt(mean(x^2)).
#' @examples
#' pipsa_rms(c(2, 0, 0, 4, 6, 9, 6, 7, 6, 6, 1))
#' pipsa_rms(c(0, 2, 4), ni = c(1, 3, 2))
#' @export
pipsa_rms <- function(x, ni = NULL) {
  if (!is.null(ni)) x <- rep(x, ni)
  sqrt(mean(x^2))
}


#' Quantile on continuous case
#'
#' Calculates the quantile on the continuous case
#' NOTE: For the discrete (normal) case, use R's built-in quantile() function
#'
#' @param c A value between 0 and 1
#' @param N Size of the array
#' @param L Lower limit of the interval
#' @param N_prev The value in the cumulative absolute
#' frequencies such that N_prev <= cN
#' @param ni Absolute frequency of the interval
#' @param ai Interval width
#'
#' @export
pipsa_quantile_continuous <- function(c, N, L, N_prev, ni, ai) {
  L + ((c * N - N_prev) / ni) * ai
}

#' Generate vector from data and frequencies
#'
#' Generates a vector with given data and frequencies
#' @param x Vector of values
#' @param n Vector of frequencies
#' @return A vector with each value of x
#' repeating by its respective y frequencies
#' @examples
#' pipsa_generate_vector_with_frequencies(c(1, 2, 3), c(4, 5, 6))
#' @export
pipsa_generate_vector_with_frequencies <- function(x, n) {
  res <- c()

  index <- 1

  for (i in seq_along(n)) {
    for (j in 1:n[i]) {
      res <- c(res, x[i])
      index <- index + 1
    }
  }

  res
}

#' Vector info
#'
#' Prints a lot of useful information from an
#' array to the screen (and also returns info)
#'
#' @param x A numeric vector
#' @param print Boolean to determine whether or not to print info to the screen. Default is True
#' @return A list with the mean, median, mode,
#' iqr, variance, standard deviation, coefficient of variation,
#' skewness, kurtosis, and outliers
#' @examples
#' pipsa_vector_info(c(1, 2, 3, 4, 5))
#' @export
pipsa_vector_info <- function(x, print = TRUE) {
  outliers <- pipsa_detect_outliers(x)

  if (print) {
    pipsa_print(mean(x), "Mean: ")
    pipsa_print(median(x), "Median: ")
    pipsa_print(pipsa_stat_mode(x), "Mode: ")
    pipsa_print(pipsa_iqr(x), "IQR: ")
    pipsa_print(pipsa_variance(x), "Variance: ")
    pipsa_print(pipsa_std_deviation(x), "Standard Deviation: ")
    pipsa_print(pipsa_cv(x), "Coefficient of Variation: ")
    pipsa_print(pipsa_f_skewness(x, TRUE), "Skewness: ")
    pipsa_print(pipsa_kurtosis(x, TRUE), "Kurtosis: ")

    print("Moderate Outlier Bounds:")
    pipsa_print(outliers$moderate_bounds)

    print("Extreme Outlier Bounds:")
    pipsa_print(outliers$extreme_bounds)

    if (length(outliers$moderate_outliers) > 0) {
      print("Moderate outliers:")
      pipsa_print(outliers$moderate_outliers)
    }

    if (length(outliers$extreme_outliers) > 0) {
      print("Extreme outliers:")
      pipsa_print(outliers$extreme_outliers)
    }
  }

  list(
    mean = mean(x),
    median = median(x),
    mode = pipsa_stat_mode(x),
    iqr = pipsa_iqr(x),
    variance = pipsa_variance(x),
    std_deviation = pipsa_std_deviation(x),
    cv = pipsa_cv(x),
    skewness = pipsa_f_skewness(x),
    kurtosis = pipsa_kurtosis(x),
    outliers = outliers
  )
}

#' Frequency Distribution from histogram
#'
#' Creates a frequency distribution board with info
#'
#' @param breaks Vector with each of the "cuts" in the x axis
#' @param heights Vector with each of the heigths as shown in the y axis
#' @param barplot Plots the bar to check if the inputs are correct
#' @return data.Frame with the frequency distribution
#' @examples
#' pipsa_freq_distribution_from_histogram(c(0, 10, 50, 100), c(3.22, 1.34, 0.41))
#' @export
pipsa_freq_distribution_from_histogram <- function(breaks, heights, barplot) {
  widths <- diff(breaks)

  frequencies <- widths * heights

  intervals <- c()
  for (i in 2:length(breaks)) {
    new <- paste("[", breaks[i - 1], ", ", breaks[i], ")")
    intervals <- c(intervals, new)
  }

  print(intervals)

  data.frame(
    Interval = intervals,
    Width = widths,
    Height = heights,
    Frequency = frequencies
  )
}
