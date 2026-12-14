# Shared helpers (pipsa_print, plotting, model helpers) live in R/utils.R

#' Quantile
#'
#' Calculates the quantile of a numeric vector
#'
#' @param x The vector with raw numeric values
#' @param y The desired quantile(s), either in percentage or in decimal
#'   format; a vector gives several quantiles at once
#' @param ni Optional absolute frequencies n_i of each value in `x`
#'   (non-negative integers); each value is then counted `ni` times.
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
#'
#' @param x The vector with raw numeric values
#' @param y The desired percentile, in percentage (e.g. 90) or decimal format
#' @param ni Optional absolute frequencies n_i of each value in `x`
#'   (non-negative integers); each value is then counted `ni` times.
#' @return The percentile y of x
#' @examples
#' pipsa_percentile(c(1, 1, 2, 5, -54, 9, 67), 90)
#' pipsa_percentile(c(1, 2, 3), 50, ni = c(5, 1, 1)) # 1
#' @export
pipsa_percentile <- function(x, y, ni = NULL) {
  # alias function
  pipsa_quantile(x, y, ni)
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
#' @param ni Optional absolute frequencies n_i of each value in `x`
#'   (non-negative integers); each value is then counted `ni` times.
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
#' @param ni Optional absolute frequencies n_i of each value in `x`
#'   (non-negative integers); each value is then counted `ni` times.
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
#' (defaults to the mean): the moment of order 2 w.r.t. p.
#' With the default p it equals the population variance.
#'
#' @param x A numeric vector.
#' @param p A reference numeric value (defaults to mean(x)).
#' @return The mean squared error.
#' @examples
#' pipsa_mse(c(1, 2, 3, 4, 5))
#' @export
pipsa_mse <- function(x, p = mean(x)) {
  pipsa_moment(x, 2, p)
}

#' Population Variance
#'
#' Computes the population variance (divided by N, not quasi-variance N-1).
#'
#' @param x A numeric vector.
#' @param ni Optional absolute frequencies n_i of each value in `x`
#'   (non-negative integers); each value is then counted `ni` times.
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
#' @param ni Optional absolute frequencies n_i of each value in `x`
#'   (non-negative integers); each value is then counted `ni` times.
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
#' @param ni Optional absolute frequencies n_i of each value in `x`
#'   (non-negative integers); each value is then counted `ni` times.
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
#' @param ni Optional absolute frequencies n_i of each value in `x`
#'   (non-negative integers); each value is then counted `ni` times.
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
#' @param ni Optional absolute frequencies n_i of each value in `x`
#'   (non-negative integers); each value is then counted `ni` times.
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
#' @param ni Optional absolute frequencies n_i of each value in `x`
#'   (non-negative integers); each value is then counted `ni` times.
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
#' @param ni Optional absolute frequencies n_i of each value in `x`
#'   (non-negative integers); each value is then counted `ni` times.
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
#' @param ni Optional absolute frequencies n_i of each value in `x`
#'   (non-negative integers); each value is then counted `ni` times.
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
#' @param ni Optional absolute frequencies n_i of each value in `x`
#'   (non-negative integers); each value is then counted `ni` times.
#' @param exclusive Logical; if `TRUE`, `moderate_outliers` only holds values
#'   between the 1.5 * IQR and 3 * IQR fences, as in the course definition. The
#'   default `FALSE` also lists the extreme outliers there.
#' @return A list containing moderate and extreme outliers.
#' @examples
#' pipsa_detect_outliers(c(1, 2, 3, 4, 5, 100, 200))
#' # 17 is a moderate outlier and 40 an extreme one
#' pipsa_detect_outliers(c(1:8, 17, 40), exclusive = TRUE)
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
#' Computes the root mean square AKA the quadratic mean: the square root of
#' the ordinary moment of order 2.
#'
#' @param x Numeric vector of raw data, or the distinct values if `ni` is given
#' @param ni Optional absolute frequencies n_i of each value in `x`
#'   (non-negative integers); each value is then counted `ni` times.
#' @return The root mean square, sqrt(mean(x^2)).
#' @examples
#' pipsa_rms(c(2, 0, 0, 4, 6, 9, 6, 7, 6, 6, 1))
#' pipsa_rms(c(0, 2, 4), ni = c(1, 3, 2))
#' @export
pipsa_rms <- function(x, ni = NULL) {
  sqrt(pipsa_ord_moment(x, 2, ni))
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
#' @param ai Width a_i of the quantile class.
#' @return The quantile value, L + ((c * N - N_prev) / ni) * ai.
#' @examples
#' # 25% quantile of the classes [0,10) [10,20) [20,40) with n_i = 5, 8, 7:
#' # N = 20, c*N = 5, the class is [10, 20), N_prev = 5
#' pipsa_quantile_continuous(0.25, N = 20, L = 10, N_prev = 5, ni = 8, ai = 10)
#' @export
pipsa_quantile_continuous <- function(c, N, L, N_prev, ni, ai) {
  L + ((c * N - N_prev) / ni) * ai
}

#' Generate vector from data and frequencies
#'
#' Generates a vector with given data and frequencies (same as `rep(x, n)`)
#' @param x Vector of values
#' @param n Vector of frequencies (non-negative integers; a value with
#'   frequency 0 does not appear)
#' @return A vector with each value of x
#' repeating by its respective n frequencies
#' @examples
#' pipsa_generate_vector_with_frequencies(c(1, 2, 3), c(4, 5, 6))
#' pipsa_generate_vector_with_frequencies(c(1, 2, 3), c(1, 0, 2)) # 1 3 3
#' @export
pipsa_generate_vector_with_frequencies <- function(x, n) {
  rep(x, n)
}

#' Vector info
#'
#' Prints a lot of useful information from an
#' array to the screen (and also returns info)
#'
#' @param x A numeric vector
#' @param print Boolean to determine whether or not to print info to the screen.
#'   Default is True
#' @return A list with the mean, median, mode,
#' iqr, variance, standard deviation, coefficient of variation,
#' skewness, kurtosis, and outliers
#' @examples
#' pipsa_vector_info(c(1, 2, 3, 4, 5))
#' @section All-in-one:
#' Gives in one call the results of [pipsa_stat_mode()], [pipsa_iqr()],
#' [pipsa_variance()], [pipsa_std_deviation()], [pipsa_cv()],
#' [pipsa_f_skewness()], [pipsa_kurtosis()] and [pipsa_detect_outliers()].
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

#' Frequency Distribution from histogram (deprecated)
#'
#' Deprecated: use [pipsa_reconstruct_histogram()] instead, with
#' `a_i = diff(breaks)`. It computes the same frequencies n_i = h_i * a_i and
#' also gives f_i, N_i, F_i (and can rescale to a total N).
#'
#' Creates a frequency distribution board with info
#'
#' @param breaks Vector with each of the "cuts" in the x axis
#' @param heights Vector with each of the heigths as shown in the y axis
#' @param barplot Not used; kept so that old calls still work.
#' @return data.Frame with the frequency distribution
#' @examples
#' pipsa_freq_distribution_from_histogram(c(0, 10, 50, 100), c(3.22, 1.34, 0.41))
#' # Use instead:
#' pipsa_reconstruct_histogram(c(3.22, 1.34, 0.41), diff(c(0, 10, 50, 100)))
#' @export
pipsa_freq_distribution_from_histogram <- function(breaks, heights,
                                                   barplot = NULL) {
  .Deprecated("pipsa_reconstruct_histogram")
  k <- length(breaks)
  intervals <- paste("[", breaks[-k], ", ", breaks[-1], ")")
  print(intervals)

  hist_table <- pipsa_reconstruct_histogram(heights, diff(breaks))
  data.frame(
    Interval = intervals,
    Width = hist_table$a_i,
    Height = hist_table$h_i,
    Frequency = hist_table$n_i
  )
}


### FREQUENCY TABLES, GROUPED DATA & DEDUCTION SOLVERS

#' Frequency table
#'
#' Builds the frequency table of a discrete variable: absolute (n_i),
#' relative (f_i) and cumulative (N_i, F_i) frequencies of each value.
#'
#' @section Theory & Exam Note:
#' One row per different value x_i:
#' n_i = absolute frequency          f_i = n_i / N
#' N_i = n_1 + ... + n_i             F_i = N_i / N
#' with N = sum(n_i). The last N_i is N and the last F_i is 1.
#'
#' @param x Numeric vector of raw data, or the distinct values x_i if `ni` is
#'   given.
#' @param ni Optional absolute frequencies n_i of each value in `x`.
#' @return Data.frame with columns x_i, n_i, f_i, N_i, F_i.
#' @examples
#' pipsa_freq_table(c(2, 1, 3, 2, 2, 1))
#' pipsa_freq_table(c(0, 1, 2), ni = c(4, 5, 1))
#' @section All-in-one:
#' Its columns are the results of [pipsa_absolute_freq()],
#' [pipsa_relative_freq()], [pipsa_cum_absolute_freq()] and
#' [pipsa_cum_relative_freq()].
#' @export
pipsa_freq_table <- function(x, ni = NULL) {
  # Step 1: Values x_i and absolute frequencies n_i (sorted by x_i)
  if (is.null(ni)) {
    values <- sort(unique(x))
    ni <- tabulate(match(x, values))
  } else {
    values <- x[order(x)]
    ni <- ni[order(x)]
  }
  # Step 2: Relative and cumulative frequencies
  N <- sum(ni)
  fi <- ni / N
  Ni <- cumsum(ni)
  Fi <- Ni / N
  # Step 3: Put everything in a table
  table_result <- data.frame(x_i = values, n_i = ni, f_i = fi, N_i = Ni, F_i = Fi)
  return(table_result)
}

#' Frequency table of grouped data
#'
#' Builds the frequency table of data grouped in classes, with class marks,
#' widths a_i and histogram heights h_i = n_i / a_i.
#'
#' @section Theory & Exam Note:
#' Data grouped in classes \[L_(i-1), L_i):
#' class mark  x_i = (L_(i-1) + L_i) / 2
#' width       a_i = L_i - L_(i-1)
#' height      h_i = n_i / a_i      (histogram density, area = n_i)
#' f_i = n_i / N,  N_i = cumulative n_i,  F_i = N_i / N
#'
#' @param L_inf Numeric vector of lower class limits L_(i-1).
#' @param L_sup Numeric vector of upper class limits L_i.
#' @param ni Absolute frequency n_i of each class.
#' @return Data.frame with L_inf, L_sup, x_i, n_i, f_i, N_i, F_i, a_i, h_i.
#' @examples
#' L_inf <- c(0, 10, 20)
#' L_sup <- c(10, 20, 40)
#' ni <- c(5, 8, 7)
#' pipsa_freq_table_intervals(L_inf, L_sup, ni)
#' @export
pipsa_freq_table_intervals <- function(L_inf, L_sup, ni) {
  # Step 1: Class marks, widths and total N
  class_marks <- (L_inf + L_sup) / 2
  widths <- L_sup - L_inf
  N <- sum(ni)
  # Step 2: Relative and cumulative frequencies
  fi <- ni / N
  Ni <- cumsum(ni)
  Fi <- Ni / N
  # Step 3: Histogram heights h_i = n_i / a_i
  heights <- ni / widths
  table_result <- data.frame(
    L_inf = L_inf, L_sup = L_sup, x_i = class_marks, n_i = ni,
    f_i = fi, N_i = Ni, F_i = Fi, a_i = widths, h_i = heights
  )
  return(table_result)
}

#' Arithmetic mean
#'
#' Computes the arithmetic mean of raw data or of a frequency table.
#'
#' @section Theory & Exam Note:
#' Arithmetic mean = centre of gravity of the data:
#' mean = sum(n_i * x_i) / N        (N = sum(n_i))
#' For grouped data use the class marks as x_i.
#'
#' @param x Numeric vector of raw data, or the distinct values x_i if `ni` is
#'   given.
#' @param ni Optional absolute frequencies n_i of each value in `x`.
#' @return One number: the mean.
#' @examples
#' pipsa_mean(c(2, 4, 4, 5, 7))
#' pipsa_mean(c(0, 1, 2), ni = c(4, 5, 1))
#' @export
pipsa_mean <- function(x, ni = NULL) {
  # Step 1: Values x_i and frequencies n_i
  if (is.null(ni)) {
    values <- sort(unique(x))
    ni <- tabulate(match(x, values))
  } else {
    values <- x
  }
  # Step 2: Total number of data N
  N <- sum(ni)
  # Step 3: Mean = sum(n_i * x_i) / N
  mean_x <- sum(ni * values) / N
  return(mean_x)
}

#' Median
#'
#' Computes the median of raw data or of a frequency table, using the
#' course rule for discrete data (quantile type 2).
#'
#' @section Theory & Exam Note:
#' Median = quantile of order p = 0.5 with the UMA rule  c*N = E + D
#' (see pipsa_quantile): D > 0 -> x_(E+1);  D = 0 -> (x_E + x_(E+1))/2.
#' R's median() gives the same for raw data, but use this for tables.
#' Dependencies: pipsa_quantile().
#'
#' @param x Numeric vector of raw data, or the distinct values x_i if `ni` is
#'   given.
#' @param ni Optional absolute frequencies n_i of each value in `x`.
#' @return One number: the median.
#' @examples
#' pipsa_median(c(2, 4, 4, 5, 7, 9))
#' pipsa_median(c(0, 1, 2), ni = c(4, 5, 1))
#' @export
pipsa_median <- function(x, ni = NULL) {
  # Step 1: The median is the quantile of order 0.5
  median_x <- unname(pipsa_quantile(x, 0.5, ni))
  return(median_x)
}

#' Median of grouped data
#'
#' Computes the median of data grouped in classes by interpolating inside
#' the median class.
#'
#' @section Theory & Exam Note:
#' Grouped data. Median class = first class with N_i >= N/2. Inside it,
#' linear interpolation:
#' Me = L_(i-1) + ( (N/2 - N_(i-1)) / n_i ) * a_i
#' Dependencies: pipsa_quantile_intervals().
#'
#' @param L_inf Numeric vector of lower class limits L_(i-1).
#' @param L_sup Numeric vector of upper class limits L_i.
#' @param ni Absolute frequency n_i of each class.
#' @return One number: the median.
#' @examples
#' L_inf <- c(0, 10, 20)
#' L_sup <- c(10, 20, 40)
#' ni <- c(5, 8, 7)
#' pipsa_median_intervals(L_inf, L_sup, ni)
#' @export
pipsa_median_intervals <- function(L_inf, L_sup, ni) {
  # Step 1: The median is the quantile of order 0.5
  median_x <- unname(pipsa_quantile_intervals(L_inf, L_sup, ni, 0.5))
  return(median_x)
}

#' Quantiles of grouped data
#'
#' Computes one or several quantiles of data grouped in classes by
#' interpolating inside the quantile class.
#'
#' @section Theory & Exam Note:
#' Grouped data. Quantile class = first class with N_i >= p * N. Inside it
#' interpolate linearly:
#' Q_p = L_(i-1) + ( (p * N - N_(i-1)) / n_i ) * a_i
#' L_(i-1) = lower limit, N_(i-1) = cumulative frequency of the previous
#' class, n_i = frequency of the class, a_i = its width.
#'
#' @param L_inf Numeric vector of lower class limits L_(i-1).
#' @param L_sup Numeric vector of upper class limits L_i.
#' @param ni Absolute frequency n_i of each class.
#' @param p One or several quantile orders between 0 and 1.
#' @return A named vector with the quantiles.
#' @examples
#' L_inf <- c(0, 10, 20)
#' L_sup <- c(10, 20, 40)
#' ni <- c(5, 8, 7)
#' pipsa_quantile_intervals(L_inf, L_sup, ni, 0.25)
#' pipsa_quantile_intervals(L_inf, L_sup, ni, c(0.25, 0.5, 0.75))
#' @export
pipsa_quantile_intervals <- function(L_inf, L_sup, ni, p) {
  # Step 1: Total N, cumulative frequencies N_i and previous cumulative N_(i-1)
  N <- sum(ni)
  cumulative <- cumsum(ni)
  previous_cumulative <- c(0, cumulative)[1:length(ni)]
  result <- numeric(length(p))
  for (j in seq_along(p)) {
    # Step 2: Quantile class = first class with N_i >= p*N
    target <- p[j] * N
    i <- which(cumulative >= target - 1e-9 & ni > 0)[1]
    # Step 3: Linear interpolation inside the class
    result[j] <- L_inf[i] + (target - previous_cumulative[i]) / ni[i] * (L_sup[i] - L_inf[i])
  }
  names(result) <- paste0("p=", p)
  return(result)
}

#' Mode of grouped data
#'
#' Computes the mode(s) of data grouped in classes, using the class with the
#' highest histogram height (not the highest frequency when widths differ).
#'
#' @section Theory & Exam Note:
#' Modal class = class with the highest HEIGHT h_i = n_i / a_i (not the
#' highest n_i when the widths are different). Inside it:
#' Mo = L_(i-1) + d1 / (d1 + d2) * a_i
#' d1 = h_i - h_(i-1)      d2 = h_i - h_(i+1)
#' Outside the table the heights are 0. Several classes with the same
#' maximum height give several modes.
#'
#' @param L_inf Numeric vector of lower class limits L_(i-1).
#' @param L_sup Numeric vector of upper class limits L_i.
#' @param ni Absolute frequency n_i of each class.
#' @return A numeric vector with the mode(s).
#' @examples
#' L_inf <- c(0, 10, 20)
#' L_sup <- c(10, 20, 40)
#' ni <- c(5, 8, 7)
#' pipsa_mode_intervals(L_inf, L_sup, ni) # 14
#' @export
pipsa_mode_intervals <- function(L_inf, L_sup, ni) {
  # Step 1: Widths and heights h_i = n_i / a_i
  widths <- L_sup - L_inf
  heights <- ni / widths
  k <- length(heights)
  # Step 2: Height of the previous and of the next class (0 outside the table)
  previous_heights <- c(0, heights)[1:k]
  next_heights <- c(heights, 0)[2:(k + 1)]
  # Step 3: Modal class = maximum height (small tolerance for decimal data)
  i <- which(abs(heights - max(heights)) < 1e-9)
  # Step 4: Mo = L_(i-1) + d1 / (d1 + d2) * a_i
  d1 <- heights[i] - previous_heights[i]
  d2 <- heights[i] - next_heights[i]
  modes <- L_inf[i] + d1 / (d1 + d2) * widths[i]
  modes <- unique(modes[is.finite(modes)])
  return(modes)
}

#' Quasi-variance
#'
#' Computes the quasi-variance (sample variance dividing by N - 1) of raw
#' data or of a frequency table.
#'
#' @section Theory & Exam Note:
#' Quasi-variance (sample variance) divides by N - 1:
#' s^2 = sum( n_i * (x_i - mean)^2 ) / (N - 1) = N / (N - 1) * s_n^2
#' For raw data it equals R's var().
#'
#' @param x Numeric vector of raw data, or the distinct values x_i if `ni` is
#'   given.
#' @param ni Optional absolute frequencies n_i of each value in `x`.
#' @return One number: the quasi-variance (N >= 2).
#' @examples
#' pipsa_quasi_variance(c(2, 4, 4, 5, 7))
#' pipsa_quasi_variance(c(0, 1, 2), ni = c(4, 5, 1))
#' @export
pipsa_quasi_variance <- function(x, ni = NULL) {
  # Step 1: Values x_i and frequencies n_i
  if (is.null(ni)) {
    values <- sort(unique(x))
    ni <- tabulate(match(x, values))
  } else {
    values <- x
  }
  # Step 2: Mean
  N <- sum(ni)
  mean_x <- sum(ni * values) / N
  # Step 3: Sum of squared deviations divided by N - 1
  quasi_var_x <- sum(ni * (values - mean_x)^2) / (N - 1)
  return(quasi_var_x)
}

#' Range
#'
#' Computes the range, max(x) - min(x), of raw data or of a frequency
#' table (values with frequency 0 are ignored).
#'
#' @section Theory & Exam Note:
#' Range = distance between the extremes:  R = max(x) - min(x)
#' (only values with frequency > 0 count).
#'
#' @param x Numeric vector of raw data, or the distinct values x_i if `ni` is
#'   given.
#' @param ni Optional absolute frequencies n_i of each value in `x`.
#' @return One number: the range.
#' @examples
#' pipsa_range(c(2, 4, 4, 5, 7))
#' @export
pipsa_range <- function(x, ni = NULL) {
  # Step 1: Keep the values that really appear
  if (!is.null(ni)) x <- x[ni > 0]
  # Step 2: Maximum minus minimum
  range_x <- max(x) - min(x)
  return(range_x)
}

#' Undo a standardisation
#'
#' Turns standardised values z back into values of the original variable:
#' x = mean + z * sd.
#'
#' @section Theory & Exam Note:
#' Inverse of z = (X - mean) / s_n :
#' X = mean_x + z_score * sd_x
#' Use it when the exam gives the z value and asks for the original datum.
#'
#' @param z_score Standardised value(s) z.
#' @param mean_x Mean of the original variable X.
#' @param sd_x Standard deviation of X (dividing by N).
#' @return The original value(s).
#' @examples
#' pipsa_destandardize_z(c(-1, 0, 1.5), mean_x = 50, sd_x = 4)
#' @export
pipsa_destandardize_z <- function(z_score, mean_x, sd_x) {
  # Step 1: X = mean + z * sd
  original_values <- mean_x + z_score * sd_x
  return(original_values)
}

#' Mean and variance after a linear change
#'
#' Computes the mean, variance and standard deviation of Y = a*X + b from
#' those of X.
#'
#' @section Theory & Exam Note:
#' Linear change of variable  Y = a*X + b :
#' mean_Y = a * mean_X + b       (the mean feels a and b)
#' var_Y  = a^2 * var_X          (the variance ignores b: a shift does
#' not change the dispersion)
#' s_Y    = |a| * s_X
#'
#' @param mean_x Mean of X.
#' @param var_x Variance of X (dividing by N).
#' @param a Coefficient that multiplies X.
#' @param b Constant added to a*X.
#' @return List(mean_y, var_y, sd_y).
#' @examples
#' pipsa_linear_transform_stats(mean_x = 10, var_x = 4, a = 3, b = 2)
#' @export
pipsa_linear_transform_stats <- function(mean_x, var_x, a, b) {
  # Step 1: New mean
  mean_y <- a * mean_x + b
  # Step 2: New variance (b disappears) and standard deviation
  var_y <- a^2 * var_x
  sd_y <- sqrt(var_y)
  return(list(mean_y = mean_y, var_y = var_y, sd_y = sd_y))
}

#' Symmetry criteria
#'
#' Judges the symmetry of a distribution with three classical criteria:
#' mean vs mode, quartiles around the median, and Fisher's skewness g1.
#'
#' @section Theory & Exam Note:
#' Three classical criteria to judge the shape of a distribution:
#' 1) mean vs median vs mode: all equal -> symmetric; mean > median
#' (> mode) -> positive asymmetry (long right tail); mean < median
#' (< mode) -> negative asymmetry (long left tail).
#' 2) quartiles: compare (Q3 - Me) with (Me - Q1); Q3 - Me bigger ->
#' positive asymmetry.
#' 3) Fisher skewness g1 = mu_3 / s_n^3: 0 symmetric, > 0 positive,
#' < 0 negative.
#' Dependencies: pipsa_mean(), pipsa_median(), pipsa_stat_mode(),
#' pipsa_quantile(), pipsa_f_skewness().
#'
#' @param x Numeric vector of raw data, or the distinct values x_i if `ni` is
#'   given.
#' @param ni Optional absolute frequencies n_i of each value in `x`.
#' @return List(mean, median, modes, Q1, Q3, Q3_minus_Me, Me_minus_Q1, g1,
#'   criterion_mean_median, criterion_mean_mode, criterion_quartiles,
#'   criterion_fisher); the last four are texts.
#' @examples
#' pipsa_symmetry_criteria(c(1, 2, 3, 4), ni = c(5, 9, 4, 2))
#' @section All-in-one:
#' Gives in one call the results of [pipsa_mean()], [pipsa_median()],
#' [pipsa_stat_mode()], [pipsa_quantile()] (Q1 and Q3) and [pipsa_f_skewness()].
#' @export
pipsa_symmetry_criteria <- function(x, ni = NULL) {
  # Step 1: Mean, median, mode(s), quartiles and Fisher skewness
  mean_x <- pipsa_mean(x, ni)
  median_x <- pipsa_median(x, ni)
  modes <- pipsa_stat_mode(x, ni, all = TRUE)
  q1 <- unname(pipsa_quantile(x, 0.25, ni))
  q3 <- unname(pipsa_quantile(x, 0.75, ni))
  g1 <- pipsa_f_skewness(x, ni = ni)
  # Step 2: A positive difference means positive asymmetry, negative -> negative
  verdict <- function(d) if (abs(d) < 1e-9) "symmetric" else if (d > 0) "positive asymmetry" else "negative asymmetry"
  # Step 3: Apply the three criteria (the mode is used only if it is unique)
  mean_vs_mode <- if (length(modes) == 1) verdict(mean_x - modes) else "several modes: not applicable"
  return(list(
    mean = mean_x, median = median_x, modes = modes, Q1 = q1, Q3 = q3,
    Q3_minus_Me = q3 - median_x, Me_minus_Q1 = median_x - q1, g1 = g1,
    criterion_mean_median = verdict(mean_x - median_x),
    criterion_mean_mode = mean_vs_mode,
    criterion_quartiles = verdict((q3 - median_x) - (median_x - q1)),
    criterion_fisher = verdict(g1)
  ))
}

#' Frequencies from a histogram
#'
#' Rebuilds the frequency table from the bar heights and class widths of a
#' histogram (the area of each bar is its frequency).
#'
#' @section Theory & Exam Note:
#' In a histogram the AREA of each bar is the frequency:
#' n_i = h_i * a_i        (height h_i = density, width a_i)
#' If the heights are only proportional (or rounded) and the total N is
#' known, rescale so that the areas add up EXACTLY to N:
#' n_i = h_i * a_i * N / sum(h_i * a_i)
#' This works the same whether the areas add up to 99.9, to 100 or to 1.0
#' (densities given as relative frequencies): after the rescaling the
#' total is N in all three cases.
#' Without N the areas are kept as they are and f_i = n_i / sum(n_i), so
#' f_i, N_i and F_i are still correct whatever the total is.
#' Then f_i = n_i / total and N_i, F_i are the cumulative columns.
#'
#' @param h_i Heights of the bars.
#' @param a_i Widths of the classes.
#' @param N Optional total number of data, when the heights are relative
#'   (density) instead of absolute.
#' @return Data.frame with columns h_i, a_i, n_i, f_i, N_i, F_i.
#' @examples
#' pipsa_reconstruct_histogram(c(0.5, 1.2, 0.4), c(10, 10, 20))
#' @export
pipsa_reconstruct_histogram <- function(h_i, a_i, N = NULL) {
  # Step 1: Absolute frequency = area of each bar
  ni <- h_i * a_i
  # Step 2: Rescale so the frequencies add up to N (only if N is given)
  if (!is.null(N)) ni <- ni * N / sum(ni)
  # Step 3: Total, relative and cumulative frequencies
  total <- sum(ni)
  table_result <- data.frame(
    h_i = h_i, a_i = a_i, n_i = ni, f_i = ni / total,
    N_i = cumsum(ni), F_i = cumsum(ni) / total
  )
  return(table_result)
}

#' Two observations from their mean and deviation
#'
#' Finds the two observations x1 <= x2 of a sample of size 2 from its mean
#' and standard deviation.
#'
#' @section Theory & Exam Note:
#' Sample of N = 2 observations x1, x2:
#' mean = (x1 + x2) / 2
#' var  = ((x1 - mean)^2 + (x2 - mean)^2) / 2 = ((x2 - x1) / 2)^2
#' so the two data are symmetric around the mean and each one is exactly
#' one standard deviation away from it:
#' x1, x2 = mean_val -/+ sd_val        (sd divides by N, UMA rule)
#' If the exam gives the QUASI-standard deviation s (divides by N - 1 = 1),
#' first convert it: sd_val = s / sqrt(2).
#'
#' @param mean_val Mean of the two observations.
#' @param sd_val Standard deviation of the two observations (dividing by N).
#' @return The vector c(x1, x2) with x1 <= x2.
#' @examples
#' pipsa_deduce_sample_two_obs(mean_val = 5, sd_val = 2) # 3 7
#' @export
pipsa_deduce_sample_two_obs <- function(mean_val, sd_val) {
  # Step 1: Smaller observation = mean - sd
  x1 <- mean_val - sd_val
  # Step 2: Larger observation = mean + sd
  x2 <- mean_val + sd_val
  return(c(x1, x2))
}

#' Three observations from mean, variance and one value
#'
#' Finds the two missing observations of a sample of size 3 from its mean,
#' variance and one known observation.
#'
#' @section Theory & Exam Note:
#' Sample of N = 3 observations x1, x2, x3 with known mean, variance
#' (divides by N) and one datum x1. Two unknowns, two equations:
#' sum x   = 3 * mean            ->  S = x2 + x3   = 3 * mean - x1
#' sum x^2 = 3 * (var + mean^2)  ->  Q = x2^2 + x3^2 = 3 * (var + mean^2) - x1^2
#' From (x2 + x3)^2 = x2^2 + x3^2 + 2 * x2 * x3 we get the product:
#' P = x2 * x3 = (S^2 - Q) / 2
#' so x2 and x3 are the two roots of the quadratic  u^2 - S * u + P = 0:
#' u = (S -/+ sqrt(S^2 - 4 * P)) / 2
#' If the exam gives the quasi-variance, first use var = quasi_var * 2 / 3.
#' If S^2 - 4 * P < 0 there is no real solution (R returns NaN). A tiny
#' negative value caused only by decimals (x2 = x3) is treated as 0.
#'
#' @param mean_val Mean of the three observations.
#' @param var_val Variance of the three observations (dividing by N).
#' @param x1 The known observation.
#' @return The named vector c(x1, x2, x3) with x2 <= x3.
#' @examples
#' pipsa_deduce_sample_three_obs(mean_val = 4, var_val = 2, x1 = 3)
#' @export
pipsa_deduce_sample_three_obs <- function(mean_val, var_val, x1) {
  # Step 1: Sum S and sum of squares Q of the two unknown data
  sum_x2_x3 <- 3 * mean_val - x1
  sum_sq_x2_x3 <- 3 * (var_val + mean_val^2) - x1^2
  # Step 2: Product P = x2 * x3
  product <- (sum_x2_x3^2 - sum_sq_x2_x3) / 2
  # Step 3: Roots of u^2 - S*u + P = 0 (a discriminant of about -1e-12 is really 0)
  discriminant <- sum_x2_x3^2 - 4 * product
  if (abs(discriminant) < 1e-9) discriminant <- 0
  x2 <- (sum_x2_x3 - sqrt(discriminant)) / 2
  x3 <- (sum_x2_x3 + sqrt(discriminant)) / 2
  return(c(x1 = x1, x2 = x2, x3 = x3))
}

#' Mean and variance of two joined groups
#'
#' Computes the mean and variance of the sample formed by joining two
#' groups, from the size, mean and variance of each group.
#'
#' @section Theory & Exam Note:
#' Two groups (sizes n1, n2) are joined in one sample of N = n1 + n2:
#' global mean   = (n1 * mean1 + n2 * mean2) / N
#' var_intra     = (n1 * var1 + n2 * var2) / N               (inside the groups)
#' var_inter     = (n1 * (mean1 - mean_g)^2 + n2 * (mean2 - mean_g)^2) / N
#' (between the groups)
#' var_global    = var_intra + var_inter
#' Why it works: the total variability = average variability inside each
#' group + variability of the group means around the global mean.
#' All variances divide by N (UMA rule).
#'
#' @param n1 Size of group 1.
#' @param mean1 Mean of group 1.
#' @param var1 Variance of group 1 (dividing by n1).
#' @param n2 Size of group 2.
#' @param mean2 Mean of group 2.
#' @param var2 Variance of group 2 (dividing by n2).
#' @return List(N, mean_global, var_intra, var_inter, var_global, sd_global).
#' @examples
#' pipsa_combined_mean_variance(20, 5, 4, 30, 7, 9)
#' @export
pipsa_combined_mean_variance <- function(n1, mean1, var1, n2, mean2, var2) {
  # Step 1: Total size and global mean
  N <- n1 + n2
  mean_global <- (n1 * mean1 + n2 * mean2) / N
  # Step 2: Variance inside the groups (intra)
  var_intra <- (n1 * var1 + n2 * var2) / N
  # Step 3: Variance between the groups (inter)
  var_inter <- (n1 * (mean1 - mean_global)^2 + n2 * (mean2 - mean_global)^2) / N
  # Step 4: Global variance = intra + inter
  var_global <- var_intra + var_inter
  return(list(
    N = N, mean_global = mean_global, var_intra = var_intra,
    var_inter = var_inter, var_global = var_global, sd_global = sqrt(var_global)
  ))
}

#' Correct a wrong observation
#'
#' Recomputes the mean and variance of a sample after replacing (or
#' removing) a wrong observation, without the raw data.
#'
#' @section Theory & Exam Note:
#' The mean and variance of the wrong sample let us rebuild the two sums:
#' sum x   = N * mean_old
#' sum x^2 = N * (var_old + mean_old^2)
#' Replace the wrong value x_old by the right one x_new:
#' sum x_new   = sum x   - x_old   + x_new
#' sum x^2_new = sum x^2 - x_old^2 + x_new^2          (N does not change)
#' If x_old must only be REMOVED (x_new = NULL) nothing is added and N_new = N -
#' 1.
#' Then:  mean_new = sum x_new / N_new
#' var_new  = sum x^2_new / N_new - mean_new^2
#' var_old divides by N. If the exam gives the quasi-variance, first use
#' var_old = quasi_var * (N - 1) / N.
#'
#' @param N Size of the wrong sample.
#' @param mean_old Mean of the wrong sample.
#' @param var_old Variance of the wrong sample (dividing by N).
#' @param x_old The wrong value.
#' @param x_new The right value, or `NULL` to remove `x_old`.
#' @return List(N_new, sum_x_old, sum_x2_old, sum_x_new, sum_x2_new, mean_new,
#'   var_new, sd_new).
#' @examples
#' pipsa_correct_erroneous_data(
#'   N = 20, mean_old = 10, var_old = 4, x_old = 13, x_new = 31
#' )
#' @export
pipsa_correct_erroneous_data <- function(N, mean_old, var_old, x_old, x_new = NULL) {
  # Step 1: Rebuild sum(x) and sum(x^2) of the wrong sample
  sum_x_old <- N * mean_old
  sum_x2_old <- N * (var_old + mean_old^2)
  # Step 2: New size and value added (nothing is added if we only remove x_old)
  N_new <- if (is.null(x_new)) N - 1 else N
  added <- if (is.null(x_new)) 0 else x_new
  # Step 3: Take out x_old and put in x_new in both sums
  sum_x_new <- sum_x_old - x_old + added
  sum_x2_new <- sum_x2_old - x_old^2 + added^2
  # Step 4: Corrected mean and variance
  mean_new <- sum_x_new / N_new
  var_new <- sum_x2_new / N_new - mean_new^2
  return(list(
    N_new = N_new, sum_x_old = sum_x_old, sum_x2_old = sum_x2_old,
    sum_x_new = sum_x_new, sum_x2_new = sum_x2_new,
    mean_new = mean_new, var_new = var_new, sd_new = sqrt(var_new)
  ))
}

#' Proportion of grouped data above a value
#'
#' Estimates how many data of a grouped table are above a threshold,
#' assuming the data are spread uniformly inside each class.
#'
#' @section Theory & Exam Note:
#' Data grouped in classes \[L_(i-1), L_i). Inside each class the data are
#' assumed UNIFORMLY spread, so the part of the class above the threshold t
#' is proportional to the length above t:
#' share_i = (L_i - t) / a_i       (a_i = L_i - L_(i-1))
#' share_i = 1 if the whole class is above t and 0 if it is all below t.
#' n_above = sum(n_i * share_i)
#' proportion = n_above / N        percentage = 100 * proportion
#' For the part BELOW the threshold use 1 - proportion.
#'
#' @param L_inf Numeric vector of lower class limits L_(i-1).
#' @param L_sup Numeric vector of upper class limits L_i.
#' @param ni Absolute frequency n_i of each class.
#' @param threshold Value t; the result counts the data above it.
#' @return List(N, n_above, proportion, percentage).
#' @examples
#' L_inf <- c(0, 10, 20)
#' L_sup <- c(10, 20, 40)
#' ni <- c(5, 8, 7)
#' pipsa_prop_above_threshold(L_inf, L_sup, ni, threshold = 15)
#' @export
pipsa_prop_above_threshold <- function(L_inf, L_sup, ni, threshold) {
  # Step 1: Class widths and total N
  widths <- L_sup - L_inf
  N <- sum(ni)
  # Step 2: Share of each class above the threshold (between 0 and 1)
  share_above <- pmin(pmax((L_sup - threshold) / widths, 0), 1)
  # Step 3: Number and proportion of data above the threshold
  n_above <- sum(ni * share_above)
  proportion <- n_above / N
  return(list(N = N, n_above = n_above, proportion = proportion, percentage = 100 * proportion))
}

#' Linear change from means and deviations
#'
#' Finds a and b of Y = a*X + b from the means and standard deviations of
#' X and Y.
#'
#' @section Theory & Exam Note:
#' If Y = a*X + b, the mean and the standard deviation transform as:
#' mean_y = a * mean_x + b
#' sd_y   = |a| * sd_x
#' Taking a > 0 (the usual case; if the exam says Y is a decreasing
#' function of X, change the sign of a):
#' a = sd_y / sd_x
#' b = mean_y - a * mean_x
#'
#' @param mean_x Mean of X.
#' @param sd_x Standard deviation of X.
#' @param mean_y Mean of Y.
#' @param sd_y Standard deviation of Y.
#' @return List(a, b) for Y = a*X + b.
#' @examples
#' pipsa_deduce_linear_transform(mean_x = 10, sd_x = 2, mean_y = 50, sd_y = 6)
#' @export
pipsa_deduce_linear_transform <- function(mean_x, sd_x, mean_y, sd_y) {
  # Step 1: Slope a = sd_y / sd_x
  a <- sd_y / sd_x
  # Step 2: Intercept b = mean_y - a * mean_x
  b <- mean_y - a * mean_x
  return(list(a = a, b = b))
}
