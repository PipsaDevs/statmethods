# Shared helpers (pipsa_print, plotting, model helpers) live in R/utils.R

#' Matrix / Vector to Contingency Table
#'
#' Converts a raw vector
#' into a contingency table by row
#' with a specified number of rows.
#'
#' @param x A vector of table cell counts.
#' @param nrows Integer number of rows for the matrix.
#' @param row_values Optional values of X for the rows (default labels A, B,
#'   ...).
#' @param col_values Optional values of Y for the columns (default labels A, B,
#'   ...).
#' @return An R `table` object.
#' @examples
#' pipsa_table_from_vector(c(10, 20, 30, 40), 2)
#' pipsa_table_from_vector(c(10, 20, 30, 40), 2,
#'   row_values = c(0, 1), col_values = c(5, 10)
#' )
#' @export
pipsa_table_from_vector <- function(x, nrows, row_values = NULL, col_values = NULL) {
  tbl <- as.table(matrix(x, nrow = nrows, byrow = TRUE))
  if (!is.null(row_values) || !is.null(col_values)) {
    dn <- dimnames(tbl)
    if (!is.null(row_values)) dn[[1]] <- as.character(row_values)
    if (!is.null(col_values)) dn[[2]] <- as.character(col_values)
    names(dn) <- c("x", "y")
    dimnames(tbl) <- dn
  }
  tbl
}

#' Two-Variable Contingency Table
#'
#' Creates a 2-way frequency table from two vectors X and Y.
#'
#' @param x A vector for variable X.
#' @param y A vector for variable Y.
#' @return A contingency table.
#' @examples
#' pipsa_table_from_variables(c(1, 1, 2, 2), c("A", "B", "A", "B"))
#' @export
pipsa_table_from_variables <- function(x, y) {
  table(x, y)
}

#' Two-Variable Frequency distribution
#'
#' Creates a frequency table with their totals
#'
#' @param x A vector for variable X.
#' @param y A vector for variable Y.
#' @return A contingency table with the row and column totals (`Sum`).
#' @examples
#' pipsa_freq_distribution(c(1, 1, 2, 2), c("A", "B", "A", "B"))
#' @export
pipsa_freq_distribution <- function(x, y) {
  table <- pipsa_table_from_variables(x, y)
  addmargins(table)
}

#' Reconstruct Observation Vectors from Contingency Table
#'
#' Expands a contingency table back into
#' individual observation vectors (x and y).
#'
#' @param tbl A contingency table (or a matrix with row and column names).
#' @return A data.frame with two columns: `x` and `y`.
#' You can access d$x and d$y for the corresponding vectors
#' @examples
#' tbl <- table(c(1, 1, 2), c(3, 4, 4))
#' pipsa_table_to_vectors(tbl)
#' @export
pipsa_table_to_vectors <- function(tbl) {
  if (!inherits(tbl, "table")) tbl <- as.table(as.matrix(tbl))
  df_freq <- as.data.frame(tbl)

  names_tbl <- names(dimnames(tbl))

  x_vec <- rep(df_freq[[1]], times = df_freq$Freq)
  y_vec <- rep(df_freq[[2]], times = df_freq$Freq)

  if (!any(is.na(suppressWarnings(as.numeric(as.character(x_vec)))))) {
    x_vec <- as.numeric(as.character(x_vec))
  }
  if (!any(is.na(suppressWarnings(as.numeric(as.character(y_vec)))))) {
    y_vec <- as.numeric(as.character(y_vec))
  }

  if (!is.null(names_tbl) && tolower(names_tbl[1]) == "y") {
    data.frame(x = y_vec, y = x_vec)
  } else {
    data.frame(x = x_vec, y = y_vec)
  }
}

#' Marginal Distribution of X
#'
#' Computes the marginal frequency distribution for variable X (rows).
#'
#' @param x A vector for variable X.
#' @param y A vector for variable Y.
#' @return A 1D table of marginal frequencies for X.
#' @examples
#' pipsa_marginal_x(c(1, 1, 2, 2), c(3, 4, 3, 4))
#' @export
pipsa_marginal_x <- function(x, y) {
  margin.table(pipsa_table_from_variables(x, y), 1)
}

#' Marginal Distribution of Y
#'
#' Computes the marginal frequency distribution for variable Y (columns).
#'
#' @param x A vector for variable X.
#' @param y A vector for variable Y.
#' @return A 1D table of marginal frequencies for Y.
#' @examples
#' pipsa_marginal_y(c(1, 1, 2, 2), c(3, 4, 3, 4))
#' @export
pipsa_marginal_y <- function(x, y) {
  margin.table(pipsa_table_from_variables(x, y), 2)
}

#' Test for Statistical Independence
#'
#' Checks whether two variables X and Y
#' are statistically independent (f_ij == f_i * f_j).
#'
#' @param x A vector for variable X, or a contingency table if `y` is omitted.
#' @param y A vector for variable Y (omit it to pass a table as `x`).
#' @return Logical `TRUE` if independent, `FALSE` otherwise.
#' @examples
#' pipsa_is_independent(c(1, 1, 2, 2), c(3, 4, 3, 4))
#' pipsa_is_independent(matrix(c(10, 20, 30, 60), nrow = 2)) # TRUE
#' @export
pipsa_is_independent <- function(x, y = NULL) {
  tbl <- if (is.null(y)) as.table(as.matrix(x)) else pipsa_table_from_variables(x, y)
  freqs <- prop.table(tbl)

  rel_products <- outer(margin.table(freqs, 1), margin.table(freqs, 2), "*")

  isTRUE(all.equal(c(freqs), c(rel_products)))
}

#' Population Covariance
#'
#' Computes the population covariance between variables X and Y:
#'  mean((x - mean(x)) * (y - mean(y))).
#'
#' @param x Numeric vector for X.
#' @param y Numeric vector for Y.
#' @param w Optional joint absolute frequencies n_ij of each pair (x_i, y_j).
#' @return Numeric covariance value.
#' @examples
#' pipsa_covariance(c(1, 2, 3), c(2, 4, 6))
#' pipsa_covariance(c(1, 2, 3), c(2, 4, 6), w = c(2, 1, 1))
#' @export
pipsa_covariance <- function(x, y, w = NULL) {
  if (!is.null(w)) {
    mx <- sum(w * x) / sum(w)
    my <- sum(w * y) / sum(w)
    return(sum(w * (x - mx) * (y - my)) / sum(w))
  }
  mean((x - mean(x)) * (y - mean(y)))
}

#' Pearson Linear Correlation
#'
#' Computes the Pearson linear correlation coefficient:
#'  cov(X, Y) / (std_dev(X) * std_dev(Y)).
#' It is the equivalent of doing cor.test(x, y, method = "pearson")
#'
#' @param x Numeric vector for X.
#' @param y Numeric vector for Y.
#' @return Numeric correlation between -1 and 1.
#' @examples
#' pipsa_linear_correlation(c(1, 2, 3, 4), c(2, 4, 6, 8))
#' @export
pipsa_linear_correlation <- function(x, y) {
  pipsa_covariance(x, y) / (pipsa_std_deviation(x) * pipsa_std_deviation(y))
}

#' Conditional Distribution Table Generator
#'
#' Computes the conditional distribution
#' (absolute and relative frequencies) given a condition variable.
#'
#' @param values A contingency table or matrix with row/column names.
#' @param condition_var Either "x" (conditioning on row value)
#' or "y" (conditioning on col value).
#' @param value The specific value conditioned on (character or numeric).
#' @param returnMean Returns the mean of the given conditional. Default FALSE
#' @return A data.frame with counts and relative frequencies.
#' @examples
#' tbl <- table(c(1, 1, 2, 2), c("A", "B", "A", "B"))
#' pipsa_cond_dist_gen(tbl, condition_var = "x", value = "1")
#' @export
pipsa_cond_dist_gen <- function(values, condition_var = c("x", "y"), value, returnMean = FALSE) {
  condition_var <- match.arg(condition_var)
  if (condition_var == "x") {
    counts <- values[as.character(value), ]
    rel_freq <- counts / sum(counts)
    res <- data.frame(
      y = names(counts),
      absolute = as.vector(counts),
      relative = as.vector(rel_freq)
    )
  } else {
    counts <- values[, as.character(value)]
    rel_freq <- counts / sum(counts)
    res <- data.frame(
      x = names(counts),
      absolute = as.vector(counts),
      relative = as.vector(rel_freq)
    )
  }

  if (returnMean) {
    mean <- sum(res$relative * as.numeric(res$y))
    list("table" = res, "mean" = mean)
  } else {
    res
  }
}

#' Bivariate Joint Moment of Order (r, s) w.r.t. (a, b)
#'
#' Computes bivariate joint moment sum((x - a)^r * (y - b)^s * `values[i, j]`).
#'
#' @param values A matrix/table of joint RELATIVE frequencies f_ij with numeric
#'   row and
#'   column names (with absolute counts the result is N times the moment).
#' @param r Integer order for X.
#' @param s Integer order for Y.
#' @param a Numeric reference point for X.
#' @param b Numeric reference point for Y.
#' @return Numeric moment value.
#' @examples
#' tab <- matrix(c(0.1, 0.2, 0.3, 0.4), 2,
#'   dimnames = list(c("0", "1"), c("0", "1"))
#' )
#' pipsa_mom_ord(tab, 1, 1, 0, 0) # E[XY] = 0.4
#' @export
pipsa_mom_ord <- function(values, r, s, a, b) {
  x <- as.numeric(rownames(values))
  y <- as.numeric(colnames(values))
  res <- 0
  for (i in seq_along(x)) {
    for (j in seq_along(y)) {
      res <- res + (((x[i] - a)^r) * ((y[j] - b)^s) * values[i, j])
    }
  }
  res
}

#' Bivariate Joint Central Moment
#'
#' Computes the bivariate central moment
#' of order (r, s) about means of row/col names.
#'
#' @param values A matrix/table of joint RELATIVE frequencies f_ij with numeric
#'   row and
#'   column names. The moment is taken around the plain average of the row and
#'   column values, not the frequency-weighted means.
#' @param r Integer order for X.
#' @param s Integer order for Y.
#' @return Numeric central moment value.
#' @examples
#' tab <- matrix(c(0.25, 0.25, 0.25, 0.25), 2,
#'   dimnames = list(c("0", "1"), c("0", "1"))
#' )
#' pipsa_mom_cent(tab, 2, 0) # variance of X = 0.25
#' @export
pipsa_mom_cent <- function(values, r, s) {
  pipsa_mom_ord(
    values,
    r,
    s,
    mean(as.numeric(rownames(values))),
    mean(as.numeric(colnames(values)))
  )
}

#' Regression Curve Fitting & Evaluation
#'
#' Fits a mathematical model to bivariate data (X, Y)
#' and calculates Model, mse, Var(Y), R^2, and predictions.
#'
#' @param data_x Numeric vector for independent variable X.
#' @param data_y Numeric vector for dependent variable Y.
#' @param fitting Character specifying model type:
#'   - "l": Linear (y = a + bx)
#'   - "lo": Logarithmic (y = a + b * ln(x))
#'   - "e": Exponential (y = a * e^(bx))
#'   - "p": Power (y = a * x^b)
#'   - "i": Hyperbolic/Inverse (y = 1 / (a + bx))
#'   - "q": Quadratic (y = ax^2 + bx + c)
#'   - "t": Trigonometric (y = a * sin(x) + b * cos(x))
#' @param plot Logical; draw the data and the fitted curve (default `TRUE`).
#'   With `FALSE`, `Plot` and `Curve` are `NULL`.
#' @return A named list: Model, mse, VarianceY, R2, Plot, Curve, Predict
#'   (function), plus the coefficients `a`, `b` and `c` (`NULL` when the model
#'   has no `c`), `SSE`, `RMSE` and `equation` (coefficients cut to 4
#'   decimals, as Moodle expects).
#' @examples
#' x <- c(1, 2, 3, 4, 5)
#' y <- c(2, 4, 5, 8, 10)
#' res <- pipsa_model_func(x, y, fitting = "e")
#' res$Predict(20)
#' pipsa_model_func(x, y, fitting = "l", plot = FALSE)$equation
#' @export
pipsa_model_func <- function(data_x, data_y, fitting, plot = TRUE) {
  n <- length(data_y)
  err <- data_y

  if (plot) {
    plot(data_x, data_y, main = paste("Curve Fitting:", toupper(fitting)), pch = 16)
  }
  curve_obj <- NULL
  c <- NULL
  predict_func <- NULL

  if (fitting == "l") {
    # LINEAR
    model <- lm(data_y ~ data_x)

    a <- coef(model)[1]
    b <- coef(model)[2]

    if (plot) curve_obj <- curve(
      (a + b * x),
      from = min(data_x), to = max(data_x), col = "blue", add = TRUE, lwd = 2
    )

    y_est <- a + b * data_x
    err <- err - y_est
    predict_func <- function(x_val) {
      a + b * x_val
    }
  } else if (fitting == "lo") {
    # LOGARITHMIC
    model <- lm(data_y ~ log(data_x))

    a <- coef(model)[1]
    b <- coef(model)[2]

    if (plot) curve_obj <- curve(
      (a + b * log(x)),
      from = min(data_x), to = max(data_x), col = "orange", add = TRUE, lwd = 2
    )

    y_est <- a + b * log(data_x)
    err <- err - y_est
    predict_func <- function(x_val) {
      a + b * log(x_val)
    }
  } else if (fitting == "e") {
    # EXPONENTIAL (y = a * e^(bx))
    lnY <- log(data_y)

    model <- lm(lnY ~ data_x)

    a <- exp(coef(model)[1])
    b <- coef(model)[2]

    if (plot) curve_obj <- curve(
      (a * exp(b * x)),
      from = min(data_x), to = max(data_x), col = "green", add = TRUE, lwd = 2
    )

    y_est <- a * exp(b * data_x)
    err <- err - y_est
    predict_func <- function(x_val) {
      a * exp(b * x_val)
    }
  } else if (fitting == "p") {
    # POWER (y = a * x^b)
    lnX <- log(data_x)
    lnY <- log(data_y)

    model <- lm(lnY ~ lnX)

    a <- exp(coef(model)[1])
    b <- coef(model)[2]

    if (plot) curve_obj <- curve(
      (a * x^b),
      from = min(data_x), to = max(data_x), col = "cyan", add = TRUE, lwd = 2
    )

    y_est <- a * data_x^b
    err <- err - y_est
    predict_func <- function(x_val) {
      a * x_val^b
    }
  } else if (fitting == "i") {
    # HYPERBOLIC / INVERSE
    model <- lm(1 / data_y ~ data_x)

    a <- coef(model)[1]
    b <- coef(model)[2]

    if (plot) curve_obj <- curve(
      (1 / (a + b * x)),
      from = min(data_x), to = max(data_x), col = "red", add = TRUE, lwd = 2
    )

    y_est <- 1 / (a + b * data_x)
    err <- err - y_est
    predict_func <- function(x_val) {
      1 / (a + b * x_val)
    }
  } else if (fitting == "q") {
    # QUADRATIC
    data_x2 <- data_x^2

    model <- lm(data_y ~ data_x + data_x2)

    c <- coef(model)[1]
    b <- coef(model)[2]
    a <- coef(model)[3]

    if (plot) curve_obj <- curve(
      (a * (x^2) + (b * x) + c),
      from = min(data_x), to = max(data_x), col = "black", add = TRUE, lwd = 2
    )

    y_est <- a * (data_x2) + (b * data_x) + c
    err <- err - y_est
    predict_func <- function(x_val) {
      a * (x_val^2) + (b * x_val) + c
    }
  } else if (fitting == "t") {
    # TRIGONOMETRIC (Added intercept 'c' for baseline shift)
    model <- lm(data_y ~ sin(data_x) + cos(data_x))

    c <- coef(model)[1]
    a <- coef(model)[2]
    b <- coef(model)[3]

    if (plot) curve_obj <- curve(
      (c + a * sin(x) + b * cos(x)),
      from = min(data_x), to = max(data_x), col = "purple", add = TRUE, lwd = 2
    )

    y_est <- c + a * sin(data_x) + b * cos(data_x)
    err <- err - y_est
    predict_func <- function(x_val) {
      c + a * sin(x_val) + b * cos(x_val)
    }
  }

  # 3. Save the Plot properly using recordPlot()
  p <- if (plot) recordPlot() else NULL

  # Calculation of final variables
  mse <- mean(err^2)
  var_y <- var(data_y) * (n - 1) / n

  # Prevent division by zero if all Y values are identical
  r2 <- if (var_y == 0) NA else 1 - (mse / var_y)

  t4 <- function(v) sprintf("%.4f", pipsa_trunc4(unname(v)))
  equation <- switch(fitting,
    "l" = paste0("y = ", t4(a), " + (", t4(b), ")*x"),
    "lo" = paste0("y = ", t4(a), " + (", t4(b), ")*ln(x)"),
    "e" = paste0("y = ", t4(a), " * e^((", t4(b), ")*x)"),
    "p" = paste0("y = ", t4(a), " * x^(", t4(b), ")"),
    "i" = paste0("y = 1 / (", t4(a), " + (", t4(b), ")*x)"),
    "q" = paste0("y = (", t4(a), ")*x^2 + (", t4(b), ")*x + (", t4(c), ")"),
    "t" = paste0("y = ", t4(c), " + (", t4(a), ")*sin(x) + (", t4(b), ")*cos(x)")
  )

  result <- list(
    "Model" = model,
    "mse" = mse,
    "VarianceY" = var_y,
    "R2" = r2,
    "Plot" = p,
    "Curve" = curve_obj,
    "Predict" = predict_func,
    "a" = unname(a),
    "b" = unname(b),
    "c" = if (is.null(c)) NULL else unname(c),
    "SSE" = sum(err^2),
    "RMSE" = sqrt(mse),
    "equation" = equation
  )

  result
}
#' Obtain spearman correlation
#'
#' Obtains spearman correlation from 2 vectors
#' The cor.test function also accepts pearson and kendall
#'
#' @param x A vector for variable X
#' @param y A vector for variable Y
#' @param estimate_only Logical; if `TRUE`, return just the coefficient rho as
#'   a number instead of the whole test (default `FALSE`).
#' @return The Spearman correlation test (`htest` object), or just rho
#' @examples
#' pipsa_spearman_correlation(c(1, 2, 3), c(4, 5, 6))
#' pipsa_spearman_correlation(c(1, 2, 3, 4), c(1, 3, 2, 4),
#'   estimate_only = TRUE
#' )
#' @export
pipsa_spearman_correlation <- function(x, y, estimate_only = FALSE) {
  if (estimate_only) {
    return(unname(suppressWarnings(cor.test(x, y, method = "spearman"))$estimate))
  }
  cor.test(x, y, method = "spearman")
}

#' Chi-Square Statistic
#'
#' Computes the Pearson Chi-Square statistic for a contingency table.
#'
#' @param tab A contingency table or matrix.
#' @return The numeric Chi-square value.
#' @examples
#' data <- matrix(c(30, 20, 60, 40, 40, 10), nrow = 3, byrow = TRUE)
#' pipsa_chi_square(data)
#' @export
pipsa_chi_square <- function(tab) {
  test <- chisq.test(tab, correct = FALSE)
  test$statistic
}

#' Pearson's Contingency Coefficient (C)
#'
#' Computes Pearson's Contingency Coefficient C for a contingency table.
#'
#' @param tbl A contingency table or matrix.
#' @return The numeric coefficient C.
#' @examples
#' data <- matrix(c(30, 20, 60, 40, 40, 10), nrow = 3, byrow = TRUE)
#' pipsa_contingency_coef(data)
#' @export
pipsa_contingency_coef <- function(tbl) {
  chi2 <- pipsa_chi_square(tbl)
  n <- sum(tbl)
  sqrt(chi2 / (chi2 + n))
}

#' Plane Fitting & Evaluation
#'
#' Fits a multiple linear regression plane (z = a + bx + cy) to 3D spatial data
#' and calculates the Model, Sum of Squared Errors (SSE), Residual Variance, and
#' R^2.
#'
#' @param x Numeric vector for independent variable X.
#' @param y Numeric vector for independent variable Y.
#' @param z Numeric vector for dependent variable Z.
#' @return A named list: Model, SSE, ResidualVariance, R2, Predict (function),
#'   plus the coefficients `a0`, `a1`, `a2` of z = a0 + a1 * x + a2 * y, `MSE`
#'   (same as `ResidualVariance`), `RMSE` and `equation`.
#' @examples
#' x <- c(0, 1, 0, -1, 0, 1, 1, 2)
#' y <- c(0, 1, 1, 1, 3, 2, 2, 0)
#' z <- c(2, 3, 4, 5, 7, 4, 5, 0)
#' pipsa_plane_fit(x, y, z)
#' @export
pipsa_plane_fit <- function(x, y, z) {
  n <- length(z)

  model <- lm(z ~ x + y)

  a <- coef(model)[1]
  b <- coef(model)[2]
  c <- coef(model)[3]

  z_est <- a + (b * x) + (c * y)
  err <- z - z_est

  sse <- sum(err^2)
  res_var <- sse / n
  sst <- sum((z - mean(z))^2)
  r2 <- 1 - (sse / sst)

  predict_func <- function(x_val, y_val) {
    unname(a + (b * x_val) + (c * y_val))
  }

  result <- list(
    "Model" = model,
    "SSE" = sse,
    "ResidualVariance" = res_var,
    "R2" = r2,
    "Predict" = predict_func,
    "a0" = unname(a),
    "a1" = unname(b),
    "a2" = unname(c),
    "MSE" = res_var,
    "RMSE" = sqrt(res_var),
    "equation" = sprintf(
      "z = %.4f + (%.4f)*x + (%.4f)*y",
      pipsa_trunc4(unname(a)), pipsa_trunc4(unname(b)), pipsa_trunc4(unname(c))
    )
  )
  result
}

#' Compare Regression Models
#'
#' Fits all seven models, ranks them by highest R2 (then lowest MSE),
#' and optionally predicts a value using the best fit.
#'
#' @param x Numeric vector for independent variable X.
#' @param y Numeric vector for dependent variable Y.
#' @param x_predict Optional value(s) of X at which to predict Y with the best
#'   model; the result is printed and returned as `prediction`.
#' @param plot Logical; draw each fitted model (default `TRUE`).
#' @return Returns the results table, the winning model and the models list
#'   (and `prediction` when `x_predict` is given).
#' @examples
#' x <- c(1, 2, 3, 4, 5, 6)
#' y <- c(2.1, 3.9, 8.2, 15.8, 32.5, 63.0)
#' res <- pipsa_compare_models(x, y, x_predict = 7, plot = FALSE)
#' res$best_model$equation
#' @section All-in-one:
#' Runs [pipsa_model_func()] with all seven fittings and ranks them.
#' @export
pipsa_compare_models <- function(x, y, x_predict = NULL, plot = TRUE) {
  keys <- c("l", "lo", "e", "p", "i", "q", "t")

  results <- data.frame(Model = character(), R2 = numeric(), MSE = numeric())

  models <- list()

  for (k in keys) {
    fit <- tryCatch(suppressWarnings(pipsa_model_func(x, y, fitting = k, plot = plot)),
      error = function(e) NULL
    )

    if (!is.null(fit)) {
      models[[k]] <- fit
      results <- rbind(results, data.frame(Model = k, R2 = fit$R2, MSE = fit$mse))
    }
  }
  results <- results[order(-results$R2, results$MSE), ]

  cat("\n--- MODEL COMPARISON ---\n")
  print(results, row.names = FALSE)
  cat("------------------------\n")

  best_key <- results$Model[1]
  best_model <- models[[best_key]]

  if (!is.null(x_predict)) {
    prediction <- best_model$Predict(x_predict)
    cat("Prediction with model", best_key, "at x =", x_predict, ":", prediction, "\n")
    return(list(
      table = results, best_model = best_model, models = models,
      prediction = prediction
    ))
  }

  list(table = results, best_model = best_model, models = models)
}

#' Regression validity
#'
#' Check the validity of 2 regression slopes (Reference: Exercise 10)
#'
#' @param b_yx Slope of y on x
#' @param b_xy Slope of x on y
#' @return Whether the regression lines are valid
#' @examples
#' # Suppose you have r_{y/x} === y = 5 + 8x
#' # and r_{x/y} === y = 3 -2x => x = 3/2 - y/2
#' pipsa_is_regression_valid(8, -0.5)
#' @export
pipsa_is_regression_valid <- function(b_yx, b_xy) {
  r2 <- b_xy * b_yx
  (r2 > 0) && (r2 <= 1)
}

#' Theoretical Regression Parameters from Slopes
#'
#' Computes the linear correlation coefficient (r), covariance (s_xy),
#' and population variance of Y (sigma_y^2) given the regression slopes
#' b_yx and b_xy alongside the variance of X.
#'
#' @param b_yx Numeric slope of regression line Y on X.
#' @param b_xy Numeric slope of regression line X on Y.
#' @param var_x Numeric population variance of variable X.
#' @return A named list containing `r` (correlation),
#' `cov` (covariance), and `var_y` (variance of Y).
#' @examples
#' # Given slopes b_yx = 2/9, b_xy = 2, and var_x = 9
#' pipsa_regression_from_slopes(2 / 9, 2, 9)
#' @export
pipsa_regression_from_slopes <- function(b_yx, b_xy, var_x) {
  r <- sign(b_yx) * sqrt(b_yx * b_xy)
  cov_xy <- b_yx * var_x
  var_y <- cov_xy / b_xy

  pipsa_print(r, "Correlation coefficient (r): ")
  pipsa_print(cov_xy, "Covariance (s_xy): ")
  pipsa_print(var_y, "Variance of Y (sigma_y^2): ")

  list(r = r, cov = cov_xy, var_y = var_y)
}

#' Update Regression Lines by Removing a Point (Standard Form Input)
#'
#' Recalculates two regression lines after an erroneous point is removed.
#' Inputs for the lines are given as a vector c(A, B, C) representing Ax + By =
#' C.
#'
#' @param line_yx Numeric vector c(A, B, C) for the Y on X line (Ax + By = C).
#' @param line_xy Numeric vector c(A, B, C) for the X on Y line (Ax + By = C).
#' @param var_x Original population variance of X.
#' @param n Original sample size (number of points before removing one).
#' @param pt_x X-coordinate of the point to remove.
#' @param pt_y Y-coordinate of the point to remove.
#' @return A list with the updated equations, means, and variances.
#' @examples
#' # Lines of x = 1:6, y = c(2, 4, 5, 4, 5, 9): y = 17/15 + 37/35 x,
#' # x = 27/161 + 111/161 y, var_x = 35/12. Remove the point (6, 9):
#' pipsa_update_regression_remove_point(
#'   c(-37 / 35, 1, 17 / 15), c(1, -111 / 161, 27 / 161),
#'   var_x = 35 / 12, n = 6, pt_x = 6, pt_y = 9
#' )
#' @export
pipsa_update_regression_remove_point <- function(line_yx, line_xy, var_x, n, pt_x, pt_y) {
  # 1. Convert c(A, B, C) back to intercepts and slopes
  # line_yx: A*x + B*y = C  =>  y = (C/B) - (A/B)*x
  a_yx <- line_yx[3] / line_yx[2]
  b_yx <- -line_yx[1] / line_yx[2]

  # line_xy: A*x + B*y = C  =>  x = (C/A) - (B/A)*y
  a_xy <- line_xy[3] / line_xy[1]
  b_xy <- -line_xy[2] / line_xy[1]

  # 2. Find original means by intersecting the two regression lines
  mean_x <- (a_xy + b_xy * a_yx) / (1 - b_yx * b_xy)
  mean_y <- a_yx + b_yx * mean_x

  # 3. Reconstruct Covariance and Variance of Y
  cov_xy <- b_yx * var_x
  var_y <- cov_xy / b_xy

  # 4. Reconstruct the original raw uncentered sums
  sum_x <- n * mean_x
  sum_y <- n * mean_y
  sum_x2 <- n * (var_x + mean_x^2)
  sum_y2 <- n * (var_y + mean_y^2)
  sum_xy <- n * (cov_xy + mean_x * mean_y)

  # 5. Remove the erroneous point
  n_new <- n - 1
  sum_x_new <- sum_x - pt_x
  sum_y_new <- sum_y - pt_y
  sum_x2_new <- sum_x2 - (pt_x^2)
  sum_y2_new <- sum_y2 - (pt_y^2)
  sum_xy_new <- sum_xy - (pt_x * pt_y)

  # 6. Calculate new means, variances, and covariance
  mean_x_new <- sum_x_new / n_new
  mean_y_new <- sum_y_new / n_new

  var_x_new <- (sum_x2_new / n_new) - (mean_x_new^2)
  var_y_new <- (sum_y2_new / n_new) - (mean_y_new^2)
  cov_xy_new <- (sum_xy_new / n_new) - (mean_x_new * mean_y_new)

  # 7. Build the new regression lines (slopes and intercepts)
  b_yx_new <- cov_xy_new / var_x_new
  a_yx_new <- mean_y_new - (b_yx_new * mean_x_new)

  b_xy_new <- cov_xy_new / var_y_new
  a_xy_new <- mean_x_new - (b_xy_new * mean_y_new)

  # 8. Convert back to c(A, B, C) format for output
  # y = a + bx  =>  -bx + 1y = a
  new_vector_yx <- c(-b_yx_new, 1, a_yx_new)
  # x = a + by  =>  1x - by = a
  new_vector_xy <- c(1, -b_xy_new, a_xy_new)

  # Return the results
  list(
    "New_Y_on_X_Vector" = new_vector_yx,
    "New_X_on_Y_Vector" = new_vector_xy,
    "New_Y_on_X_Coefs"  = c(Intercept = a_yx_new, Slope = b_yx_new),
    "New_X_on_Y_Coefs"  = c(Intercept = a_xy_new, Slope = b_xy_new),
    "New_Means"         = c(Mean_X = mean_x_new, Mean_Y = mean_y_new),
    "New_Variances"     = c(Var_X = var_x_new, Var_Y = var_y_new, Cov_XY = cov_xy_new)
  )
}

#' Identify and Sort Regression Lines
#'
#' Given two unlabelled regression lines in standard form (Ax + By = C),
#' this function determines which is the Y on X line and which is the X on Y
#' line
#' by testing the property that r^2 = (b_yx * b_xy) must be <= 1.
#'
#' @param line1 Numeric vector c(A, B, C) for the first line.
#' @param line2 Numeric vector c(A, B, C) for the second line.
#' @return A list identifying the correct Y on X line, X on Y line, and the R2,
#'   plus the slopes and intercepts of both lines, the means (the point where
#'   the lines cross) and the correlation coefficient r (with its sign).
#'   Lines are given and returned as y = intercept + slope * x (Y on X) and
#'   x = intercept + slope * y (X on Y).
#' @examples
#' # line1: 2x - y = -1  |  line2: x - 3y = -2
#' pipsa_identify_regression_lines(c(2, -1, -1), c(1, -3, -2))
#' @export
pipsa_identify_regression_lines <- function(line1, line2) {
  # Slopes, intercepts, means and r of an identified pair of lines
  details <- function(yx, xy) {
    b_yx <- -yx[1] / yx[2]
    b_xy <- -xy[2] / xy[1]
    center <- solve(rbind(line1[1:2], line2[1:2]), c(line1[3], line2[3]))
    list(
      "Slope_Y_on_X" = b_yx, "Slope_X_on_Y" = b_xy,
      "Intercept_Y_on_X" = yx[3] / yx[2], "Intercept_X_on_Y" = xy[3] / xy[1],
      "Mean_X" = center[[1]], "Mean_Y" = center[[2]],
      "r" = sign(b_yx) * sqrt(b_yx * b_xy)
    )
  }
  # Test Case A: Assume Line 1 is Y on X, Line 2 is X on Y
  # Line 1 (Y on X): y = (-A1/B1)*x + (C1/B1) --> Slope = -A1/B1
  b_yx_A <- -line1[1] / line1[2]
  # Line 2 (X on Y): x = (-B2/A2)*y + (C2/A2) --> Slope = -B2/A2
  b_xy_A <- -line2[2] / line2[1]

  r2_A <- b_yx_A * b_xy_A

  # If r2 is valid, Case A is correct
  if (r2_A >= 0 && r2_A <= 1) {
    return(c(list(
      "Y_on_X_Vector" = line1,
      "X_on_Y_Vector" = line2,
      "R2" = r2_A,
      "Message" = "Line 1 is Y on X. Line 2 is X on Y."
    ), details(line1, line2)))
  }

  # Test Case B: Assume Line 2 is Y on X, Line 1 is X on Y
  b_yx_B <- -line2[1] / line2[2]
  b_xy_B <- -line1[2] / line1[1]

  r2_B <- b_yx_B * b_xy_B

  # If r2 is valid, Case B is correct
  if (r2_B >= 0 && r2_B <= 1) {
    return(c(list(
      "Y_on_X_Vector" = line2,
      "X_on_Y_Vector" = line1,
      "R2" = r2_B,
      "Message" = "Line 2 is Y on X. Line 1 is X on Y."
    ), details(line2, line1)))
  }

  # If both fail, the problem data itself is mathematically invalid
  stop("Invalid lines. Neither configuration produces an r^2 between 0 and 1.")
}


### CONTINGENCY TABLES, REGRESSION MODELS & DEDUCTION SOLVERS

#' Marginal distributions of a contingency table
#'
#' Computes the absolute and relative marginal distributions of X (rows)
#' and Y (columns) of a contingency table.
#'
#' @section Theory & Exam Note:
#' Marginal distributions = totals of rows and columns:
#' n_i. = sum_j n_ij  (distribution of X)    f_i. = n_i. / N
#' n_.j = sum_i n_ij  (distribution of Y)    f_.j = n_.j / N
#'
#' @param tab Table of frequencies n_ij.
#' @return List(N, X_abs, Y_abs, X_rel, Y_rel).
#' @examples
#' tab <- matrix(c(20, 10, 15, 30, 25, 10), nrow = 2, byrow = TRUE)
#' pipsa_marginal_distributions(tab)
#' @section All-in-one:
#' Gives in one call the results of [pipsa_marginal_x()] and
#' [pipsa_marginal_y()], from a table instead of two vectors.
#' @export
pipsa_marginal_distributions <- function(tab) {
  # Step 1: Plain matrix and total N
  n_ij <- unclass(as.matrix(tab))
  N <- sum(n_ij)
  # Step 2: Marginal absolute frequencies n_i. and n_.j
  x_absolute <- rowSums(n_ij)
  y_absolute <- colSums(n_ij)
  # Step 3: Marginal relative frequencies f_i. and f_.j
  return(list(
    N = N, X_abs = x_absolute, Y_abs = y_absolute,
    X_rel = x_absolute / N, Y_rel = y_absolute / N
  ))
}

#' Conditional distributions of a contingency table
#'
#' Computes every conditional distribution of a contingency table: Y given
#' each value of X (rows) and X given each value of Y (columns).
#'
#' @section Theory & Exam Note:
#' Conditional distribution = one row (or column) divided by its total:
#' Y | X = x_i :  f(y_j | x_i) = n_ij / n_i.     (each ROW sums to 1)
#' X | Y = y_j :  f(x_i | y_j) = n_ij / n_.j     (each COLUMN sums to 1)
#'
#' @param tab Table of frequencies n_ij (no empty row or column).
#' @return List(Y_given_X, X_given_Y): two matrices of relative frequencies.
#' @examples
#' tab <- matrix(c(20, 10, 15, 30, 25, 10), nrow = 2, byrow = TRUE)
#' pipsa_cond_distributions(tab)
#' @section All-in-one:
#' Gives at once every conditional distribution that [pipsa_cond_dist_gen()]
#' computes one by one.
#' @export
pipsa_cond_distributions <- function(tab) {
  # Step 1: Plain matrix, row totals n_i. and column totals n_.j
  n_ij <- unclass(as.matrix(tab))
  row_totals <- rowSums(n_ij)
  column_totals <- colSums(n_ij)
  # Step 2: Divide each row by its total, each column by its total
  y_given_x <- n_ij / row_totals
  x_given_y <- sweep(n_ij, 2, column_totals, "/")
  return(list(Y_given_X = y_given_x, X_given_Y = x_given_y))
}

#' Expected frequencies under independence
#'
#' Computes the frequencies a contingency table would have if X and Y were
#' independent: e_ij = n_i. * n_.j / N.
#'
#' @section Theory & Exam Note:
#' Frequencies the table WOULD have if X and Y were independent:
#' e_ij = n_i. * n_.j / N
#' They keep the same marginal totals as the observed table.
#' Dependencies: pipsa_expected_from_marginals().
#'
#' @param tab Table of frequencies n_ij.
#' @return A matrix of expected frequencies e_ij.
#' @examples
#' tab <- matrix(c(20, 10, 15, 30, 25, 10), nrow = 2, byrow = TRUE)
#' pipsa_expected_frequencies(tab)
#' @export
pipsa_expected_frequencies <- function(tab) {
  # Step 1: Plain matrix
  n_ij <- unclass(as.matrix(tab))
  # Step 2: e_ij = n_i. * n_.j / N from the row and column totals
  expected <- pipsa_expected_from_marginals(rowSums(n_ij), colSums(n_ij))
  dimnames(expected) <- dimnames(n_ij)
  return(expected)
}

#' Regression line of X on Y
#'
#' Fits the least-squares line x = a + b * y that predicts X from Y, and
#' also returns the line of Y on X.
#'
#' @section Theory & Exam Note:
#' Least-squares line that predicts X from Y:   x = a + b * y
#' b = s_xy / s_y^2            a = mean_x - b * mean_y
#' Solving for y gives the SAME line as  y = a_y + b_y * x  with
#' b_y = 1 / b       a_y = -a / b
#' Both regression lines cross at (mean_x, mean_y) and r^2 = b_yx * b_xy.
#' PREDICTIONS (no ambiguity):
#' $predict(y_val) = $predict_x_given_y(y_val) = a + b * y_val   -> gives X
#' $predict_y_given_x(x_val) = a_y + b_y * x_val                 -> gives Y
#' ERRORS:
#' SSE, MSE, RMSE, R2 : measured on Y (original scale) with the
#' line y = a_y + b_y * x, as in the other models.
#' SSE_x, MSE_x, RMSE_x : errors of predicting X from Y with
#' x = a + b * y. The R2 of THIS regression is r2.
#' Dependencies: pipsa_trunc4().
#'
#' @param x Numeric vector of observations of X.
#' @param y Numeric vector of observations of Y, paired with `x`.
#' @return List(a, b, a_y, b_y, r2, SSE, MSE, RMSE, R2, SSE_x, MSE_x, RMSE_x,
#'   equation, equation_y, predict, predict_x_given_y, predict_y_given_x); a and
#'   b belong to x = a + b * y.
#' @examples
#' pipsa_regression_x_on_y(c(1, 2, 3, 4, 5), c(2.1, 3.9, 6.2, 7.8, 10.1))
#' @export
pipsa_regression_x_on_y <- function(x, y) {
  # Step 1: N, means, covariance and variances (all divide by N)
  N <- length(x)
  mean_x <- mean(x)
  mean_y <- mean(y)
  cov_xy <- sum((x - mean_x) * (y - mean_y)) / N
  var_x <- sum((x - mean_x)^2) / N
  var_y <- sum((y - mean_y)^2) / N
  # Step 2: Line x = a + b*y and the same line written as y = a_y + b_y*x
  b <- cov_xy / var_y
  a <- mean_x - b * mean_y
  b_y <- 1 / b
  a_y <- -a / b
  # Step 3: Errors on Y (line y = a_y + b_y*x) and errors on X (line x = a + b*y)
  SSE <- sum((y - (a_y + b_y * x))^2)
  MSE <- SSE / N
  R2 <- 1 - MSE / var_y
  SSE_x <- sum((x - (a + b * y))^2)
  MSE_x <- SSE_x / N
  # Step 4: r^2 = b_yx * b_xy, equations and prediction functions
  r2 <- cov_xy^2 / (var_x * var_y)
  equation <- sprintf("x = %.4f + (%.4f)*y", pipsa_trunc4(a), pipsa_trunc4(b))
  equation_y <- sprintf("y = %.4f + (%.4f)*x", pipsa_trunc4(a_y), pipsa_trunc4(b_y))
  predict_x_given_y <- function(y_val) a + b * y_val
  predict_y_given_x <- function(x_val) a_y + b_y * x_val
  return(list(
    a = a, b = b, a_y = a_y, b_y = b_y, r2 = r2, SSE = SSE, MSE = MSE,
    RMSE = sqrt(MSE), R2 = R2, SSE_x = SSE_x, MSE_x = MSE_x, RMSE_x = sqrt(MSE_x),
    equation = equation, equation_y = equation_y,
    predict = predict_x_given_y, predict_x_given_y = predict_x_given_y,
    predict_y_given_x = predict_y_given_x
  ))
}

#' Polynomial regression
#'
#' Fits a polynomial y = a + b * x + c * x^2 + ... of any degree by least
#' squares. Note that `$a` is the constant and `$c` the x^2 coefficient
#' (the opposite of `pipsa_model_func(fitting = "q")`).
#'
#' @section Theory & Exam Note:
#' Polynomial model (default quadratic)  y = a + b * x + c * x^2 + ...
#' Least squares in matrix form, M = columns (1, x, x^2, ...):
#' `coefficients = solve( t(M) %*% M ) %*% t(M) %*% y`
#' (the "normal equations"). Errors on the ORIGINAL y.
#' Dependencies: pipsa_trunc4().
#'
#' @param x Numeric vector of observations of X.
#' @param y Paired data (at least degree + 1 different x).
#' @param degree Degree of the polynomial (2 = quadratic).
#' @return List(coefficients, a, b, c, SSE, MSE, RMSE, R2, equation, predict); c
#'   is NA when degree = 1.
#' @examples
#' x <- c(1, 2, 3, 4, 5, 6)
#' y <- c(3, 7, 13, 21, 31, 43)
#' pipsa_regression_polynomial(x, y, degree = 2)
#' @export
pipsa_regression_polynomial <- function(x, y, degree = 2) {
  # Step 1: Matrix M with columns 1, x, x^2, ...
  N <- length(x)
  M <- outer(x, 0:degree, "^")
  # Step 2: Normal equations (t(M) M) coefficients = t(M) y
  coefficients <- drop(solve(t(M) %*% M, t(M) %*% y))
  # Step 3: Errors on the ORIGINAL Y
  SSE <- sum((y - drop(M %*% coefficients))^2)
  MSE <- SSE / N
  R2 <- 1 - MSE / (sum((y - mean(y))^2) / N)
  # Step 4: Equation text "y = (a) + (b)*x + (c)*x^2"
  x_terms <- c("", "*x", if (degree >= 2) paste0("*x^", 2:degree))
  equation <- paste("y =", paste0("(", sprintf("%.4f", pipsa_trunc4(coefficients)), ")", x_terms, collapse = " + "))
  predict_function <- function(x_new) drop(outer(x_new, 0:degree, "^") %*% coefficients)
  return(list(
    coefficients = coefficients, a = coefficients[1], b = coefficients[2], c = coefficients[3],
    SSE = SSE, MSE = MSE, RMSE = sqrt(MSE), R2 = R2,
    equation = equation, predict = predict_function
  ))
}

#' Regression of any model linear in its coefficients
#'
#' Fits by least squares any model that is linear in its coefficients,
#' Y = c1 * M1 + c2 * M2 + ..., given the columns M_j of the design matrix.
#'
#' @section Theory & Exam Note:
#' Any model LINEAR IN ITS COEFFICIENTS:  Y = c1 * M1 + c2 * M2 + ...
#' where each column Mj is a function of the data that YOU build.
#' WEIGHTED normal equations (W = diagonal matrix with the frequencies w_i):
#' `coefficients = solve( t(M) %*% W %*% M ) %*% t(M) %*% W %*% Y`
#' Without w every row counts once (W = identity).
#' Example  Z = c + d * ln(X * Y):
#'   M <- cbind(1, log(x * y)),  Y_vector <- z
#' Example  y = a + b * x + c * ln(x):  M <- cbind(1, x, log(x))
#' JOINT FREQUENCY TABLE: one row per cell (x_i, y_j) and w = n_ij
#' (see the weights alternative in table_to_vectors()).
#' ERRORS are measured on the ORIGINAL target variable:
#' SSE = sum( w_i * (y_orig_i - yhat_orig_i)^2 )     MSE = SSE / N
#' R2  = 1 - MSE / s_n^2(y_orig)        (N = sum(w), s_n^2 divides by N)
#' * Target NOT transformed (Z = c + d * ln(X * Y)): leave y_orig = NULL, the
#' errors are measured on Y_vector itself.
#' * Target transformed (Y_vector = ln(y) or 1/y): give the raw data in
#' y_orig and the back-transformation in inverse, so that
#' `yhat_orig = inverse(M %*% coefficients)`. For example:
#' ln(y) -> inverse = exp         1/y -> inverse = function(v) 1 / v
#' Dependencies: pipsa_trunc4().
#'
#' @param X_matrix Matrix M, one column per term (add a column of 1s if the
#'   model has a constant).
#' @param Y_vector The variable that is fitted.
#' @param w Optional frequency of each row of M.
#' @param y_orig Optional raw target on its original scale.
#' @param inverse Optional function that undoes the transformation of Y_vector
#'   (default: none).
#' @return List(coefficients, a, b, SSE, MSE, RMSE, R2, equation, predict); a =
#'   first coefficient, b = second one. predict(new_matrix) needs a matrix with
#'   the same columns and returns the prediction on the ORIGINAL scale (inverse
#'   already applied).
#' @examples
#' # y = a + b*sqrt(x)
#' x <- c(1, 4, 9, 16)
#' pipsa_regression_custom_linear(cbind(1, sqrt(x)), c(3, 5.1, 6.9, 9))
#' @export
pipsa_regression_custom_linear <- function(X_matrix, Y_vector, w = NULL, y_orig = NULL, inverse = NULL) {
  # Step 1: Matrix M, frequencies (all 1 if w = NULL) and total N
  M <- as.matrix(X_matrix)
  if (is.null(w)) w <- rep(1, nrow(M))
  N <- sum(w)
  # Step 2: Weighted normal equations (t(M) W M) coefficients = t(M) W Y
  coefficients <- drop(solve(t(M) %*% (w * M), t(M) %*% (w * Y_vector)))
  # Step 3: Original target and back-transformation (nothing if not given)
  if (is.null(y_orig)) y_orig <- Y_vector
  if (is.null(inverse)) inverse <- function(v) v
  fitted_original <- inverse(drop(M %*% coefficients))
  # Step 4: Errors on the ORIGINAL scale: R2 = 1 - MSE / s_n^2(y_orig)
  SSE <- sum(w * (y_orig - fitted_original)^2)
  MSE <- SSE / N
  mean_original <- sum(w * y_orig) / N
  var_original <- sum(w * (y_orig - mean_original)^2) / N
  R2 <- 1 - MSE / var_original
  # Step 5: Equation text "Y = (c1)*M1 + (c2)*M2 + ..." and prediction function
  equation <- paste("Y =", paste0("(", sprintf("%.4f", pipsa_trunc4(coefficients)), ")*M", seq_along(coefficients), collapse = " + "))
  predict_function <- function(new_matrix) inverse(drop(as.matrix(new_matrix) %*% coefficients))
  return(list(
    coefficients = coefficients, a = coefficients[1], b = coefficients[2],
    SSE = SSE, MSE = MSE, RMSE = sqrt(MSE), R2 = R2,
    equation = equation, predict = predict_function
  ))
}

#' Explained and residual variance
#'
#' Splits the variance of Y into the part explained by the regression and
#' the residual part, from R^2 or from the MSE.
#'
#' @section Theory & Exam Note:
#' In a regression the total variance of Y splits in two parts:
#' var_y = var_explained + var_residual
#' var_explained = R^2 * var_y          (what the model explains)
#' var_residual  = MSE = (1 - R^2) * var_y   (what it does not explain)
#' so  R^2 = var_explained / var_y = 1 - MSE / var_y.
#' If you know R^2 (is_r2 = TRUE) you get the MSE; if you know the MSE
#' (is_r2 = FALSE) you get R^2 and the explained variance.
#' Variances divide by N (UMA rule).
#'
#' @param var_y Total variance of Y.
#' @param r2_or_mse R^2 or MSE depending on is_r2.
#' @param is_r2 TRUE if the second argument is R^2, FALSE if it is the MSE.
#' @return List(var_y, var_explained, var_residual, r2).
#' @examples
#' pipsa_variance_decomposition(var_y = 25, r2_or_mse = 0.64)
#' pipsa_variance_decomposition(var_y = 25, r2_or_mse = 9, is_r2 = FALSE)
#' @export
pipsa_variance_decomposition <- function(var_y, r2_or_mse, is_r2 = TRUE) {
  # Step 1: Get R^2 (from the MSE if that is what we were given)
  r2 <- if (is_r2) r2_or_mse else 1 - r2_or_mse / var_y
  # Step 2: Explained variance = R^2 * var_y
  var_explained <- r2 * var_y
  # Step 3: Residual variance (MSE) = what is left of the total variance
  var_residual <- var_y - var_explained
  return(list(var_y = var_y, var_explained = var_explained, var_residual = var_residual, r2 = r2))
}

#' Regression line after a change of variables
#'
#' Computes the regression line of Y' on X' when X' = cx * X + dx and
#' Y' = cy * Y + dy, from the line of Y on X.
#'
#' @section Theory & Exam Note:
#' Original line  Y = a + b * X.
#' New variables  X' = cx * X + dx,  Y' = cy * Y + dy.
#' Isolate  X = (X' - dx) / cx  and  Y = (Y' - dy) / cy  and substitute:
#' (Y' - dy) / cy = a + b * (X' - dx) / cx
#' Solving for Y' gives the new line  Y' = a' + b' * X'  with
#' b' = b * cy / cx
#' a' = cy * a + dy - b' * dx
#' Changing the origin (dx, dy) only moves the intercept; changing the
#' scale (cx, cy) also changes the slope.
#'
#' @param a_old Intercept of the original line of Y on X.
#' @param b_old Slope of the original line of Y on X.
#' @param cx Coefficient that multiplies X in X' = cx * X + dx.
#' @param dx Constant added in X' = cx * X + dx.
#' @param cy Coefficient that multiplies Y in Y' = cy * Y + dy.
#' @param dy Constant added in Y' = cy * Y + dy.
#' @return List(a_new, b_new).
#' @examples
#' pipsa_transform_reg_coefs(
#'   a_old = 2, b_old = 0.5, cx = 0, dx = 2, cy = 10, dy = 3
#' )
#' @export
pipsa_transform_reg_coefs <- function(a_old, b_old, cx, dx, cy, dy) {
  # Step 1: New slope b' = b * cy / cx
  b_new <- b_old * cy / cx
  # Step 2: New intercept a' = cy * a + dy - b' * dx
  a_new <- cy * a_old + dy - b_new * dx
  return(list(a_new = a_new, b_new = b_new))
}

#' Contingency table of independent variables
#'
#' Builds the joint frequencies of two independent variables from their
#' marginal totals: n_ij = n_i. * n_.j / N.
#'
#' @section Theory & Exam Note:
#' If X and Y are independent, the joint relative frequency is the product
#' of the marginal ones: f_ij = f_i. * f_.j. Multiplying by N:
#' e_ij = (row_total_i * col_total_j) / N
#' with N = sum(row_totals) = sum(col_totals) (both sums must be equal).
#' This is the table of EXPECTED frequencies under independence.
#' With a real table use row_totals = rowSums(table), col_totals =
#' colSums(table).
#'
#' @param row_totals Marginal totals of X (rows).
#' @param col_totals Marginal totals of Y (columns).
#' @return The matrix of expected frequencies e_ij (rows = X, columns = Y).
#' @examples
#' pipsa_expected_from_marginals(c(45, 65), c(50, 40, 20))
#' @export
pipsa_expected_from_marginals <- function(row_totals, col_totals) {
  # Step 1: Total number of data
  N <- sum(row_totals)
  # Step 2: e_ij = row_total_i * col_total_j / N for every cell
  expected <- outer(row_totals, col_totals) / N
  return(expected)
}
