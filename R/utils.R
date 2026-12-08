# ========================================================================
# GENERAL FUNCTIONS (shared by every chapter)
#
# Single home for the helpers that used to be copy-pasted into several
# chapter files. Define a helper here once instead of duplicating it:
# R loads R/ files alphabetically, so a duplicate silently overrides the
# other copy.
# ========================================================================

#' Print
#'
#' Prints a number/series of numbers with the
#' correct rounding to do the exam faster.
#'
#' @section Theory & Exam Note:
#' All course calculations must keep at least 4 decimal places; check whether
#' Moodle requires 4-decimal truncation (cutting) rather than rounding before
#' typing the final value (see \code{pipsa_trunc4()}).
#'
#' @param x A number or series of numbers we want to print. Non-numeric
#' values are printed as they are.
#' @param string A string to print before the number (default is empty)
#' @param round The number of decimals to round to (default is 5)
#' @param reverse Logical; if TRUE prints the number before \code{string}
#' @param digits Significant digits used when printing a vector (default 15,
#' so nothing is hidden by R's default of 7)
#' @return The number printed on the console with correct rounding
#' @examples
#' pipsa_print(3.14159)
#' pipsa_print(c(1.234567, 2.345678), "Values:", round = 3)
#' pipsa_print(42, "units", reverse = TRUE)
#' @export
pipsa_print <- function(x, string = "", round = 5, reverse = FALSE,
                        digits = 15) {
  val <- if (is.numeric(x)) base::round(x, round) else x
  if (length(x) > 1) {
    print(string)
    print(val, digits = digits)
  } else {
    if (reverse == TRUE) {
      print(paste(val, string))
    } else {
      print(paste(string, val))
    }
  }
}

#' Truncate to 4 decimals (Moodle)
#'
#' Cut any numeric result to 4 decimals for Moodle (never round).
#'
#' @section Theory & Exam Note:
#' sign(x) * trunc(abs(x) * 1e4 + 1e-8) / 1e4
#' + 1e-8 fixes IEEE float undershoot like 0.29 * 1e4 = 2899.9999999999995.
#'
#' @param x Numeric scalar or vector.
#' @return Numeric value(s) truncated to 4 decimals.
#' @examples
#' pipsa_trunc4(0.968061153) # 0.968
#' @export
pipsa_trunc4 <- function(x) {
  # ---- [CORE MATH] ----
  res <- sign(x) * trunc(abs(x) * 1e4 + 1e-8) / 1e4
  res + 0
}

#' Show
#'
#' Print exact value AND Moodle 4-decimal truncated value at once.
#'
#' @section Theory & Exam Note:
#' Dependencies: none (self-contained).
#'
#' @param x Numeric, vector, or list/data.frame.
#' @param label Optional text printed before the values.
#' @param digits Significant digits used for the exact values (default 15).
#' @return Prints summary to console and returns x invisibly.
#' @examples
#' pipsa_show(c(lower = 1.23456789, upper = 2.3456789), "95% CI:")
#' pipsa_show(list(mean = 3.14159265, n = 10))
#' @export
pipsa_show <- function(x, label = "", digits = 15) {
  # ---- [OUTPUT] ----
  op <- options(digits = digits)
  on.exit(options(op), add = TRUE)
  tr <- function(v) sign(v) * trunc(abs(v) * 1e4 + 1e-8) / 1e4 + 0
  if (nzchar(label)) cat(label, "\n", sep = "")

  if (is.list(x)) {
    for (nm in names(x)) {
      val <- x[[nm]]
      if (is.numeric(val) && length(val) > 0) {
        cat("  ", nm, ": exact = ", paste(val, collapse = ", "),
          " | Moodle = ", paste(sprintf("%.4f", tr(val)), collapse = ", "),
          "\n",
          sep = ""
        )
      } else if (is.character(val) || is.logical(val)) {
        cat("  ", nm, ": ", paste(val, collapse = ", "), "\n", sep = "")
      }
    }
  } else if (is.numeric(x)) {
    nms <- names(x)
    if (!is.null(nms)) {
      for (i in seq_along(x)) {
        cat("  ", nms[i], ": exact = ", x[i],
          " | Moodle = ", sprintf("%.4f", tr(x[i])), "\n",
          sep = ""
        )
      }
    } else {
      cat("exact = ", paste(x, collapse = ", "),
        " | Moodle = ", paste(sprintf("%.4f", tr(x)), collapse = ", "), "\n",
        sep = ""
      )
    }
  } else {
    cat(paste(x, collapse = ", "), "\n")
  }
  invisible(x)
}

#' Parse
#'
#' Convert pasted Moodle numbers into a clean numeric vector c(...).
#'
#' @section Theory & Exam Note:
#' Replaces Unicode minus and non-breaking spaces.
#' If your copied text uses decimal commas ("12,5 13,2"), set dec = ",".
#'
#' @param text_string Character string with the numbers as copied from Moodle or
#'   a PDF.
#' @param dec "." default or ",".
#' @return Numeric vector.
#' @examples
#' x <- pipsa_parse("2.2, 2.66, 2.74")
#' x <- pipsa_parse("12,5 13,2", dec = ",")
#' @export
pipsa_parse <- function(text_string, dec = ".") {
  # ---- [1. GUARDS & CLEANING] ----
  s <- gsub("−", "-", text_string, fixed = TRUE)
  s <- gsub(" ", " ", s, fixed = TRUE)
  if (dec == ",") {
    s <- gsub(",", ".", s, fixed = TRUE)
  } else if (grepl("[0-9],[0-9]", s)) {
    warning(
      "Comma detected between digits; ",
      "if it is a decimal separator, use dec = ','"
    )
  }

  # ---- [2. CORE PARSE] ----
  s <- gsub("[;\t\r\n]+|,+", " ", s)
  s <- trimws(gsub(" +", " ", s))
  vals <- as.numeric(strsplit(s, " ", fixed = TRUE)[[1]])

  # ---- [3. OUTPUT GUARD] ----
  if (anyNA(vals)) {
    warning("NA values produced during parsing; check input string")
  }
  vals
}

#' Obtain Function from Model Coefficients
#'
#' Creates a string from a linear model's coefficients
#' in the form "intercept + slope * x".
#'
#' @param model A model (obtained from lm())
#' @param y_on_x A boolean to determine whether
#' the model is y on x or x on y. Default: TRUE (meaning it's y on x)
#' @return A string representation of the linear function.
#' @examples
#' pipsa_obtain_function_from_model(lm(c(1, 2, 3) ~ c(4, 5, 6)))
#' @export
pipsa_obtain_function_from_model <- function(model, y_on_x = TRUE) {
  intercept <- round(model$coefficients[1], 5)
  xslope <- round(model$coefficients[2], 5)

  if (xslope >= 0) {
    if (y_on_x == TRUE) {
      print(paste("y =", intercept, "+", xslope, "x"))
    } else {
      print(paste("x =", intercept, "+", xslope, "y"))
    }
  } else {
    if (y_on_x == TRUE) {
      print(paste("y =", intercept, " ", xslope, "x"))
    } else {
      print(paste("x =", intercept, " ", xslope, "y"))
    }
  }
}

#' Obtain regression line from model coefficient
#'
#' Alias function. Creates a string from a linear model's coefficients
#' in the form "intercept + slope * x".
#'
#' @param model A model (obtained from lm())
#' @param y_on_x A boolean to determine whether
#' the model is y on x or x on y. Default: TRUE (meaning it's y on x)
#' @return A string representation of the linear function.
#' @examples
#' pipsa_regression_line_from_model(lm(c(1, 2, 3) ~ c(4, 5, 6)))
#' @export
pipsa_regression_line_from_model <- function(model, y_on_x = TRUE) {
  # alias function
  pipsa_obtain_function_from_model(model, y_on_x)
}

#' Plot function from model
#'
#' Gets a model and plots the function
#'
#' @param model A model (obtained from lm())
#' @param col The color of the line. Default: "red"
#' @param line_width The width of the line. Default: 2
#' @param y_on_x A boolean to determine whether
#' the model is y on x or x on y. Default: TRUE (meaning it's y on x)
#' @return The representation of the function in a plot
#' @examples
#' pipsa_plot_from_model(lm(c(1, 2, 3) ~ c(4, 5, 6)), "red", 2)
#' @export
pipsa_plot_from_model <- function(
  model,
  col = "red",
  line_width = 2,
  y_on_x = TRUE
) {
  coef <- coef(model)

  if (y_on_x == TRUE) {
    abline(a = coef[1], b = coef[2], col = col, lwd = line_width)
  } else {
    abline(a = -coef[1] / coef[2], b = 1 / coef[2], col = col, lwd = line_width)
  }
}

#' Plot point
#'
#' Gets coordinates for a point and plots it
#'
#' @param x X coordinate of the point.
#' @param y Y coordinate of the point.
#' @param color The color of the point
#' @param pch The "shape" of the point
#' @param cex The "thickness" of the point
#' @return The point plotted on the plot
#' @examples
#' pipsa_plot_point(2, 3, 19, 1.5)
#' @export
pipsa_plot_point <- function(x, y, color = "black", pch = 19, cex = 1.5) {
  points(x, y, col = color, pch = pch, cex = cex)
}
