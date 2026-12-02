# MAKE SURE YOU HAVE BOTH OF THESE PACKAGES INSTALLED!
library(Ryacas)
library(dplyr)

# Teach Ryacas how to handle the e^(-x^2) integral.
yac_silent("Integrate(x) x;")
yac_silent("10 # AntiDeriv(_x, Exp(-(_x)^2)) <-- (Sqrt(Pi) / 2) * Erf(x);")
yac_silent("10 # Erf(0) <-- 0;")
yac_silent("10 # Erf(Infinity) <-- 1;")
yac_silent("10 # Erf(-Infinity) <-- -1;")
yac_silent("10 # Erf(-(_x)) <-- -Erf(x);")

Erf <- function(x) 2 * pnorm(x * sqrt(2)) - 1

#' Analytical integration of a function
#'
#' Integrates a function f with respect to the chosen variable
#'
#' @param f The piece-wise function to integrate (using case_when)
#' @param var The variable to integrate, without strings
#' @return The integrated function, which can be evaluated at any point
pipsa_integrate <- function(f, var) {
  # this way the input can be just simply x instead of "x",
  # making life easier for the user hell yea :sunglasses: :thumbs_up: XDXDXD
  var_name <- as.character(substitute(var))
  # create the symbolic x that will be used to integrate
  x_symbolic <- ysym(var_name)

  # create fake case_when() to access the formula's ranges and expressions.
  # for this, we will create a new environment for our new case_when

  # this will make sure that we are intercepting
  # case_when (from the f function)
  env <- new.env(parent = environment(f))

  # this is the piece of code that will
  # intercept the normal case_when function.
  env$case_when <- function(...) {
    # lapply applies a function over a list.
    # The calls at the end of the function will be stored
    # in the list.
    new_formulas <- lapply(list(...), function(fm) {
      ranges <- deparse(fm[[2]]) # this will get the ranges of the case_when
      expr <- fm[[3]] # this will get the expressions of the case

      # create a new environment for the symbolic variables
      sym_env <- new.env(parent = environment(f))
      # Get all the variables in the expression
      # and create a symbolic variable for each of them
      for (sym in unique(c(all.vars(expr)))) {
        # creates aforementioned symbolic variable and inserts it
        # in the... aforementioned environment
        sym_env[[sym]] <- ysym(sym)
      }

      # Evaluate the expression in the symbolic environment
      # Doing this, it gives symbolic definitions to the variables expr.
      expr_sym <- eval(expr, envir = sym_env)

      # Check if the expression is numeric (for instance, a constant)
      # If it is, it will be converted to a "symbolic variable" using ysym()
      # So that the integration function works properly.
      # Otherwise it would throw an error
      if (is.numeric(expr_sym)) {
        expr_sym <- ysym(expr_sym)
      }

      # Integrate the expression with respect to the symbolic variable
      integral <- simplify(integrate(expr_sym, x_symbolic))

      # Handles ranges so that the output is more clear
      # When ranges == true, it means that it's for the rest of the function
      if (ranges == "TRUE") {
        ranges <- "else"
      }

      # Handles ranges so that the output is more clear
      if (grepl("& x", ranges)) {
        ranges <- gsub("& x ", "", ranges)
      }

      # Print information
      print(paste(
        "Integral of |", deparse(expr),
        "| over (", ranges,
        ") is:", as_r(integral)
      ))

      # Transform the integral into an R expression and return it as a formula
      r_expr <- as_r(integral)
      if (is.expression(r_expr)) {
        r_expr <- r_expr[[1]]
      }

      # Return new formula with the original range and the integrated expression
      # Output of this will be something like:
      # "fm[[2]] ~ r_expr"
      call("~", fm[[2]], r_expr)
    })


    # Returns the function that can be evaluated by R.
    as.call(c(list(quote(case_when)), new_formulas))
  }

  f_copy <- f
  # Set the environment of f_copy to the one we just created
  # so that it uses our case_when function.
  environment(f_copy) <- env

  # By copying f into new_f, we keep its arguments
  # later when we use the body function
  new_f <- f

  # Run f_copy() so it uses our custom case_when() function,
  # which returns a new case_when(...) function.
  # Then, it assign that returned call as the body of new_f.
  body(new_f) <- f_copy()
  new_f
}

# HOW TO USE THE FUNCTION:

# FIRST DEFINE THE FUNCTION YOU WANT TO INTEGRATE USING CASE_WHEN()
f <- function(x) {
  case_when(
    -1 <= x & x <= 1 ~ exp(-x^2),
    1 < x & x <= 2 ~ a * x,
    TRUE ~ 0
  )
}

# NEXT INTEGRATE IT USING pipsa_integrate()
F <- pipsa_integrate(f, x)

# Define any variable in the code
a <- 3

# Use it like a normal function!
print(F(2)) # (2^2 * 3) / 2
print(F(1)) # square root of pi divided by two * Erf(1)
