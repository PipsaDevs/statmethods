# MAKE SURE YOU HAVE BOTH OF THESE PACKAGES INSTALLED!
# (Ryacas and dplyr. They are only in Suggests in DESCRIPTION, so the rest of
# statmethods still installs and loads on a PC without them; you need them
# just for pipsa_integrate(). Ryacas is called as Ryacas:: so this file
# also works when you just source() it or copy-paste it.)

# Teach Ryacas how to handle the e^(-x^2) integral.
# This has to run in the R session that integrates, not when the package is
# installed, and only once: yacas errors if you define the Erf rules twice.
.pipsa_yacas_setup <- function() {
  if (!requireNamespace("Ryacas", quietly = TRUE)) {
    stop("pipsa_integrate() needs Ryacas: install.packages(\"Ryacas\")")
  }
  Ryacas::yac_silent("Integrate(x) x;") # loads yacas' integration rules
  # Already taught in this session? Then don't do it again
  if (!grepl("Integrate", Ryacas::yac_str("Integrate(x) Exp(-x^2)"))) {
    return(invisible(NULL))
  }
  Ryacas::yac_silent(
    "10 # AntiDeriv(_x, Exp(-(_x)^2)) <-- (Sqrt(Pi) / 2) * Erf(x);"
  )
  Ryacas::yac_silent("10 # Erf(0) <-- 0;")
  Ryacas::yac_silent("10 # Erf(Infinity) <-- 1;")
  Ryacas::yac_silent("10 # Erf(-Infinity) <-- -1;")
  Ryacas::yac_silent("10 # Erf(-(_x)) <-- -Erf(x);")
  invisible(NULL)
}

#' Error function
#'
#' Computes the Gauss error function,
#' \eqn{erf(x) = \frac{2}{\sqrt{\pi}} \int_0^x e^{-t^2} dt}{
#' erf(x) = 2/sqrt(pi) * integral from 0 to x of exp(-t^2) dt},
#' using the normal distribution:
#' \eqn{erf(x) = 2 \Phi(x \sqrt{2}) - 1}{erf(x) = 2 * pnorm(x * sqrt(2)) - 1}.
#'
#' `pipsa_integrate()` needs it: the integral of `exp(-x^2)` that Ryacas
#' gives back is `(Erf(x) * sqrt(pi)) / 2`, so the integrated function calls
#' `Erf()` when you evaluate it. It's named `Erf` with a capital E because
#' that's the name Ryacas uses, so don't rename it.
#'
#' @param x A number or numeric vector
#' @return The error function of `x`, a value between -1 and 1
#' @examples
#' Erf(0) # 0
#' Erf(1) # 0.8427008
#' Erf(-1) # -0.8427008, it's an odd function
#' Erf(Inf) # 1
#' sqrt(pi) / 2 * Erf(1) # integral of exp(-x^2) from 0 to 1, 0.7468241
#' @export
Erf <- function(x) 2 * pnorm(x * sqrt(2)) - 1 # nolint: object_name_linter.

#' Analytical integration of a function
#'
#' Integrates a function f with respect to the chosen variable
#'
#' @param f The piece-wise function to integrate (using case_when)
#' @param var The variable to integrate, without strings
#' @return The integrated function, which can be evaluated at any point
#' @examples
#' \dontrun{
#' # HOW TO USE THE FUNCTION:
#'
#' # FIRST DEFINE THE FUNCTION YOU WANT TO INTEGRATE USING CASE_WHEN()
#' f <- function(x) {
#'   case_when(
#'     -1 <= x & x <= 1 ~ exp(-x^2),
#'     1 < x & x <= 2 ~ a * x,
#'     TRUE ~ 0
#'   )
#' }
#'
#' # NEXT INTEGRATE IT USING pipsa_integrate()
#' int_f <- pipsa_integrate(f, x)
#'
#' # Define any variable in the code
#' a <- 3
#'
#' # Use it like a normal function!
#' int_f(2) # (2^2 * 3) / 2 = 6
#' int_f(1) # sqrt(pi) / 2 * Erf(1) = 0.7468241
#' }
#' @export
pipsa_integrate <- function(f, var) {
  .pipsa_yacas_setup()

  # this way the input can be just simply x instead of "x",
  # making life easier for the user hell yea :sunglasses: :thumbs_up: XDXDXD
  var_name <- as.character(substitute(var))
  # create the symbolic x that will be used to integrate
  x_symbolic <- Ryacas::ysym(var_name)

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
        sym_env[[sym]] <- Ryacas::ysym(sym)
      }

      # Evaluate the expression in the symbolic environment
      # Doing this, it gives symbolic definitions to the variables expr.
      expr_sym <- eval(expr, envir = sym_env)

      # Check if the expression is numeric (for instance, a constant)
      # If it is, it will be converted to a "symbolic variable" using ysym()
      # So that the integration function works properly.
      # Otherwise it would throw an error
      if (is.numeric(expr_sym)) {
        expr_sym <- Ryacas::ysym(expr_sym)
      }

      # Integrate the expression with respect to the symbolic variable
      integral <- Ryacas::simplify(Ryacas::integrate(expr_sym, x_symbolic))

      # Handles ranges so that the output is more clear
      # When ranges == true, it means that it's for the rest of the function
      if (ranges == "TRUE") {
        ranges <- "else"
      }

      # Handles ranges so that the output is more clear
      # ("-1 <= x & x <= 1" -> "-1 <= x <= 1", for any variable name)
      ranges <- gsub(paste0("& ", var_name, " "), "", ranges, fixed = TRUE)

      # Print information
      print(paste(
        "Integral of |", deparse(expr),
        "| over (", ranges,
        ") is:", Ryacas::as_r(integral)
      ))

      # Transform the integral into an R expression and return it as a formula
      r_expr <- Ryacas::as_r(integral)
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

  # The integral of exp(-x^2) calls Erf(), so give new_f its own Erf: then it
  # works even when statmethods isn't attached, and bundle() copies Erf too
  out_env <- new.env(parent = environment(f))
  out_env$Erf <- Erf
  environment(new_f) <- out_env
  new_f
}
