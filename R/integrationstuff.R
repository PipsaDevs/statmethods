library(Ryacas)
library(dplyr)

yac_silent("Integrate(x) x;")
yac_silent("10 # AntiDeriv(_x, Exp(-(_x)^2)) <-- (Sqrt(Pi) / 2) * Erf(x);")
yac_silent("10 # Erf(0) <-- 0;")
yac_silent("10 # Erf(Infinity) <-- 1;")
yac_silent("10 # Erf(-Infinity) <-- -1;")
yac_silent("10 # Erf(-(_x)) <-- -Erf(x);")

# Erf <- function(x) 2 * pnorm(x * sqrt(2)) - 1
#
# x <- ysym("x")
#
# simplify(integrate(exp(-x^2), x, -Inf, Inf)) # y: Sqrt(Pi)
# res <- simplify(integrate(exp(-x^2), x, -1, 2)) # y: Sqrt(Pi)*Erf(1)
# res
#
# eval(as_r(res))


f <- function(x, a) {
  if (-1 <= x && x <= 0) {
    return(a * (x + 1))
  } else if (0 <= x && x <= 1) {
    return((x - 1)^2)
  } else {
    return(0)
  }
}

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
      expr_sym <- eval(expr, envir = sym_env)
      if (is.numeric(expr_sym)) {
        expr_sym <- ysym(expr_sym)
      }

      # Integrate the expression with respect to the symbolic variable
      integral <- simplify(integrate(expr_sym, x_symbolic))

      if (ranges == "TRUE") {
        ranges <- "else"
      }

      if (grepl("& x", ranges)) {
        ranges <- gsub("& x ", "", ranges)
      }

      # Print information
      print(paste(
        "Integral of |", deparse(expr),
        "| over (", ranges,
        ") is:", as_r(integral)
      ))

      r_expr <- as_r(integral)
      if (is.expression(r_expr)) {
        r_expr <- r_expr[[1]]
      }

      call("~", fm[[2]], r_expr)
    })

    as.call(c(list(quote(case_when)), new_formulas))
  }

  f_copy <- f
  environment(f_copy) <- env

  new_f <- f
  body(new_f) <- f_copy()
  new_f
}

f <- function(x) {
  case_when(
    -1 <= x & x <= 0 ~ a * (x + 1),
    0 <= x & x <= 1 ~ (x - 1)^2,
    TRUE ~ 0
  )
}

pipsa_integrate(f, x)

int_form <- pipsa_integrate(f, x)

a <- 2

print(int_form(1))
