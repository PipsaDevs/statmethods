### CHAPTER 5 HELPERS (used by the functions below; paste them too)

#' Theoretical mean and variance of a discrete model
#'
#' Closed formulas: uniform on a..b -> (a + b) / 2 and (k^2 - 1) / 12;
#' uniform on a set of values -> plain mean and variance of the values;
#' Bernoulli -> p and p(1 - p); binomial -> np and np(1 - p); geometric
#' (trials until the first success) -> 1 / p and (1 - p) / p^2; Poisson ->
#' lambda and lambda.
#'
#' @param type One of "uniform", "bernoulli", "binomial", "geometric" or
#'   "poisson".
#' @param a Lower end of a uniform range, or the uniform support when `b` is
#'   `NULL`.
#' @param b Upper end of a uniform range, or `NULL`.
#' @param n Number of trials of the binomial.
#' @param p Success probability (Bernoulli, binomial, geometric).
#' @param lambda Mean of the Poisson.
#' @return List($expectedval, $variance).
#' @noRd
.pipsa_disc_moments <- function(type, a = NULL, b = NULL, n = NULL, p = NULL,
                                lambda = NULL) {
  switch(type,
    uniform = if (is.null(b)) {
      list(expectedval = mean(a), variance = mean((a - mean(a))^2))
    } else {
      list(expectedval = (a + b) / 2, variance = ((b - a + 1)^2 - 1) / 12)
    },
    bernoulli = list(expectedval = p, variance = p * (1 - p)),
    binomial = list(expectedval = n * p, variance = n * p * (1 - p)),
    geometric = list(expectedval = 1 / p, variance = (1 - p) / p^2),
    poisson = list(expectedval = lambda, variance = lambda)
  )
}

#' Integer bounds of an interval
#'
#' Smallest and largest integers inside the interval from `a` to `b`, open or
#' closed at each end. A lower end of `-Inf` becomes 0 and an upper end of
#' `Inf` becomes `top`.
#'
#' @param a Lower end of the interval (may be `-Inf`).
#' @param b Upper end of the interval (may be `Inf`).
#' @param include_a Logical; whether `a` itself is included.
#' @param include_b Logical; whether `b` itself is included.
#' @param top Value used for an infinite upper end (`n` for a binomial).
#' @return Named vector c(lo, hi); the interval has no integers when lo > hi.
#' @noRd
.pipsa_int_bounds <- function(a, b, include_a, include_b, top = Inf) {
  c(
    lo = if (a == -Inf) 0 else if (include_a) ceiling(a) else floor(a) + 1,
    hi = if (b == Inf) top else if (include_b) floor(b) else ceiling(b) - 1
  )
}

#' Probability of an integer range from a cdf
#'
#' P(lo <= X <= hi) = F(hi) - F(lo - 1) for a variable on 0, 1, 2, ...
#'
#' @param cdf Cumulative distribution function of the integer variable.
#' @param lo Smallest integer of the range (>= 0).
#' @param hi Largest integer of the range (may be `Inf`).
#' @return The probability (0 when lo > hi).
#' @noRd
.pipsa_range_prob <- function(cdf, lo, hi) {
  if (lo > hi) {
    return(0)
  }
  (if (is.infinite(hi)) 1 else cdf(hi)) - (if (lo > 0) cdf(lo - 1) else 0)
}

#' Normal approximation with continuity correction
#'
#' P(lo <= X <= hi) ~ P(lo - 0.5 <= Y <= hi + 0.5) with Y ~ N(mu, sd); an
#' infinite end of the original interval stays infinite.
#'
#' @param a Original lower end (only checked for being infinite).
#' @param b Original upper end (only checked for being infinite).
#' @param lo Smallest integer of the range.
#' @param hi Largest integer of the range.
#' @param mu Mean of the approximating Normal.
#' @param sd Standard deviation of the approximating Normal.
#' @return The approximate probability (0 when lo > hi).
#' @noRd
.pipsa_cc_normal <- function(a, b, lo, hi, mu, sd) {
  if (lo > hi) {
    return(0)
  }
  cc_a <- if (is.infinite(a)) -Inf else lo - 0.5
  cc_b <- if (is.infinite(b)) Inf else hi + 0.5
  pnorm(cc_b, mu, sd) - pnorm(cc_a, mu, sd)
}


### DISCRETE FORMULAS ONLY

#' Generate probability distribution map
#'
#' Builds the probability table of a discrete random variable from its values
#' and their probabilities, sorted by value.
#'
#' @section Theory & Exam Note:
#' Builds the probability mass function f(x_i) = P(X = x_i) of a discrete
#' random variable; probabilities must be non-negative and sum to 1.
#'
#' @param x A vector of points x_i marked as references
#' @param p The corresponding probabilities to x_i
#' @param cumulative Logical; if `TRUE`, also add the column `F = cumsum(p)`
#'   with the distribution function at each x_i (default `FALSE`).
#' @return A data frame with columns `x` and `p` sorted by x (and `F` if
#'   `cumulative = TRUE`).
#' @examples
#' pipsa_gen_prob_dist(c(2, 0, 1), c(0.25, 0.25, 0.5))
#' pipsa_gen_prob_dist(0:2, c(1, 2, 1) / 4, cumulative = TRUE)
#' @export
pipsa_gen_prob_dist <- function(x, p, cumulative = FALSE) {
  if (length(x) != length(p) || length(x) == 0) {
    stop("x and p must be non-empty and have the same length")
  }
  if (anyNA(x) || anyNA(p) || any(p < 0)) {
    stop("x and p must not contain NA, and every p must be >= 0")
  }
  if (anyDuplicated(x)) {
    warning("x contains duplicate values; combine their probabilities first")
  }
  ord <- order(x)
  res <- data.frame(
    x = x[ord],
    p = p[ord]
  )
  if (cumulative) res$F <- cumsum(res$p)
  res
}

#' Discrete distribution function generator
#'
#' Generates, starting from the vector of points and their
#' probabilities, a function F(x_i) = P(X <= x_i).
#'
#' @section Theory & Exam Note:
#' F(x) = P(X <= x) is a non-decreasing step function with F(-Inf) = 0 and
#' F(+Inf) = 1. In discrete variables endpoints matter: P(a < X <= b) = F(b) -
#' F(a),
#' whereas P(X = x_i) equals the jump height of F at x_i.
#'
#' @param dat The data frame containing the variables x and p (in any order
#'   of x; it is sorted first)
#' @return The function F(x_i) defined above
#' @examples
#' x <- 0:2
#' p <- c(1, 2, 1) / 4
#' F_x <- pipsa_discrete_dist_fn_gen(pipsa_gen_prob_dist(x, p))
#' F_x(1) # 0.75
#' @export
pipsa_discrete_dist_fn_gen <- function(dat) {
  dat <- dat[order(dat$x), ]
  cump <- c(0, cumsum(dat$p))
  function(q) {
    cump[findInterval(q, dat$x) + 1]
  }
}

#' Probability of a discrete numeric interval
#'
#' Computes the probability that a discrete random variable X falls in an
#' interval with lower bound \code{a} and upper bound \code{b}, supporting open,
#' half-open and closed intervals. Works both with a piecewise distribution
#' function \code{F(x) = P(X <= x)} and with a probability distribution map
#' data frame containing columns \code{x} and \code{p}.
#'
#' For a piecewise CDF \code{F}, left-hand limits \code{F(x-)} are evaluated as
#' \code{F(x - eps)}, so:
#' \itemize{
#'   \item \code{P((a, b)) = F(b-) - F(a)}
#'   \item \code{P([a, b)) = F(b-) - F(a-)}
#'   \item \code{P((a, b]) = F(b) - F(a)}
#'   \item \code{P([a, b]) = F(b) - F(a-)}
#' }
#'
#' @section Theory & Exam Note:
#' Unlike continuous random variables, discrete variables put positive mass on
#' isolated points, so strict (<) and non-strict (<=) inequalities give
#' different probabilities whenever a jump occurs at an endpoint.
#'
#' @param F A piecewise distribution function \code{F(q) = P(X <= q)}, or a
#' probability distribution map data frame with columns \code{x} and \code{p}
#' @param a Lower bound of the interval (default is \code{-Inf})
#' @param b Upper bound of the interval (default is \code{Inf})
#' @param include_a Logical; \code{TRUE} for a closed left bound \code{[a},
#' \code{FALSE} for an open left bound \code{(a} (default is \code{TRUE})
#' @param include_b Logical; \code{TRUE} for a closed right bound \code{b]},
#' \code{FALSE} for an open right bound \code{b)} (default is \code{TRUE})
#' @param eps Small positive step used to approximate left-hand limits
#' \code{F(x-)} (default is \code{1e-6}; R's \code{pbinom()} and \code{ppois()}
#' treat any \code{q} within 1e-7 of an integer as that integer, so a smaller
#' step would land on the jump instead of before it)
#' @return The numeric probability of the specified interval
#' @examples
#' # Piecewise discrete CDF: jumps of 1/9 at 0, 3/9 at 2, and 5/9 at 3
#' F_step <- function(x) {
#'   if (x < 0) 0 else if (x < 2) 1 / 9 else if (x < 3) 4 / 9 else 1
#' }
#' pipsa_discrete_interval_prob(F_step, 0, 2, include_a = FALSE, include_b = FALSE) # 0
#' pipsa_discrete_interval_prob(F_step, 0, 2, include_a = TRUE, include_b = FALSE) # 1/9
#' pipsa_discrete_interval_prob(F_step, 0, 2, include_a = TRUE, include_b = TRUE) # 4/9
#'
#' # Also works directly with a probability distribution map
#' pmf <- pipsa_gen_prob_dist(0:2, c(1, 2, 1) / 4)
#' pipsa_discrete_interval_prob(pmf, 0, 2, include_a = FALSE, include_b = TRUE) # 0.75
#' @export
pipsa_discrete_interval_prob <- function(F, a = -Inf, b = Inf,
                                         include_a = TRUE, include_b = TRUE,
                                         eps = 1e-6) {
  is_tbl <- is.data.frame(F) && all(c("x", "p") %in% names(F))
  if (!is_tbl && !is.function(F)) {
    stop("'F' must be a CDF function or a data frame with columns 'x' and 'p'")
  }
  if (!is.numeric(a) || length(a) != 1 || is.na(a) ||
    !is.numeric(b) || length(b) != 1 || is.na(b)) {
    stop("'a' and 'b' must be single numeric values (or -Inf / Inf)")
  }
  if (!is.logical(include_a) || length(include_a) != 1 || is.na(include_a) ||
    !is.logical(include_b) || length(include_b) != 1 || is.na(include_b)) {
    stop("'include_a' and 'include_b' must be TRUE or FALSE")
  }
  if (!is.numeric(eps) || length(eps) != 1 || is.na(eps) || eps <= 0) {
    stop("'eps' must be a single positive number")
  }

  if (a > b || (a == b && (!include_a || !include_b))) {
    return(0)
  }

  if (is_tbl) {
    ok_a <- if (include_a) F$x >= a - eps else F$x > a + eps
    ok_b <- if (include_b) F$x <= b + eps else F$x < b - eps
    return(sum(F$p[ok_a & ok_b]))
  }

  upper <- if (is.infinite(b) && b > 0) {
    1
  } else if (include_b) {
    F(b)
  } else {
    F(b - eps)
  }

  lower <- if (is.infinite(a) && a < 0) {
    0
  } else if (include_a) {
    F(a - eps)
  } else {
    F(a)
  }

  max(0, upper - lower)
}

#' Discrete population statistics
#'
#' Given a probability distribution map, generates a single-row frame
#' with the complete set of population statistics: central tendency,
#' dispersion, position and shape measures.
#'
#' Quantiles are defined through the accumulated distribution F(x):
#' the median, q1 and q3 are the first x such that F(x) is at least
#' 0.5, 0.25 and 0.75 respectively. For the median only, when F(x)
#' is exactly 0.5 the mid-point between that x and the next x with
#' positive probability is returned. Comparisons use a small numerical
#' tolerance (1e-9) so that rounding errors in the accumulated sums
#' do not break ties.
#'
#' The probabilities are used as given (they are not renormalised).
#' A warning is issued if they do not add up to 1 (tolerance 1e-6).
#'
#' @section Theory & Exam Note:
#' Direct population analogue of Chapter 1 descriptive statistics replacing
#' relative frequencies f_i by probabilities p_i: Var(X) = E\[X^2\] - (E\[X\])^2
#' (central moment mu_2), Fisher skewness g1 = mu_3 / sigma^3, and excess
#' kurtosis g2 = mu_4 / sigma^4 - 3 (Normal has g2 = 0).
#'
#' @param dat The data frame containing the variables x and p
#' @return A single-row data frame containing the following values:
#' \itemize{
#'   \item \code{expectedval}: Mean AKA expected value, E\[X\]
#'   \item \code{variance}: Variance, Var(X)
#'   \item \code{std_dev}: Standard deviation
#'   \item \code{cv}: Coefficient of variation, std_dev / |E\[X\]|
#'     (\code{NA} if E\[X\] is zero)
#'   \item \code{median}: Median
#'   \item \code{mode}: Value(s) of x with maximum probability. If
#'     there are several, they are returned collapsed in a single
#'     string (e.g. \code{"2, 3"})
#'   \item \code{q1}: First quartile
#'   \item \code{q3}: Third quartile
#'   \item \code{iqr}: Interquartile range, q3 - q1
#'   \item \code{skewness}: Fisher's skewness, g1 = m3 / std_dev^3
#'     (\code{NA} if the variance is zero)
#'   \item \code{kurtosis}: Excess kurtosis, g2 = m4 / std_dev^4 - 3
#'     (\code{NA} if the variance is zero)
#' }
#' @examples
#' x <- 0:2
#' p <- c(1, 2, 1) / 4
#' popstats <- pipsa_discrete_popstats(pipsa_gen_prob_dist(x, p))
#' popstats$expectedval # 1
#' popstats$variance # 0.5
#' popstats$median # 1
#' popstats$skewness # 0
#'
#' # Several modes are collapsed in a string
#' popstats2 <- pipsa_discrete_popstats(pipsa_gen_prob_dist(1:4, rep(0.25, 4)))
#' popstats2$mode # "1, 2, 3, 4"
#' popstats2$median # 2.5
#' @export
pipsa_discrete_popstats <- function(dat) {
  if (!is.data.frame(dat) || !all(c("x", "p") %in% names(dat))) {
    stop("'dat' must be a data frame with columns 'x' and 'p'")
  }
  if (nrow(dat) == 0 || anyNA(dat$x) || anyNA(dat$p) || any(dat$p < 0)) {
    stop("'dat' must be non-empty, without NA, and with p >= 0")
  }
  if (abs(sum(dat$p) - 1) > 1e-6) {
    warning("the probabilities in 'dat' do not add up to 1")
  }

  tol <- 1e-9
  dat <- dat[order(dat$x), ]
  n <- nrow(dat)
  cump <- cumsum(dat$p)

  # Expected value, variance and central moments
  f1 <- sum(dat$x * dat$p)
  dev <- dat$x - f1
  f2 <- sum(dev^2 * dat$p)
  sd_val <- sqrt(f2)
  m3 <- sum(dev^3 * dat$p)
  m4 <- sum(dev^4 * dat$p)

  # Coefficient of variation (mean is zero relative to the support scale)
  cv_val <- if (abs(f1) <= tol * max(abs(dat$x))) NA_real_ else sd_val / abs(f1)

  # Quantiles: first x with accumulated F(x) >= prob
  first_ge <- function(prob) which(cump >= prob - tol)[1]
  quant <- function(prob) {
    i <- first_ge(prob)
    if (is.na(i)) NA_real_ else dat$x[i]
  }

  # Median: mid-point average when F(x) is exactly 0.5
  i_med <- first_ge(0.5)
  if (is.na(i_med)) {
    med_val <- NA_real_
  } else if (abs(cump[i_med] - 0.5) <= tol) {
    nxt <- which(dat$p > tol & seq_len(n) > i_med)[1]
    med_val <- if (is.na(nxt)) dat$x[i_med] else (dat$x[i_med] + dat$x[nxt]) / 2
  } else {
    med_val <- dat$x[i_med]
  }

  # Mode: all x sharing the maximum probability
  p_max <- max(dat$p)
  modes <- dat$x[dat$p >= p_max * (1 - tol)]
  mode_val <- if (length(modes) == 1) modes else paste(modes, collapse = ", ")

  q1_val <- quant(0.25)
  q3_val <- quant(0.75)

  data.frame(
    expectedval = f1,
    variance = f2,
    std_dev = sd_val,
    cv = cv_val,
    median = med_val,
    mode = mode_val,
    q1 = q1_val,
    q3 = q3_val,
    iqr = q3_val - q1_val,
    skewness = if (f2 > 0) m3 / sd_val^3 else NA_real_,
    kurtosis = if (f2 > 0) m4 / sd_val^4 - 3 else NA_real_
  )
}

#' Discrete uniform probability distribution map
#'
#' Generates the probability distribution map of a discrete uniform
#' variable, where each of the k points of the support has probability
#' p_i = 1 / k. The support can be given either as the range of
#' integers a:b or as an explicit vector of values.
#'
#' @section Theory & Exam Note:
#' Models equiprobable discrete outcomes (P(X = x_i) = 1/k). For consecutive
#' integers a:b with k = b - a + 1, E\[X\] = (a + b) / 2 and Var(X) = (k^2 - 1) /
#' 12
#' (base R has no native discrete uniform; dunif() is continuous).
#'
#' @param a Lower limit of the range (if \code{b} is given) or a vector
#' with the (distinct) values of the support (if \code{b} is \code{NULL})
#' @param b Upper limit of the range (default is \code{NULL})
#' @return A data frame containing the variables x and p
#' @examples
#' pmf <- pipsa_pmf_uniform(1, 6) # fair die
#' pmf$p # 1/6 for each face
#'
#' # Explicit vector of values
#' pmf2 <- pipsa_pmf_uniform(c(2, 4, 8))
#' pmf2$p # 1/3 for each value
#' @export
pipsa_pmf_uniform <- function(a, b = NULL) {
  if (!is.numeric(a) || length(a) == 0 || !all(is.finite(a))) {
    stop("'a' must be a non-empty vector of finite numbers")
  }
  if (is.null(b)) {
    if (anyDuplicated(a)) stop("'a' must not contain repeated values")
    x <- a
  } else {
    if (length(a) != 1 || length(b) != 1 || !is.numeric(b) || !is.finite(b)) {
      stop("'a' and 'b' must be single finite numbers when a range is used")
    }
    if (a != round(a) || b != round(b)) stop("'a' and 'b' must be integers")
    if (a > b) stop("'a' must not be greater than 'b'")
    x <- a:b
  }
  k <- length(x)
  pipsa_gen_prob_dist(x, rep(1 / k, k))
}

#' Bernoulli probability distribution map
#'
#' Generates the probability distribution map of a Bernoulli variable,
#' with support x in {0, 1}, P(X = 0) = 1 - p and P(X = 1) = p.
#'
#' @section Theory & Exam Note:
#' Single binary trial with E\[X\] = p and Var(X) = p * q (q = 1 - p).
#' Special case of the Binomial distribution: Ber(p) = B(1, p).
#'
#' @param p Probability of success, between 0 and 1
#' @return A data frame containing the variables x and p
#' @examples
#' pmf <- pipsa_pmf_bernoulli(0.3)
#' pmf$p # 0.7 0.3
#' @export
pipsa_pmf_bernoulli <- function(p) {
  if (!is.numeric(p) || length(p) != 1 || is.na(p) || p < 0 || p > 1) {
    stop("'p' must be a single number between 0 and 1")
  }
  x <- 0:1
  prob <- c(1 - p, p)
  pipsa_gen_prob_dist(x, prob)
}

#' Binomial probability distribution map
#'
#' Generates the probability distribution map of a binomial variable,
#' with support x in {0, 1, ..., n}.
#'
#' @section Theory & Exam Note:
#' Sum of n independent Ber(p) trials: E\[X\] = n * p, Var(X) = n * p * q; reproductive
#' in n (B(n1, p) + B(n2, p) ~ B(n1 + n2, p)). For n > 30: approximates to
#' Poisson P(n * p) if n * p < 5 (or P(n * q) if n * q < 5), and to Normal
#' N(n * p, sqrt(n * p * q)) with +-0.5 continuity correction if n * p >= 5 and n * q >=
#' 5.
#'
#' @param n Number of trials (positive integer)
#' @param p Probability of success in each trial, between 0 and 1
#' @return A data frame containing the variables x and p
#' @examples
#' pmf <- pipsa_pmf_binomial(2, 0.5)
#' pmf$p # 0.25 0.50 0.25
#' @export
pipsa_pmf_binomial <- function(n, p) {
  if (!is.numeric(n) || length(n) != 1 || is.na(n) || n < 1 || n != round(n)) {
    stop("'n' must be a single positive integer")
  }
  if (!is.numeric(p) || length(p) != 1 || is.na(p) || p < 0 || p > 1) {
    stop("'p' must be a single number between 0 and 1")
  }
  x <- 0:n
  prob <- dbinom(x, n, p)
  pipsa_gen_prob_dist(x, prob)
}

#' Geometric probability distribution map
#'
#' Generates the probability distribution map of a geometric variable
#' following the UMA convention: X is the number of trials until the
#' first success, so the support is k in {1, 2, ...} and
#' P(X = k) = (1 - p)^(k - 1) p. The (infinite) support is truncated
#' at \code{max_k}.
#'
#' If \code{max_k} is \code{NULL}, it is chosen as the smallest k such
#' that P(X > k) < 1e-7. The probabilities are not renormalised, so
#' they add up to 1 minus the neglected tail.
#'
#' @section Theory & Exam Note:
#' Position of the 1st success in independent Bernoulli trials (Pascal /
#' geometric): E\[X\] = 1 / p and Var(X) = (1 - p) / p^2. Watch the R trap:
#' base R's dgeom() counts failures before success, so UMA uses dgeom(x - 1, p).
#'
#' @param p Probability of success in each trial, in (0, 1\]
#' @param max_k Maximum value of the support (default is \code{NULL},
#' meaning automatic truncation)
#' @return A data frame containing the variables x and p
#' @examples
#' pmf <- pipsa_pmf_geometric(0.5, max_k = 3)
#' pmf$p # 0.500 0.250 0.125
#'
#' # Automatic truncation
#' pmf2 <- pipsa_pmf_geometric(0.5)
#' max(pmf2$x) # 24
#' @export
pipsa_pmf_geometric <- function(p, max_k = NULL) {
  if (!is.numeric(p) || length(p) != 1 || is.na(p) || p <= 0 || p > 1) {
    stop("'p' must be a single number in (0, 1]")
  }
  if (is.null(max_k)) {
    # Smallest k with P(X > k) = (1 - p)^k < 1e-7
    max_k <- floor(log(1e-7) / log1p(-p)) + 1
    if (max_k > 1e6) {
      stop("automatic truncation needs more than 1e6 points; supply 'max_k'")
    }
  } else if (!is.numeric(max_k) || length(max_k) != 1 || is.na(max_k) ||
    max_k < 1 || max_k != round(max_k)) {
    stop("'max_k' must be a single positive integer")
  }
  x <- seq_len(max_k)
  prob <- dgeom(x - 1, p)
  pipsa_gen_prob_dist(x, prob)
}

#' Poisson probability distribution map
#'
#' Generates the probability distribution map of a Poisson variable,
#' with support x in {0, 1, ...}. The (infinite) support is truncated
#' at \code{max_k}.
#'
#' If \code{max_k} is \code{NULL}, it is chosen as the smallest k such
#' that P(X > k) < 1e-7. The probabilities are not renormalised, so
#' they add up to 1 minus the neglected tail.
#'
#' @section Theory & Exam Note:
#' Law of Rare Events (limit of B(n, p) as n -> Inf, p -> 0 with lambda = n*p):
#' E\[X\] = Var(X) = lambda. Reproductive property: P(l1) + P(l2) ~ P(l1 + l2).
#' Approximates to Normal N(lambda, sqrt(lambda)) with +-0.5 continuity
#' correction when lambda > 10.
#'
#' @param lambda Mean rate of the distribution (positive)
#' @param max_k Maximum value of the support (default is \code{NULL},
#' meaning automatic truncation)
#' @return A data frame containing the variables x and p
#' @examples
#' pmf <- pipsa_pmf_poisson(2, max_k = 4)
#' round(pmf$p, 4) # 0.1353 0.2707 0.2707 0.1804 0.0902
#'
#' # Automatic truncation
#' pmf2 <- pipsa_pmf_poisson(3)
#' sum(pmf2$p) # approximately 1
#' @export
pipsa_pmf_poisson <- function(lambda, max_k = NULL) {
  if (!is.numeric(lambda) || length(lambda) != 1 || is.na(lambda) ||
    !is.finite(lambda) || lambda <= 0) {
    stop("'lambda' must be a single positive number")
  }
  if (is.null(max_k)) {
    # Smallest k with P(X > k) < 1e-7
    max_k <- qpois(1e-7, lambda, lower.tail = FALSE)
    if (ppois(max_k, lambda, lower.tail = FALSE) >= 1e-7) max_k <- max_k + 1
    if (max_k > 1e6) {
      stop("automatic truncation needs more than 1e6 points; supply 'max_k'")
    }
  } else if (!is.numeric(max_k) || length(max_k) != 1 || is.na(max_k) ||
    max_k < 0 || max_k != round(max_k)) {
    stop("'max_k' must be a single non-negative integer")
  }
  x <- 0:max_k
  prob <- dpois(x, lambda)
  pipsa_gen_prob_dist(x, prob)
}

#' All-in-one discrete distribution (deprecated)
#'
#' Deprecated: use [pipsa_disc_dist()] instead, which takes the same
#' arguments and returns the same fields (plus `$d` and `$prob_interval`).
#' This function now just calls it, so the tail of Geometric and Poisson
#' tables is cut at 1e-14 instead of 1e-7.
#'
#' Given the name of a discrete distribution and its parameters,
#' generates in a single call its probability distribution map, its
#' distribution function, its population statistics and the exact
#' theoretical values of the expected value and the variance.
#'
#' The parameters in \code{...} are those of the corresponding
#' \code{pipsa_pmf_*} function:
#' \itemize{
#'   \item \code{"uniform"}: \code{a, b = NULL}
#'   \item \code{"bernoulli"}: \code{p}
#'   \item \code{"binomial"}: \code{n, p}
#'   \item \code{"geometric"}: \code{p, max_k = NULL} (UMA convention,
#'     number of trials until the first success)
#'   \item \code{"poisson"}: \code{lambda, max_k = NULL}
#' }
#'
#' @section Theory & Exam Note:
#' Prefer \code{$theoretical} over \code{$metrics} for E\[X\] and Var(X) in
#' infinite-support models (Geometric, Poisson), because tail truncation at
#' \code{max_k} slightly underestimates numerical sums.
#'
#' @param type The distribution: "uniform", "bernoulli", "binomial",
#' "geometric" or "poisson"
#' @param ... The parameters of the distribution, by name or position (see
#'   Details).
#' @return The result of [pipsa_disc_dist()], a list that contains:
#' \itemize{
#'   \item \code{type}: The name of the distribution
#'   \item \code{pmf}: The probability distribution map, a data frame with
#'     columns \code{x} and \code{p}
#'   \item \code{cdf}: The function F(x_i) = P(X <= x_i)
#'   \item \code{metrics}: The population statistics, a data frame
#'     generated by \code{pipsa_discrete_popstats}
#'   \item \code{theoretical}: A list with the exact values
#'     \code{expectedval}, \code{variance} and \code{std_dev}, computed
#'     from the formulas of the distribution (no truncation involved)
#' }
#' @examples
#' dist <- pipsa_discrete_distribution("binomial", n = 10, p = 0.3)
#' dist$metrics$expectedval # 3
#' dist$theoretical$expectedval # 3
#' dist$theoretical$variance # 2.1
#' dist$cdf(3) # 0.6496107
#'
#' dist2 <- pipsa_discrete_distribution("uniform", 1, 6)
#' dist2$theoretical$variance # 2.916667
#'
#' dist3 <- pipsa_discrete_distribution("geometric", p = 0.25)
#' dist3$theoretical$expectedval # 4
#' @seealso \code{\link{pipsa_disc_dist}}, which replaces this function.
#' @export
pipsa_discrete_distribution <- function(type, ...) {
  .Deprecated("pipsa_disc_dist")
  pipsa_disc_dist(type, ...)
}

### CONTINUOUS FORMULAS ONLY
### Note:
### To define functions, just use the standard definition
### of functions in R:
### f <- function(x) x^3 + 2 * x

#' Probability of an interval from the density function (deprecated)
#'
#' Deprecated: use [pipsa_cont_integrate()] instead, which takes the same
#' `f, a, b` and also handles piecewise densities (`breaks`).
#'
#' Given the density function f of a continuous random variable, returns
#' P(a <= X <= b), the integral of f from a to b.
#'
#' @section Theory & Exam Note:
#' For a continuous RV, P(a <= X <= b) = integral_a^b f(x) dx = F(b) - F(a),
#' with f(x) = F'(x) and total area integral_{-Inf}^{+Inf} f(x) dx = 1.
#' Point probabilities are zero (P(X = a) = 0), so < and <= are equivalent.
#'
#' @param f Density function f(x) of the continuous random variable.
#' @param a Lower limit of the interval.
#' @param b Upper limit of the interval.
#' @return The value of the integral from a to b of f
#' @seealso \code{\link{pipsa_cont_integrate}}, which replaces this function.
#' @examples
#' f <- function(x) x / 2 # density on [0, 2]
#' pipsa_continuous_density_fn(f, 0, 1) # 0.25
#' # Use instead:
#' pipsa_cont_integrate(f, 0, 1)
#' @export
pipsa_continuous_density_fn <- function(f, a, b) {
  .Deprecated("pipsa_cont_integrate")
  pipsa_cont_integrate(f, a, b)
}

#' Continuous population statistics (deprecated)
#'
#' Deprecated: use [pipsa_cont_popstats()] instead, which also gives the
#' median, quartiles, mode, skewness and kurtosis, and warns when f does not
#' integrate to 1.
#'
#' Given a probability function, generates a frame
#' with the population statistics values.
#'
#' @section Theory & Exam Note:
#' Continuous analogue of discrete moments replacing sum() by integral():
#' E\[X\] = integral x * f(x) dx and Var(X) = E\[X^2\] - (E\[X\])^2.
#' Key continuous models: U\[a, b\] has mean (a+b)/2 and var (b-a)^2/12;
#' Normal N(mu, sigma) standardizes via Z = (X - mu)/sigma ~ N(0, 1) (68/95/99
#' rule); CLT gives Sn ~ N(n * mu, sigma * sqrt(n)) and Xbar ~ N(mu, sigma/sqrt(n)).
#'
#' @param f The continuous probability function
#' @param a Lower limit of support (default is -Inf)
#' @param b Upper limit of support (default is Inf)
#' @return A data frame containing the following values:
#' Mean AKA expected value, Variance, Standard deviation.
#' @examples
#' f <- function(x) ifelse(x >= 0 & x <= 2, x / 2, 0)
#' popstats <- pipsa_continuous_popstats(f)
#' popstats$expectedval
#' popstats$variance
#'
#' # Alternatively, pass limits directly:
#' popstats2 <- pipsa_continuous_popstats(function(x) x / 2, a = 0, b = 2)
#' # Use instead:
#' pipsa_cont_popstats(function(x) x / 2, lower = 0, upper = 2)
#' @seealso \code{\link{pipsa_cont_popstats}}, which replaces this function.
#' @export
pipsa_continuous_popstats <- function(f, a = -Inf, b = Inf) {
  .Deprecated("pipsa_cont_popstats")
  pipsa_cont_popstats(f, a, b)[c("expectedval", "variance", "std_dev")]
}

#' Find upper interval limit k from a distribution function F(x)
#'
#' Solves problems of the form "Determine k such that F is a distribution
#' function" when \code{k} is the upper boundary of the active piece of
#' \code{F(x)} (i.e., \code{F(x) = F_expr(x)} on \code{[lower, k]} and
#' \code{F(x) = 1} for \code{x > k}).
#'
#' Searches for the smallest \code{k > lower} satisfying \code{F_expr(k) = 1}.
#' Handles both standard sign-crossing roots (via \code{uniroot()}) and
#' tangent roots where \code{F_expr(x)} touches 1 without crossing (such as
#' \code{F_expr(x) = x * (2 - x)}, via squared-residual minimisation). Also
#' warns if \code{F_expr} is not non-decreasing on \code{[lower, k]}.
#'
#' @section Theory & Exam Note:
#' A valid continuous CDF F(x) must be continuous, non-decreasing, and satisfy
#' F(lower) >= 0 and F(k) = 1 at the upper boundary of its support.
#'
#' @param F_expr Function giving the formula of F(x) on the interval
#' \code{[lower, k]} (unclamped)
#' @param lower Known lower endpoint of the piece containing \code{k}
#' @param upper_search Upper bound of the search interval for \code{k}
#' (default is \code{100})
#' @param grid_n Number of grid points used to locate the first root
#' (default is \code{2000})
#' @return The numeric value of \code{k}
#' @examples
#' # Class exercise: F(x) = x * (2 - x) for 0 <= x <= k (tangent root at k = 1)
#' pipsa_continuous_find_k_cdf(function(x) x * (2 - x), lower = 0, upper_search = 10)
#'
#' # Piecewise CDF last piece: F(x) = x - 2/3 for 1 <= x <= a (crossing root at 5/3)
#' pipsa_continuous_find_k_cdf(function(x) x - 2 / 3, lower = 1, upper_search = 10)
#' @export
pipsa_continuous_find_k_cdf <- function(F_expr, lower, upper_search = 100,
                                        grid_n = 2000) {
  if (!is.function(F_expr)) stop("'F_expr' must be a function")
  if (!is.numeric(lower) || length(lower) != 1 || !is.finite(lower)) {
    stop("'lower' must be a single finite number")
  }
  if (!is.numeric(upper_search) || length(upper_search) != 1 ||
    !is.finite(upper_search) || upper_search <= lower) {
    stop("'upper_search' must be a single finite number greater than 'lower'")
  }

  f_vec <- Vectorize(F_expr)
  xs <- seq(lower + 1e-8, upper_search, length.out = grid_n)
  ys <- f_vec(xs) - 1

  # Case 1: first sign change (standard crossing root)
  idx <- which(ys[-length(ys)] * ys[-1] <= 0)
  if (length(idx) > 0) {
    i <- idx[1]
    k_val <- uniroot(function(x) F_expr(x) - 1, c(xs[i], xs[i + 1]),
      tol = 1e-10
    )$root
  } else {
    # Case 2: tangent root fallback (touches 1 without crossing)
    i_min <- which.min(abs(ys))
    lo <- xs[max(1, i_min - 2)]
    hi <- xs[min(grid_n, i_min + 2)]
    opt <- optimize(function(x) (F_expr(x) - 1)^2, c(lo, hi), tol = 1e-12)
    if (opt$objective > 1e-6) {
      stop("no root found where F_expr(k) = 1 inside (lower, upper_search]")
    }
    k_val <- round(opt$minimum, 7)
  }

  # Monotonicity check on [lower, k_val]
  check_grid <- f_vec(seq(lower, k_val, length.out = 200))
  if (any(diff(check_grid) < -1e-6)) {
    warning("'F_expr' is not non-decreasing on [lower, k]; F may not be a valid CDF")
  }

  k_val
}

#' Find upper interval limit k from a density function f(x)
#'
#' Solves for the upper support limit \code{k > lower} such that the density
#' function \code{f(x)} integrates to 1 over \code{[lower, k]}. Supports
#' piecewise densities by passing interior cut points in \code{breaks}.
#'
#' @section Theory & Exam Note:
#' A valid continuous PDF must be non-negative and have total area 1:
#' integral_lower^k f(x) dx = 1.
#'
#' @param f Probability density function \code{f(x)} (defined on \code{\[lower,
#'   k\]})
#' @param lower Known lower limit of the support
#' @param upper_search Upper bound of the search interval for \code{k}
#' (default is \code{100})
#' @param breaks Optional numeric vector of interior cut points for piecewise
#' densities
#' @return The numeric value of \code{k}
#' @examples
#' # Feb 2025 exam: f(x) = 1/x on [1, a] -> a = e = 2.718282
#' pipsa_continuous_find_k_pdf(function(x) 1 / x, lower = 1, upper_search = 10)
#'
#' # Class exercise: f(x) = x^2 on [0, 1], 1 on [1, a] -> a = 5/3
#' f_drug <- function(x) ifelse(x < 0, 0, ifelse(x <= 1, x^2, 1))
#' pipsa_continuous_find_k_pdf(f_drug, lower = 0, upper_search = 5, breaks = 1)
#' @export
pipsa_continuous_find_k_pdf <- function(f, lower, upper_search = 100,
                                        breaks = NULL) {
  if (!is.function(f)) stop("'f' must be a function")
  if (!is.numeric(lower) || length(lower) != 1 || !is.finite(lower)) {
    stop("'lower' must be a single finite number")
  }
  if (!is.numeric(upper_search) || length(upper_search) != 1 ||
    !is.finite(upper_search) || upper_search <= lower) {
    stop("'upper_search' must be a single finite number greater than 'lower'")
  }

  # k such that the integral of f from lower to k is 1
  obj <- function(k) pipsa_cont_integrate(f, lower, k, breaks) - 1
  if (obj(upper_search) < 0) {
    stop("integral up to 'upper_search' is still < 1; increase 'upper_search'")
  }

  uniroot(obj, lower = lower + 1e-8, upper = upper_search, tol = 1e-10)$root
}


### CHAPTER 5A: DISCRETE RANDOM VARIABLES & NOTABLE MODELS

#' Discrete distribution
#'
#' All-in-one notable discrete distributions (UMA conventions).
#'
#' @section Theory & Exam Note:
#' - "uniform":   a, b (or explicit vector a)
#' - "bernoulli": p
#' - "binomial":  n, p
#' - "geometric": p, max_k (UMA support {1, 2, ...}, E = 1/p, Var = (1-p)/p^2)
#' - "poisson":   lambda, max_k
#' Safe for huge n / tiny p (skips table when support > max_table_size).
#' Tail cutoff is 1e-14 so $metrics has no truncation bias.
#' Dependencies: .pipsa_disc_moments(), pipsa_discrete_interval_prob()
#' (optional: pipsa_discrete_popstats if you want $metrics).
#'
#' @param type Distribution: `"uniform"`, `"bernoulli"`, `"binomial"`,
#'   `"geometric"` or `"poisson"`.
#' @param ... The parameters of the distribution, by name or position: `a` (and
#'   optionally `b`) for uniform, `p` for bernoulli and geometric, `n` and `p`
#'   for binomial, `lambda` for poisson.
#' @param max_table_size Largest support for which the probability table
#'   (`$pmf`) and its statistics (`$metrics`) are built; above it they are
#'   `NULL` (default 10000).
#' @return List($type, $d, $cdf, $prob_interval, $theoretical, $pmf, $metrics).
#' @examples
#' d <- pipsa_disc_dist("binomial", n = 10, p = 0.3)
#' d$cdf(3)
#' d <- pipsa_disc_dist("geometric", p = 0.25)
#' d$d(2)
#' d <- pipsa_disc_dist("uniform", 1, 6)
#' d$theoretical
#' @seealso The `pipsa_pmf_*` functions, which build the probability table of
#' a single model.
#' @section All-in-one:
#' Gives in one call the results of [pipsa_pmf_uniform()],
#' [pipsa_pmf_bernoulli()], [pipsa_pmf_binomial()], [pipsa_pmf_geometric()] or
#' [pipsa_pmf_poisson()] (`$pmf`), [pipsa_discrete_dist_fn_gen()] (`$cdf`),
#' [pipsa_discrete_interval_prob()] (`$prob_interval`) and
#' [pipsa_discrete_popstats()] (`$metrics`).
#' @export
pipsa_disc_dist <- function(type, ..., max_table_size = 10000) {
  # ===================== [1. GUARDS & INPUTS - DO NOT EDIT] =====================
  type <- match.arg(type, c("uniform", "bernoulli", "binomial", "geometric", "poisson"))
  args <- list(...)
  nm <- names(args)
  if (is.null(nm)) nm <- rep("", length(args))
  pos <- args[nm == ""]
  pick <- function(name, required = TRUE, default = NULL) {
    if (!is.null(args[[name]])) {
      return(args[[name]])
    }
    if (length(pos) > 0) {
      val <- pos[[1]]
      pos <<- pos[-1]
      return(val)
    }
    if (required) stop("pipsa_disc_dist: missing required argument '", name, "'")
    default
  }

  a <- b <- n <- p <- lambda <- NULL
  if (type == "uniform") {
    a <- pick("a")
    b <- pick("b", required = FALSE, default = NULL)
    if (is.null(b)) {
      if (anyDuplicated(a)) stop("uniform support vector 'a' must have unique values")
    } else if (a != round(a) || b != round(b) || a > b) {
      stop("uniform requires integers a <= b")
    }
  } else if (type == "bernoulli") {
    p <- pick("p")
    if (p < 0 || p > 1) stop("p must be in [0, 1]")
  } else if (type == "binomial") {
    n <- pick("n")
    p <- pick("p")
    if (n < 1 || n != round(n)) stop("n must be a positive integer")
    if (p < 0 || p > 1) stop("p must be in [0, 1]")
  } else if (type == "geometric") {
    p <- pick("p")
    max_k <- pick("max_k", required = FALSE, default = NULL)
    if (p <= 0 || p > 1) stop("p must be in (0, 1]")
  } else {
    lambda <- pick("lambda")
    max_k <- pick("max_k", required = FALSE, default = NULL)
    if (lambda <= 0) stop("lambda must be > 0")
  }

  # ===================== [2. CORE MATH - EDIT HERE] =============================
  if (type == "uniform") {
    xs <- if (is.null(b)) sort(a) else a:b
    k <- length(xs)
    d_fn <- function(x) ifelse(x %in% xs, 1 / k, 0)
    p_fn <- function(q) sapply(q, function(v) mean(xs <= v))
    pmf <- if (k <= max_table_size) data.frame(x = xs, p = rep(1 / k, k)) else NULL
  } else if (type == "bernoulli") {
    d_fn <- function(x) ifelse(x == 1, p, ifelse(x == 0, 1 - p, 0))
    p_fn <- function(q) ifelse(q < 0, 0, ifelse(q < 1, 1 - p, 1))
    pmf <- data.frame(x = 0:1, p = c(1 - p, p))
  } else if (type == "binomial") {
    d_fn <- function(x) dbinom(x, n, p)
    # floor() first: pbinom() rounds q up to an integer within 1e-7, which
    # would turn the left limit F(1 - eps) into F(1)
    p_fn <- function(q) pbinom(floor(q + 1e-12), n, p)
    pmf <- if (n + 1 <= max_table_size) data.frame(x = 0:n, p = dbinom(0:n, n, p)) else NULL
  } else if (type == "geometric") {
    if (is.null(max_k)) max_k <- if (p == 1) 1 else floor(log(1e-14) / log1p(-p)) + 1
    d_fn <- function(x) ifelse(x >= 1 & x == round(x), dgeom(x - 1, p), 0)
    # + 1e-12 as in binomial: (1 - 0.9) * 30 = 2.9999999999999996 counts as 3
    p_fn <- function(q) ifelse(q < 1 - 1e-12, 0, pgeom(floor(q + 1e-12) - 1, p))
    pmf <- if (max_k <= max_table_size) data.frame(x = 1:max_k, p = dgeom(0:(max_k - 1), p)) else NULL
  } else {
    if (is.null(max_k)) max_k <- qpois(1e-14, lambda, lower.tail = FALSE) + 1
    d_fn <- function(x) dpois(x, lambda)
    p_fn <- function(q) ppois(floor(q + 1e-12), lambda) # floor(): see binomial
    pmf <- if (max_k + 1 <= max_table_size) data.frame(x = 0:max_k, p = dpois(0:max_k, lambda)) else NULL
  }
  th <- .pipsa_disc_moments(type, a, b, n, p, lambda)

  prob_int <- function(a = -Inf, b = Inf, include_a = TRUE, include_b = TRUE, eps = 1e-6) {
    pipsa_discrete_interval_prob(p_fn, a, b, include_a, include_b, eps)
  }

  # ===================== [3. OUTPUT] ============================================
  has_popstats <- exists("pipsa_discrete_popstats", mode = "function")
  metrics <- if (!is.null(pmf) && has_popstats) pipsa_discrete_popstats(pmf) else NULL

  list(
    type = type, d = d_fn, cdf = p_fn, prob_interval = prob_int,
    theoretical = c(th, std_dev = sqrt(th$variance)),
    pmf = pmf, metrics = metrics
  )
}

### CHAPTER 5B: CONTINUOUS RANDOM VARIABLES (PIECEWISE & SOLVERS)

#' Continuous integrate
#'
#' Safe numerical integration for piecewise densities.
#'
#' @section Theory & Exam Note:
#' Pass interior cut points in breaks (and points near the mass if bounds are
#' infinite, e.g. breaks = c(40, 60) for N(50, 3) on (-Inf, Inf)).
#'
#' @param f Function to integrate (e.g. a density f(x)).
#' @param a Lower limit of integration.
#' @param b Upper limit of integration.
#' @param breaks Optional interior points where `f` changes formula; the
#'   integral is computed piece by piece.
#' @return Numeric value of integral from a to b.
#' @examples
#' g <- function(x) ifelse(x < 1, x, 2 - x) # triangle on [0, 2]
#' pipsa_cont_integrate(g, 0, 2, breaks = 1) # 1
#' @export
pipsa_cont_integrate <- function(f, a, b, breaks = NULL) {
  # ---- [CORE MATH] ----
  if (a == b) {
    return(0)
  }
  sgn <- if (a > b) -1 else 1
  lo <- min(a, b)
  hi <- max(a, b)
  f_vec <- Vectorize(f)
  pts <- sort(unique(c(lo, breaks[breaks > lo & breaks < hi], hi)))

  total <- 0
  for (i in seq_len(length(pts) - 1)) {
    piece <- tryCatch(
      integrate(f_vec, pts[i], pts[i + 1], rel.tol = 1e-10)$value,
      # Numerical densities (pipsa_cont_pdf_from_cdf()) are too noisy for
      # 1e-10 near kinks: retry with a looser tolerance instead of crashing
      error = function(e) {
        integrate(f_vec, pts[i], pts[i + 1],
          rel.tol = 1e-7, abs.tol = 1e-8, subdivisions = 1000L
        )$value
      }
    )
    total <- total + piece
  }
  sgn * total
}

#' Continuous CDF
#'
#' Build continuous CDF F(x) = P(X <= x) from density f(x).
#'
#' @section Theory & Exam Note:
#' Dependencies: pipsa_cont_integrate().
#'
#' @param pdf Density function f(x) of the continuous variable X.
#' @param lower Lower end of the support of X (F is 0 below it).
#' @param upper Upper end of the support of X (F is 1 above it).
#' @param breaks Optional interior points where `pdf` changes formula.
#' @return Function F(q).
#' @examples
#' f <- function(x) ifelse(x >= 0 & x <= 2, x / 2, 0) # density on [0, 2]
#' F_x <- pipsa_cont_cdf(f, lower = 0, upper = 2)
#' F_x(1) # 0.25
#' @export
pipsa_cont_cdf <- function(pdf, lower, upper, breaks = NULL) {
  # ---- [1. GUARDS] ----
  stopifnot(exists("pipsa_cont_integrate", mode = "function"))
  force(pdf)
  force(lower)
  force(upper)
  force(breaks)

  # ---- [2. CORE MATH] ----
  function(q) {
    sapply(q, function(x) {
      if (x <= lower) {
        return(0)
      }
      if (x >= upper) {
        return(1)
      }
      pipsa_cont_integrate(pdf, lower, x, breaks = breaks)
    })
  }
}

#' Continuous PDF from CDF
#'
#' Numerical density f(x) = F'(x) when the exam gives F(x).
#'
#' @section Theory & Exam Note:
#' Uses one-sided differences near lower/upper bounds so boundary values are
#' accurate (not halved). Pass lower/upper whenever support is bounded!
#'
#' @param F_cdf Distribution function F(x) = P(X <= x).
#' @param h Step used for the numerical derivative (default 1e-6).
#' @param lower Lower end of the support of X (the density is 0 below it).
#' @param upper Upper end of the support of X (the density is 0 above it).
#' @return Function f(x).
#' @examples
#' F_x <- function(x) pmin(pmax(x^2, 0), 1) # F(x) on [0, 1]
#' f <- pipsa_cont_pdf_from_cdf(F_x, lower = 0, upper = 1)
#' f(0.5) # 1
#' @export
pipsa_cont_pdf_from_cdf <- function(F_cdf, h = 1e-6, lower = -Inf, upper = Inf) {
  # ---- [1. GUARDS] ----
  force(F_cdf)
  force(h)
  force(lower)
  force(upper)

  # ---- [2. CORE MATH] ----
  function(x) {
    sapply(x, function(xx) {
      if (xx < lower || xx > upper) {
        0
      } else if (xx - h < lower) {
        (F_cdf(xx + h) - F_cdf(xx)) / h
      } else if (xx + h > upper) {
        (F_cdf(xx) - F_cdf(xx - h)) / h
      } else {
        (F_cdf(xx + h) - F_cdf(xx - h)) / (2 * h)
      }
    })
  }
}

#' Continuous probability
#'
#' Compute P(a <= X <= b) from continuous CDF F(x).
#'
#' @param cdf Distribution function F(x) = P(X <= x).
#' @param a Lower bound a of the interval (default `-Inf`).
#' @param b Upper bound b of the interval (default `Inf`).
#' @return Numeric probability in \[0, 1\].
#' @examples
#' F_x <- function(x) pmin(pmax(x^2 / 4, 0), 1) # F(x) of that density
#' pipsa_cont_prob(F_x, 0.5, 1.5)
#' pipsa_cont_prob(F_x, 1.5, Inf)
#' @export
pipsa_cont_prob <- function(cdf, a = -Inf, b = Inf) {
  # ---- [1. GUARDS] ----
  if (a > b) stop("Lower bound 'a' must be <= upper bound 'b'")

  # ---- [2. CORE MATH] ----
  if (a == b) {
    return(0)
  }
  vb <- if (is.infinite(b) && b > 0) 1 else cdf(b)
  va <- if (is.infinite(a) && a < 0) 0 else cdf(a)
  max(0, vb - va)
}

#' Continuous conditional probability
#'
#' ANY continuous conditional prob P(ev_a <= X <= ev_b | cond_a <= X <= cond_b).
#'
#' @section Theory & Exam Note:
#' P(E | C) = P(E n C) / P(C), where E n C = \[max(ev_a, cond_a), min(ev_b,
#' cond_b)\].
#' Dependencies: none (self-contained).
#'
#' @param cdf Distribution function F(x) = P(X <= x).
#' @param ev_a Lower bound of the event interval E (default `-Inf`).
#' @param ev_b Upper bound of the event interval E (default `Inf`).
#' @param cond_a Lower bound of the conditioning interval C (default `-Inf`).
#' @param cond_b Upper bound of the conditioning interval C (default `Inf`).
#' @return Numeric conditional probability.
#' @examples
#' F_x <- function(x) pmin(pmax(x^2 / 4, 0), 1) # F(x) of that density
#' pipsa_cont_cond_prob(F_x, -Inf, 1, 0.5, Inf) # P(X <= 1 | X >= 0.5)
#' Me <- 2 * sqrt(0.5) # median
#' mu <- 4 / 3 # mean
#' pipsa_cont_cond_prob(F_x, -Inf, Me, -Inf, mu) # P(X <= Me | X <= mu)
#' @export
pipsa_cont_cond_prob <- function(cdf, ev_a = -Inf, ev_b = Inf,
                                 cond_a = -Inf, cond_b = Inf) {
  # ---- [1. GUARDS] ----
  if (ev_a > ev_b) stop("ev_a must be <= ev_b")
  if (cond_a > cond_b) stop("cond_a must be <= cond_b")

  # ---- [2. CORE MATH] ----
  prob_span <- function(lo, hi) {
    if (lo >= hi) {
      return(0)
    }
    vb <- if (is.infinite(hi) && hi > 0) 1 else cdf(hi)
    va <- if (is.infinite(lo) && lo < 0) 0 else cdf(lo)
    max(0, vb - va)
  }

  p_cond <- prob_span(cond_a, cond_b)
  if (p_cond <= 0) {
    return(NA_real_)
  }
  p_inter <- prob_span(max(ev_a, cond_a), min(ev_b, cond_b))
  p_inter / p_cond
}

#' Continuous quantile
#'
#' Find quantile x with F(x) = p (median p = 0.5, Q1 = 0.25, P85 = 0.85).
#'
#' @param cdf Distribution function F(x) = P(X <= x).
#' @param p Order of the quantile, strictly between 0 and 1 (e.g. 0.5 for the
#'   median).
#' @param lower Lower end of the search interval (the support of X).
#' @param upper Upper end of the search interval (the support of X).
#' @return Numeric quantile x.
#' @examples
#' F_x <- function(x) pmin(pmax(x^2 / 4, 0), 1) # F(x) of that density
#' pipsa_cont_quantile(F_x, 0.50, 0, 2) # sqrt(2)
#' @export
pipsa_cont_quantile <- function(cdf, p, lower, upper) {
  # ---- [1. GUARDS] ----
  if (p <= 0 || p >= 1) stop("p must be strictly between 0 and 1")

  # ---- [2. CORE MATH] ----
  lo <- lower
  hi <- upper
  if (is.infinite(lo)) {
    lo <- -1
    while (cdf(lo) > p && abs(lo) < 1e6) lo <- lo * 2
  }
  if (is.infinite(hi)) {
    hi <- 1
    while (cdf(hi) < p && abs(hi) < 1e6) hi <- hi * 2
  }
  uniroot(function(x) cdf(x) - p, lower = lo, upper = hi, tol = 1e-10)$root
}

#' Continuous population statistics
#'
#' Complete stats for a continuous PDF f(x) on \[lower, upper\].
#'
#' @section Theory & Exam Note:
#' Checks that integral(pdf) == 1 and warns if not (catches missing k or mass
#' far from 0 on infinite bounds). Pass breaks near the mass if bounds are Inf.
#' Dependencies: pipsa_cont_integrate(), pipsa_cont_cdf(),
#' pipsa_cont_quantile().
#'
#' @param pdf Density function f(x) of the continuous variable X.
#' @param lower Lower end of the support of X (finite).
#' @param upper Upper end of the support of X (finite).
#' @param breaks Optional interior points where `pdf` changes formula.
#' @return 1-row data.frame (expectedval, variance, std_dev, median, q1, q3,
#'   iqr, mode, skewness, kurtosis).
#' @examples
#' f <- function(x) ifelse(x >= 0 & x <= 2, x / 2, 0) # density on [0, 2]
#' pipsa_cont_popstats(f, lower = 0, upper = 2)
#' f_piecewise <- function(x) ifelse(x < 1, 6 / 7 * x, 6 / 7) # changes at x = 1
#' pipsa_cont_popstats(f_piecewise, lower = 0, upper = 5 / 3, breaks = 1)
#' @section All-in-one:
#' Gives the median and quartiles that [pipsa_cont_quantile()] finds, together
#' with the moments, mode, skewness and kurtosis.
#' @export
pipsa_cont_popstats <- function(pdf, lower, upper, breaks = NULL) {
  # ---- [1. GUARDS] ----
  stopifnot(exists("pipsa_cont_integrate", mode = "function"))
  stopifnot(exists("pipsa_cont_cdf", mode = "function"))
  stopifnot(exists("pipsa_cont_quantile", mode = "function"))

  f_vec <- Vectorize(pdf)
  tot <- pipsa_cont_integrate(f_vec, lower, upper, breaks)
  if (abs(tot - 1) > 1e-6) {
    warning(
      "pdf integrates to ", tot,
      " (not 1): check constant k/limits; for infinite bounds pass breaks near the mass"
    )
  }
  if (tot < 1e-6) {
    return(data.frame(
      expectedval = NA_real_, variance = NA_real_, std_dev = NA_real_,
      median = NA_real_, q1 = NA_real_, q3 = NA_real_, iqr = NA_real_,
      mode = NA_real_, skewness = NA_real_, kurtosis = NA_real_
    ))
  }

  # ---- [2. CORE MATH - EDIT HERE] ----
  mu <- pipsa_cont_integrate(function(x) x * f_vec(x), lower, upper, breaks)
  ex2 <- pipsa_cont_integrate(function(x) x^2 * f_vec(x), lower, upper, breaks)
  v <- ex2 - mu^2
  s <- sqrt(max(0, v))
  m3 <- pipsa_cont_integrate(function(x) (x - mu)^3 * f_vec(x), lower, upper, breaks)
  m4 <- pipsa_cont_integrate(function(x) (x - mu)^4 * f_vec(x), lower, upper, breaks)

  F_cdf <- pipsa_cont_cdf(f_vec, lower, upper, breaks)
  q1 <- pipsa_cont_quantile(F_cdf, 0.25, lower, upper)
  med <- pipsa_cont_quantile(F_cdf, 0.50, lower, upper)
  q3 <- pipsa_cont_quantile(F_cdf, 0.75, lower, upper)

  if (is.finite(lower) && is.finite(upper)) {
    grid <- seq(lower, upper, length.out = 2001)
    vals <- f_vec(grid)
    i_max <- which.max(vals)
    lo_m <- grid[max(1, i_max - 2)]
    hi_m <- grid[min(length(grid), i_max + 2)]
    opt <- optimize(f_vec, c(lo_m, hi_m), maximum = TRUE, tol = 1e-10)
    mode_val <- if (vals[i_max] >= opt$objective) grid[i_max] else opt$maximum
  } else {
    mode_val <- NA_real_
  }

  # ---- [3. OUTPUT] ----
  data.frame(
    expectedval = mu, variance = v, std_dev = s,
    median = med, q1 = q1, q3 = q3, iqr = q3 - q1, mode = mode_val,
    skewness = if (v > 0) m3 / s^3 else NA_real_,
    kurtosis = if (v > 0) m4 / s^4 - 3 else NA_real_
  )
}

#' Find k scale
#'
#' Find constant k such that f(x) = k * g(x) integrates to 1.
#'
#' @section Theory & Exam Note:
#' Dependencies: pipsa_cont_integrate().
#'
#' @param g Density without its constant, g(x), so that f(x) = k * g(x).
#' @param lower Lower end of the support of X.
#' @param upper Upper end of the support of X.
#' @param breaks Optional interior points where `g` changes formula.
#' @return Numeric constant k.
#' @examples
#' k <- pipsa_find_k_scale(function(x) x^2, 0, 2) # 3/8 = 0.375
#' @export
pipsa_find_k_scale <- function(g, lower, upper, breaks = NULL) {
  # ---- [1. GUARDS] ----
  stopifnot(exists("pipsa_cont_integrate", mode = "function"))

  # ---- [2. CORE MATH] ----
  area <- pipsa_cont_integrate(g, lower, upper, breaks)
  if (area <= 0) stop("Integral of g(x) is <= 0; cannot normalize")
  1 / area
}

#' Find c for probability
#'
#' Find c such that P(a <= X <= c) = target_prob (no manual polyroot).
#'
#' @section Theory & Exam Note:
#' Dependencies: pipsa_cont_quantile().
#'
#' @param cdf Distribution function F(x) = P(X <= x).
#' @param a Known lower end of the interval, so that P(a <= X <= c) =
#'   `target_prob`.
#' @param target_prob Probability the interval from `a` to c must have.
#' @param lower Lower end of the support of X.
#' @param upper Upper end of the support of X (where to stop searching for c).
#' @return Numeric threshold c.
#' @examples
#' F_x <- function(x) pmin(pmax(x^2 / 4, 0), 1) # F(x) of that density
#' pipsa_find_c_for_prob(F_x, a = 0.75, target_prob = 0.5, lower = 0, upper = 2)
#' @export
pipsa_find_c_for_prob <- function(cdf, a, target_prob, lower, upper) {
  # ---- [1. GUARDS] ----
  stopifnot(exists("pipsa_cont_quantile", mode = "function"))
  target_F <- cdf(a) + target_prob
  if (target_F < -1e-9 || target_F > 1 + 1e-9) stop("target_prob is unreachable starting from a")

  # ---- [2. CORE MATH] ----
  target_F <- min(1 - 1e-12, max(1e-12, target_F))
  pipsa_cont_quantile(cdf, target_F, max(lower, a), upper)
}

### CHAPTER 5C: NORMAL, CLT & DISCRETE APPROXIMATIONS

#' Normal probability
#'
#' Compute P(a <= X <= b) for X ~ N(mu, sigma).
#'
#' @param mu Mean of the Normal distribution.
#' @param sigma Standard deviation of the Normal distribution, > 0.
#' @param a Lower bound a of the interval (default `-Inf`).
#' @param b Upper bound b of the interval (default `Inf`).
#' @return Numeric probability.
#' @examples
#' pipsa_normal_prob(60, 10, a = 39, b = 80)
#' @export
pipsa_normal_prob <- function(mu, sigma, a = -Inf, b = Inf) {
  # ---- [1. GUARDS] ----
  if (sigma <= 0) stop("sigma must be > 0")
  if (a > b) stop("Lower bound 'a' must be <= upper bound 'b'")

  # ---- [2. CORE MATH] ----
  pnorm(b, mu, sigma) - pnorm(a, mu, sigma)
}

#' Normal find sigma
#'
#' Find sigma knowing mu and symmetric interval \[a, b\] holding central_prob.
#'
#' @param mu Known mean of the Normal distribution.
#' @param a Lower end of the central interval.
#' @param b Upper end of the central interval (symmetric around `mu`).
#' @param central_prob Probability P(a <= X <= b) given in the exercise.
#' @return Numeric sigma (SD).
#' @examples
#' pipsa_normal_find_sigma(mu = 110, a = 85, b = 135, central_prob = 0.99)
#' @export
pipsa_normal_find_sigma <- function(mu, a, b, central_prob) {
  # ---- [1. GUARDS] ----
  if (central_prob <= 0 || central_prob >= 1) stop("central_prob must be in (0, 1)")
  if (a >= b) stop("a must be < b")
  if (abs((a + b) / 2 - mu) > 1e-6) stop("Interval [a, b] must be symmetric around mu")

  # ---- [2. CORE MATH] ----
  z <- qnorm((1 + central_prob) / 2)
  (b - mu) / z
}

#' Normal find params
#'
#' Deduce BOTH (mu, sigma) from any two percentiles P(X<=x1)=p1, P(X<=x2)=p2.
#'
#' @section Theory & Exam Note:
#' z1 = (x1 - mu)/sigma, z2 = (x2 - mu)/sigma -> sigma = (x2 - x1)/(z2 - z1).
#'
#' @param x1 First known value of X.
#' @param p1 P(X <= x1), strictly between 0 and 1.
#' @param x2 Second known value of X (different from `x1`).
#' @param p2 P(X <= x2), strictly between 0 and 1.
#' @return Named vector c(mu = ..., sigma = ...).
#' @examples
#' pipsa_normal_find_params(x1 = 26.5667, p1 = 0.25, x2 = 41.094, p2 = 0.85)
#' @export
pipsa_normal_find_params <- function(x1, p1, x2, p2) {
  # ---- [1. GUARDS] ----
  if (p1 <= 0 || p1 >= 1 || p2 <= 0 || p2 >= 1 || p1 == p2) {
    stop("p1 and p2 must be distinct probabilities in (0, 1)")
  }

  # ---- [2. CORE MATH] ----
  z1 <- qnorm(p1)
  z2 <- qnorm(p2)
  sigma <- (x2 - x1) / (z2 - z1)
  if (sigma <= 0) stop("Inconsistent percentiles: implied sigma <= 0")
  mu <- x1 - z1 * sigma

  # ---- [3. OUTPUT] ----
  c(mu = mu, sigma = sigma)
}

#' CLT probability
#'
#' Central Limit Theorem for Sn = sum(X_i) or Xbar = mean(X_i).
#'
#' @section Theory & Exam Note:
#' Sum:  Sn   ~ N(n * mu, sigma * sqrt(n)).
#' Mean: Xbar ~ N(mu, sigma / sqrt(n)).
#'
#' @param mu Mean of each individual variable X_i.
#' @param sigma Standard deviation of each individual variable X_i, > 0.
#' @param n Number of independent variables added, >= 1.
#' @param mode `"sum"` for the total S = X_1 + ... + X_n or `"mean"` for the
#'   sample mean.
#' @param a Lower bound a of the interval (default `-Inf`).
#' @param b Upper bound b of the interval (default `Inf`).
#' @return List($mean, $sd, $prob).
#' @examples
#' pipsa_clt_prob(1.2, sqrt(0.4), n = 10, mode = "sum", a = 10, b = Inf)
#' @export
pipsa_clt_prob <- function(mu, sigma, n, mode = c("sum", "mean"), a = -Inf, b = Inf) {
  # ---- [1. GUARDS] ----
  mode <- match.arg(mode)
  if (sigma <= 0 || n < 1) stop("sigma must be > 0 and n >= 1")
  if (a > b) stop("a must be <= b")

  # ---- [2. CORE MATH] ----
  m <- if (mode == "sum") n * mu else mu
  s <- if (mode == "sum") sigma * sqrt(n) else sigma / sqrt(n)
  prob <- pnorm(b, m, s) - pnorm(a, m, s)

  # ---- [3. OUTPUT] ----
  list(mean = m, sd = s, prob = prob)
}

#' Approx binomial
#'
#' Compare Exact Binomial vs Poisson / Normal (+ continuity correction).
#'
#' @section Theory & Exam Note:
#' n > 30 & (np < 5 or nq < 5) -> Poisson; n > 30 & np >= 5 & nq >= 5 -> Normal
#' + CC.
#'
#' @param n Number of trials of the Binomial B(n, p).
#' @param p Probability of success in each trial, in \[0, 1\].
#' @param a Lower bound a of the interval (default `-Inf`, no lower bound:
#'   the Normal is not cut at -0.5).
#' @param b Upper bound b of the interval (default `Inf`, no upper bound).
#' @param include_a Logical; include the lower bound a in the interval (default
#'   `TRUE`).
#' @param include_b Logical; include the upper bound b in the interval (default
#'   `TRUE`).
#' @return List($recommended, $approx, $exact, $normal_cc, $err_normal_cc,
#'   $poisson, $err_poisson).
#' @examples
#' pipsa_approx_binomial(200, 0.01, a = 5, b = Inf, include_a = FALSE)
#' pipsa_approx_binomial(200, 0.10, a = 5, b = Inf, include_a = FALSE)
#' @export
pipsa_approx_binomial <- function(n, p, a = -Inf, b = Inf, include_a = TRUE, include_b = TRUE) {
  # ---- [1. GUARDS] ----
  if (n < 1 || n != round(n)) stop("n must be a positive integer")
  if (p < 0 || p > 1) stop("p must be in [0, 1]")

  # ---- [2. CORE MATH - EDIT HERE] ----
  q <- 1 - p
  r <- .pipsa_int_bounds(a, b, include_a, include_b, top = n)
  lo <- r[["lo"]]
  hi <- r[["hi"]]

  # Exact Binomial
  exact <- .pipsa_range_prob(function(v) pbinom(v, n, p), lo, hi)

  # Normal with continuity correction (+- 0.5)
  sd_n <- sqrt(n * p * q)
  norm_cc <- if (sd_n > 0) .pipsa_cc_normal(a, b, lo, hi, n * p, sd_n) else exact

  # Poisson approximation (n > 30 and np < 5, or nq < 5 counting failures)
  pois_val <- NA_real_
  if (n > 30 && n * p < 5) {
    pois_val <- .pipsa_range_prob(function(v) ppois(v, n * p), lo, hi)
  } else if (n > 30 && n * q < 5) {
    # Y = n - X failures ~ Poisson(nq): lo <= X <= hi <=> n - hi <= Y <= n - lo
    pois_val <- .pipsa_range_prob(function(v) ppois(v, n * q), n - hi, n - lo)
  }

  # ---- [3. OUTPUT] ----
  if (n > 30 && n * p >= 5 && n * q >= 5) {
    rec <- "Normal (with continuity correction)"
    approx_val <- norm_cc
  } else if (n > 30 && (n * p < 5 || n * q < 5)) {
    rec <- "Poisson"
    approx_val <- pois_val
  } else {
    rec <- "Exact Binomial (n <= 30)"
    approx_val <- exact
  }

  list(
    recommended = rec, approx = approx_val, exact = exact,
    normal_cc = norm_cc, err_normal_cc = exact - norm_cc,
    poisson = pois_val, err_poisson = if (is.na(pois_val)) NA_real_ else exact - pois_val
  )
}

#' Approx poisson
#'
#' Compare Exact Poisson vs Normal N(lambda, sqrt(lambda)) + CC.
#'
#' @section Theory & Exam Note:
#' Valid when lambda > 10. Uses continuity correction +- 0.5 on integer bounds.
#'
#' @param lambda Mean of the Poisson distribution, > 0.
#' @param a Lower bound a of the interval (default `-Inf`, no lower bound:
#'   the Normal is not cut at -0.5).
#' @param b Upper bound b of the interval (default `Inf`).
#' @param include_a Logical; include the lower bound a in the interval (default
#'   `TRUE`).
#' @param include_b Logical; include the upper bound b in the interval (default
#'   `TRUE`).
#' @return List($recommended, $valid_normal, $approx, $exact, $normal_cc,
#'   $error).
#' @examples
#' pipsa_approx_poisson(400, a = 450, b = Inf, include_a = TRUE)
#' @export
pipsa_approx_poisson <- function(lambda, a = -Inf, b = Inf, include_a = TRUE, include_b = TRUE) {
  # ---- [1. GUARDS] ----
  if (lambda <= 0) stop("lambda must be > 0")

  # ---- [2. CORE MATH - EDIT HERE] ----
  r <- .pipsa_int_bounds(a, b, include_a, include_b)
  exact <- .pipsa_range_prob(function(v) ppois(v, lambda), r[["lo"]], r[["hi"]])
  norm_cc <- .pipsa_cc_normal(a, b, r[["lo"]], r[["hi"]], lambda, sqrt(lambda))

  # ---- [3. OUTPUT] ----
  valid <- lambda > 10
  rec <- if (valid) "Normal (with continuity correction)" else "Exact Poisson (lambda <= 10)"
  list(
    recommended = rec, valid_normal = valid,
    approx = if (valid) norm_cc else exact,
    exact = exact, normal_cc = norm_cc, error = exact - norm_cc
  )
}

#' Find unknown constant k in a discrete probability function
#'
#' Solves `sum(const + coef * k) = 1` for `k`, builds the probability
#' distribution table, and computes all population statistics.
#'
#' @param x Numeric vector of values of X.
#' @param const Numeric vector of constant terms in P(X = x_i) = const_i + coef_i * k
#'   (default all 0).
#' @param coef Numeric vector of coefficients multiplying k (default all 1).
#' @return List with `k`, `p` (each P(X = x_i)), `table` (from
#'   `pipsa_gen_prob_dist()`) and `stats` (from `pipsa_discrete_popstats()`).
#'   If that k makes some probability negative, there is no valid
#'   distribution: it warns and returns `k` and `p` with `table` and `stats`
#'   `NULL`.
#' @examples
#' # P(X = x) = k * (x + 1) for x = 0, 1, 2, 3
#' pipsa_discrete_find_k(x = 0:3, coef = (0:3) + 1)
#' @export
pipsa_discrete_find_k <- function(x, const = rep(0, length(x)), coef = rep(1, length(x))) {
  if (length(const) != length(x) || length(coef) != length(x)) {
    stop("x, const, and coef must have the same length")
  }
  if (abs(sum(coef)) < 1e-12) stop("sum(coef) cannot be 0")
  k <- (1 - sum(const)) / sum(coef)
  p <- const + coef * k
  p[p < 0 & p > -1e-9] <- 0 # rounding residue, not a real negative
  if (any(p < 0)) {
    warning("Solved k = ", k, " makes some probabilities negative: no valid distribution")
    return(list(k = k, p = p, table = NULL, stats = NULL))
  }
  tbl <- pipsa_gen_prob_dist(x, p, cumulative = TRUE)
  stats <- pipsa_discrete_popstats(tbl)
  list(k = k, p = p, table = tbl, stats = stats)
}

#' Linear transformation Y = aX + b and combination of independent RVs
#'
#' Computes mean, variance, and standard deviation of `Y = a*X + b` or a
#' linear combination `W = sum(coef_i * X_i) + b` of independent random
#' variables. If `normal_a` or `normal_b` is finite, also computes the Normal
#' probability `P(normal_a <= W <= normal_b)`.
#'
#' @param a Multiplier for single variable `Y = a*X + b` (default `1`).
#' @param b Additive shift (default `0`).
#' @param mean_x Mean E[X] (for single variable).
#' @param var_x Variance Var(X) (for single variable).
#' @param coef Numeric vector of coefficients for independent variables `W = sum(coef_i * X_i) + b`.
#' @param means Numeric vector of means E[X_i].
#' @param vars Numeric vector of variances Var(X_i).
#' @param normal_a Optional lower bound for Normal probability P(normal_a <= W <= normal_b).
#' @param normal_b Optional upper bound for Normal probability P(normal_a <= W <= normal_b).
#' @return List with `mean`, `variance`, `sd`, and (if bounds given) `normal_prob`.
#' @examples
#' pipsa_linear_rv(a = 4, b = 2, mean_x = 0.75, var_x = 0.0375)
#' # P(X > Y) where X ~ N(50, 4^2), Y ~ N(48, 3^2): W = X - Y, P(W > 0)
#' pipsa_linear_rv(coef = c(1, -1), means = c(50, 48), vars = c(16, 9), normal_a = 0)
#' @export
pipsa_linear_rv <- function(a = 1, b = 0, mean_x = NULL, var_x = NULL,
                            coef = NULL, means = NULL, vars = NULL,
                            normal_a = -Inf, normal_b = Inf) {
  if (!is.null(coef) && !is.null(means) && !is.null(vars)) {
    if (length(coef) != length(means) || length(coef) != length(vars)) {
      stop("coef, means, and vars must have equal length")
    }
    m <- sum(coef * means) + b
    v <- sum((coef^2) * vars)
  } else if (!is.null(mean_x) && !is.null(var_x)) {
    m <- a * mean_x + b
    v <- (a^2) * var_x
  } else {
    stop("Provide either (mean_x, var_x) or (coef, means, vars)")
  }
  s <- sqrt(v)
  out <- list(mean = m, variance = v, sd = s)
  if (is.finite(normal_a) || is.finite(normal_b)) {
    out$normal_prob <- pipsa_normal_prob(m, s, a = normal_a, b = normal_b)
  }
  out
}

#' Find two constants k1, k2 in a continuous density f(x) = k1*g1(x) + k2*g2(x)
#'
#' Solves the 2x2 linear system for `(k1, k2)` using total area = 1 plus one
#' extra condition: `"mean"` (`E[X] = cond_val`), `"prob"` (`P(c1 <= X <= d1) = cond_val`),
#' `"cond_prob"` (`P(c1 <= X <= d1 | c2 <= X <= d2) = cond_val`), or `"ratio"`
#' (`f(d1) = cond_val * f(c1)`).
#'
#' @param g1 Function of x multiplying k1.
#' @param g2 Function of x multiplying k2.
#' @param lower Lower bound of support.
#' @param upper Upper bound of support.
#' @param cond_type Type of second condition: `"mean"`, `"prob"`, `"cond_prob"`, or `"ratio"`.
#' @param cond_val Target numeric value of the second condition.
#' @param c1,d1 Bounds (or evaluation points for `"ratio"`) of the condition.
#' @param c2,d2 Conditioning interval bounds for `"cond_prob"`.
#' @param breaks Optional breakpoints for numerical integration.
#' @return List with `k1`, `k2` and `pdf` (the solved density function).
#' @examples
#' # f(x) = a + b*x on [0, 1] with f(1) = 2 * f(0)
#' pipsa_cont_find_2k(function(x) 1, function(x) x, 0, 1,
#'                    cond_type = "ratio", cond_val = 2, c1 = 0, d1 = 1)
#' @export
pipsa_cont_find_2k <- function(g1, g2, lower, upper,
                               cond_type = c("mean", "prob", "cond_prob", "ratio"),
                               cond_val, c1 = lower, d1 = upper,
                               c2 = lower, d2 = upper, breaks = NULL) {
  cond_type <- match.arg(cond_type)
  I <- function(fn, lo, hi) pipsa_cont_integrate(fn, lo, hi, breaks = breaks)
  row1 <- c(I(g1, lower, upper), I(g2, lower, upper))
  if (cond_type == "mean") {
    row2 <- c(I(function(x) x * g1(x), lower, upper), I(function(x) x * g2(x), lower, upper))
    rhs <- c(1, cond_val)
  } else if (cond_type == "prob") {
    row2 <- c(I(g1, c1, d1), I(g2, c1, d1))
    rhs <- c(1, cond_val)
  } else if (cond_type == "cond_prob") {
    # P(c1<=X<=d1) - cond_val * P(c2<=X<=d2) = 0
    row2 <- c(
      I(g1, c1, d1) - cond_val * I(g1, c2, d2),
      I(g2, c1, d1) - cond_val * I(g2, c2, d2)
    )
    rhs <- c(1, 0)
  } else {
    # f(d1) - cond_val * f(c1) = 0
    row2 <- c(g1(d1) - cond_val * g1(c1), g2(d1) - cond_val * g2(c1))
    rhs <- c(1, 0)
  }
  sol <- solve(rbind(row1, row2), rhs)
  k1 <- sol[1]; k2 <- sol[2]
  pdf <- function(x) k1 * g1(x) + k2 * g2(x)
  list(k1 = k1, k2 = k2, pdf = pdf)
}

#' Continuous Uniform distribution U(a, b)
#'
#' Computes density, moments, quartiles, IQR, interval probability, and quantile
#' for `X ~ U(a, b)`.
#'
#' @param a Lower endpoint of the uniform interval.
#' @param b Upper endpoint of the uniform interval (`b > a`).
#' @param lo Optional lower bound for `P(lo <= X <= hi)` (default `-Inf`).
#' @param hi Optional upper bound for `P(lo <= X <= hi)` (default `Inf`).
#' @param q Probability for quantile `Q(q)` (default `0.5`).
#' @return List with `density`, `mean`, `variance`, `sd`, `q1`, `median`, `q3`,
#'   `iqr`, `prob`, `quantile`.
#' @examples
#' pipsa_cont_uniform(10, 30, lo = 15, hi = 24)
#' @export
pipsa_cont_uniform <- function(a, b, lo = -Inf, hi = Inf, q = 0.5) {
  if (b <= a) stop("b must be strictly greater than a")
  prob <- punif(hi, a, b) - punif(lo, a, b)
  q1 <- qunif(0.25, a, b)
  q3 <- qunif(0.75, a, b)
  list(
    density = 1 / (b - a),
    mean = (a + b) / 2,
    variance = (b - a)^2 / 12,
    sd = (b - a) / sqrt(12),
    q1 = q1, median = (a + b) / 2, q3 = q3, iqr = q3 - q1,
    prob = prob,
    quantile = qunif(q, a, b)
  )
}

#' Exponential distribution Exp(lambda)
#'
#' Computes moments, median, quantile, and interval probabilities for
#' `X ~ Exp(rate)`. Accepts either `rate` (lambda) or `mean` (1/lambda).
#'
#' @param rate Rate parameter lambda > 0 (optional if `mean` is given).
#' @param mean Mean 1/lambda > 0 (optional if `rate` is given).
#' @param lo Lower bound for `P(lo <= X <= hi)` (default `0`).
#' @param hi Upper bound for `P(lo <= X <= hi)` (default `Inf`).
#' @param q Probability for quantile `Q(q)` (default `0.5`).
#' @return List with `rate`, `mean`, `variance`, `sd`, `median`, `quantile`,
#'   `prob`, `p_le_lo`, `p_gt_hi`.
#' @examples
#' pipsa_cont_exponential(mean = 10, lo = 5, hi = 15)
#' @export
pipsa_cont_exponential <- function(rate = NULL, mean = NULL, lo = 0, hi = Inf, q = 0.5) {
  if (is.null(rate) && is.null(mean)) stop("Provide either rate (lambda) or mean")
  if (is.null(rate)) rate <- 1 / mean
  if (rate <= 0) stop("rate must be > 0")
  p_lo <- if (lo <= 0) 0 else pexp(lo, rate)
  p_hi <- if (is.infinite(hi)) 1 else pexp(hi, rate)
  list(
    rate = rate,
    mean = 1 / rate,
    variance = 1 / rate^2,
    sd = 1 / rate,
    median = log(2) / rate,
    quantile = qexp(q, rate),
    prob = max(0, p_hi - p_lo),
    p_le_lo = p_lo,
    p_gt_hi = 1 - p_hi
  )
}

#' Normal cut-offs, admitted band, and expected counts
#'
#' Computes lower/upper cut-off limits for bottom/top percentages in a Normal
#' distribution `N(mu, sigma)`, conditional probabilities within the admitted
#' band, and expected counts out of `N`.
#'
#' @param mu Mean of the Normal distribution.
#' @param sigma Standard deviation (> 0).
#' @param bottom Proportion in the bottom tail (default `0`).
#' @param top Proportion in the top tail (default `0`).
#' @param value Optional threshold inside the admitted band to compute
#'   `P(X > value | admitted)` and `P(X < value | admitted)`.
#' @param N Optional total number of individuals to compute expected counts.
#' @return List with `lower_limit`, `upper_limit`, `share_admitted`,
#'   `p_above_given_admitted`, `p_below_given_admitted`, and expected counts.
#' @examples
#' # Batteries N(40, 6): bottom 10%, top 20%, % standard > 42
#' pipsa_normal_cutoff(mu = 40, sigma = 6, bottom = 0.10, top = 0.20, value = 42, N = 300)
#' @export
pipsa_normal_cutoff <- function(mu, sigma, bottom = 0, top = 0, value = NULL, N = NULL) {
  if (sigma <= 0) stop("sigma must be > 0")
  if (bottom < 0 || top < 0 || bottom + top >= 1) stop("Invalid bottom/top proportions")
  lo <- if (bottom > 0) qnorm(bottom, mu, sigma) else -Inf
  hi <- if (top > 0) qnorm(1 - top, mu, sigma) else Inf
  share <- 1 - bottom - top
  out <- list(
    lower_limit = lo, upper_limit = hi, share_admitted = share,
    q1 = qnorm(0.25, mu, sigma), q3 = qnorm(0.75, mu, sigma)
  )
  if (!is.null(value)) {
    p_above <- if (value >= hi) 0 else if (value <= lo) share else pnorm(hi, mu, sigma) - pnorm(value, mu, sigma)
    p_below <- if (value <= lo) 0 else if (value >= hi) share else pnorm(value, mu, sigma) - pnorm(lo, mu, sigma)
    out$p_above_given_admitted <- p_above / share
    out$p_below_given_admitted <- p_below / share
  }
  if (!is.null(N)) {
    out$expected_admitted <- N * share
    if (!is.null(value)) out$expected_admitted_above <- N * share * out$p_above_given_admitted
  }
  out
}

#' Negative Binomial (Pascal): trial number of the r-th success
#'
#' Course parameterization where `N` is the trial number on which the `r`-th
#' success occurs (`N >= r`).
#'
#' @param r Number of successes required (integer >= 1).
#' @param p Probability of success per trial in (0, 1].
#' @param n Trial number (`n >= r`).
#' @return List with `p_exact` P(N = n), `p_at_most` P(N <= n),
#'   `p_more_than` P(N > n), `mean`, `variance`, `sd`.
#' @examples
#' pipsa_negbinom(r = 3, p = 0.2, n = 10)
#' @export
pipsa_negbinom <- function(r, p, n) {
  if (r < 1 || n < r) stop("Need integer r >= 1 and n >= r")
  if (p <= 0 || p > 1) stop("p must be in (0, 1]")
  p_eq <- dnbinom(n - r, size = r, prob = p)
  p_le <- pnbinom(n - r, size = r, prob = p)
  v <- r * (1 - p) / p^2
  list(
    p_exact = p_eq, p_at_most = p_le, p_more_than = 1 - p_le,
    mean = r / p, variance = v, sd = sqrt(v)
  )
}
