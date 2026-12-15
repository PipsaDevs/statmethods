# ==============================================================================
# CHAPTER 6: STATISTICAL INFERENCE
# Point estimation, sampling distributions, sample size, confidence intervals
# and hypothesis tests. Theory & exam notes live in each function's roxygen
# documentation (section "Theory & Exam Note").
#
# CONVENTIONS (UMA course - DO NOT CHANGE):
# * Moodle numeric answers are TRUNCATED (cut) to 4 decimals, NEVER rounded.
# * Sample variance = quasi-variance s^2 (divides by n - 1, R's var()).
#   If an exercise gives biased variance s_n^2 (divides by n), set s_biased = TRUE.
# * Naming rule: sigma* = population SD, s* = sample SD, *_sq = VARIANCE.
# * Every function is split in [1. GUARDS & INPUTS], [2. CORE MATH] and
#   [3. OUTPUT] blocks: only edit the CORE MATH block during an exam.
# ==============================================================================


### CHAPTER 6 HELPERS (used by the functions below; paste them too)

#' Truncate to 4 decimals
#'
#' Cuts (never rounds) a number to 4 decimals, as Moodle expects.
#'
#' @param v Numeric vector (or matrix) to truncate.
#' @return `v` truncated to 4 decimals.
#' @noRd
.pipsa_tr <- function(v) {
  sign(v) * trunc(abs(v) * 1e4 + 1e-8) / 1e4 + 0
}

#' Check the significance level
#'
#' Turns a confidence level into `alpha = 1 - conf` and checks that alpha is a
#' single number in (0, 1).
#'
#' @param alpha Significance level in (0, 1).
#' @param conf Optional confidence level; overrides `alpha` when given.
#' @return The checked alpha.
#' @noRd
.pipsa_alpha <- function(alpha, conf = NULL) {
  if (!is.null(conf)) alpha <- 1 - conf
  if (!is.numeric(alpha) || length(alpha) != 1 || alpha <= 0 || alpha >= 1) {
    stop("alpha must be a scalar in (0, 1); alpha = 1 - conf")
  }
  alpha
}

#' Raw sample from data or a frequency table
#'
#' Checks a sample and expands it when frequencies are given.
#'
#' @param x Numeric vector of observations (or distinct values if `ni` is
#'   given), or `NULL`.
#' @param ni Optional non-negative integer frequencies matching `x`.
#' @param name Name of the sample in error messages ("x", "x1" or "x2").
#' @return The raw observations, or `NULL` when `x` is `NULL`.
#' @noRd
.pipsa_raw <- function(x, ni = NULL, name = "x") {
  ni_name <- sub("^x", "ni", name)
  if (is.null(x)) {
    if (!is.null(ni)) stop(ni_name, " was given without ", name)
    return(NULL)
  }
  if (anyNA(x) || !all(is.finite(x))) stop(name, " must be finite numeric with no NA")
  if (is.null(ni)) return(x)
  if (length(ni) != length(x) || anyNA(ni) || any(ni < 0) || any(ni != round(ni))) {
    stop(ni_name, " must be non-negative integers with the same length as ", name)
  }
  rep(x, ni)
}

#' Standard error and pivot of one sample mean
#'
#' Applies the course rule: known sigma or n > 30 -> Normal; unknown sigma and
#' n <= 30 -> t(n - 1). Multiplies by the finite population correction when N
#' is finite.
#'
#' @param n Sample size (number of observations).
#' @param sigma Population SD, or `NULL` when unknown.
#' @param s Sample quasi-SD (used when `sigma` is `NULL`).
#' @param N Population size (default `Inf`, no correction).
#' @return List($se, $df (NA for the Normal), $method).
#' @noRd
.pipsa_mean_se <- function(n, sigma = NULL, s = NULL, N = Inf) {
  fpc <- if (is.finite(N)) sqrt((N - n) / (N - 1)) else 1
  known <- !is.null(sigma)
  df <- if (known || n > 30) NA_real_ else n - 1
  method <- if (known) {
    "Normal (known sigma)"
  } else if (is.na(df)) {
    "Normal (unknown sigma, n > 30)"
  } else {
    paste0("t(", df, ")")
  }
  list(se = ((if (known) sigma else s) / sqrt(n)) * fpc, df = df, method = method)
}

#' Standard error of a difference of two means
#'
#' Course rule: both sigmas known -> Normal; n1 + n2 > 30 -> Normal with the
#' sample variances; otherwise a preliminary F test (unless `equal_var` is
#' given) chooses the pooled t(n1 + n2 - 2) or the Welch UMA t(f), with
#' f = (v1 + v2)^2 / (v1^2 / (n1 + 1) + v2^2 / (n2 + 1)) - 2.
#'
#' @param n1 Size of sample 1.
#' @param n2 Size of sample 2.
#' @param s1_sq Quasi-variance of sample 1.
#' @param s2_sq Quasi-variance of sample 2.
#' @param sigma1 Population SD of sample 1, or `NULL` when unknown.
#' @param sigma2 Population SD of sample 2, or `NULL` when unknown.
#' @param alpha Significance level of the preliminary F test.
#' @param equal_var `TRUE`/`FALSE` to skip the F test, or `NULL` to run it.
#' @param round_welch_df Logical; round the Welch degrees of freedom.
#' @return List($case ("known", "large", "pooled" or "welch"), $se, $df (NA for
#'   the Normal), $sp, $f_ratio, $equal_var).
#' @noRd
.pipsa_two_means_se <- function(n1, n2, s1_sq, s2_sq, sigma1 = NULL, sigma2 = NULL,
                                alpha = 0.05, equal_var = NULL, round_welch_df = FALSE) {
  df <- NA_real_
  sp <- NA_real_
  f_ratio <- NA_real_
  if (!is.null(sigma1) && !is.null(sigma2)) {
    case <- "known"
    se <- sqrt(sigma1^2 / n1 + sigma2^2 / n2)
  } else if (n1 + n2 > 30) {
    case <- "large"
    se <- sqrt(s1_sq / n1 + s2_sq / n2)
  } else {
    f_ratio <- s1_sq / s2_sq
    if (is.null(equal_var)) {
      # Both samples constant: 0 / 0 = NaN, but the variances ARE equal (0)
      f_lo <- qf(alpha / 2, n1 - 1, n2 - 1)
      f_hi <- qf(1 - alpha / 2, n1 - 1, n2 - 1)
      equal_var <- is.nan(f_ratio) || (f_ratio >= f_lo && f_ratio <= f_hi)
    }
    if (equal_var) {
      case <- "pooled"
      sp <- sqrt(((n1 - 1) * s1_sq + (n2 - 1) * s2_sq) / (n1 + n2 - 2))
      se <- sp * sqrt(1 / n1 + 1 / n2)
      df <- n1 + n2 - 2
    } else {
      case <- "welch"
      v1 <- s1_sq / n1
      v2 <- s2_sq / n2
      f_val <- (v1 + v2)^2 / (v1^2 / (n1 + 1) + v2^2 / (n2 + 1)) - 2
      df <- if (round_welch_df) max(1, round(f_val)) else f_val
      se <- sqrt(v1 + v2)
    }
  }
  list(case = case, se = se, df = df, sp = sp, f_ratio = f_ratio, equal_var = equal_var)
}

#' Quantile and distribution functions of a z or t pivot
#'
#' @param df Degrees of freedom of the t distribution, or `NA` for N(0, 1).
#' @return List($q, $p) with the quantile and cumulative distribution functions.
#' @noRd
.pipsa_pivot <- function(df = NA_real_) {
  if (is.na(df)) {
    list(q = qnorm, p = pnorm)
  } else {
    list(q = function(v) qt(v, df), p = function(v) pt(v, df))
  }
}

#' Print a chi-square test result
#'
#' Prints the exact values and the Moodle values (truncated to 4 decimals).
#'
#' @param stat Value of the chi-square statistic.
#' @param crit Critical value of the test.
#' @param pval P-value of the test.
#' @return `NULL`, invisibly; called for its printed output.
#' @noRd
.pipsa_print_chisq <- function(stat, crit, pval) {
  cat("Exact  : chi2 =", stat, "| crit =", crit, "| p-value =", pval, "\n")
  cat(
    "Moodle : chi2 =", sprintf("%.4f", .pipsa_tr(stat)),
    "| crit =", sprintf("%.4f", .pipsa_tr(crit)),
    "| p =", sprintf("%.4f", .pipsa_tr(pval)), "\n"
  )
  invisible(NULL)
}


### CHAPTER 6A: POINT ESTIMATION, SAMPLING DISTRIBUTIONS & SAMPLE SIZE

#' Point estimators
#'
#' Unbiased point estimators (mean, quasi-variance s^2, proportion).
#'
#' @section Theory & Exam Note:
#' R's var(raw) ALREADY divides by n - 1 (quasi-variance). Do NOT rescale it!
#'
#' Unbiased, minimum-variance point estimators: sample mean Xbar estimates mu,
#' sample quasi-variance S^2 estimates sigma^2 and sample proportion p_hat
#' estimates p. If an exercise gives the biased sample variance s_n^2 (divides
#' by n), convert it with S^2 = (n / (n - 1)) * s_n^2.
#'
#' @param x Numeric vector of raw observations (or distinct values if `ni` is
#'   given).
#' @param ni Optional absolute frequencies matching `x`; each value is repeated
#'   `ni` times.
#' @param prop_cond Optional function returning `TRUE`/`FALSE` for each
#'   observation, used to compute a sample proportion (e.g. `function(v) v >=
#'   2`).
#' @return List($n, $mean, $quasivariance, $quasisd, $var_biased, $proportion).
#' @examples
#' pipsa_point_estimators(0:5,
#'   ni = c(10, 8, 12, 9, 7, 3),
#'   prop_cond = function(v) v >= 2
#' )
#' @section All-in-one:
#' Gives in one call the results of [pipsa_mean()], [pipsa_quasi_variance()] and
#' [pipsa_variance()] (`$var_biased`).
#' @export
pipsa_point_estimators <- function(x, ni = NULL, prop_cond = NULL) {
  # ---- [1. GUARDS & INPUTS] ----
  raw <- .pipsa_raw(x, ni)
  n <- length(raw)
  if (n < 2) stop("At least 2 observations are needed to compute quasi-variance")

  # ---- [2. CORE MATH] ----
  m <- mean(raw)
  qv <- var(raw)
  vb <- qv * (n - 1) / n
  p_hat <- if (is.null(prop_cond)) NA_real_ else mean(prop_cond(raw))

  # ---- [3. OUTPUT] ----
  list(
    n = n, mean = m, quasivariance = qv, quasisd = sqrt(qv),
    var_biased = vb, proportion = p_hat
  )
}

#' Sampling mean probability
#'
#' Probability for sample mean Xbar: P(a <= Xbar <= b).
#'
#' @section Theory & Exam Note:
#' sigma known or n > 30 -> Normal; sigma unknown & n <= 30 -> t(n - 1).
#' sigma = pop SD, s = sample quasi-SD (set s_biased = TRUE if s divides by n).
#'
#' Sampling pivots from N(mu, sigma):
#' - Xbar ~ N(mu, sigma / sqrt(n)) when sigma is known (or n > 30 using S).
#' - (Xbar - mu) / (S / sqrt(n)) ~ t(n - 1) when sigma is unknown and n <= 30.
#' - Finite population of size N (without replacement): multiply the standard
#' error by sqrt((N - n) / (N - 1)).
#' - Large-sample proportion: p_hat ~ N(p, sqrt(p * (1 - p) / n)).
#'
#' @param mu Population mean of the sampled variable.
#' @param n Sample size (positive integer).
#' @param a Lower bound or first parameter.
#' @param b Upper bound or second parameter.
#' @param sigma Known population standard deviation (use `sigma_sq` for the
#'   variance).
#' @param sigma_sq Known population variance (alternative to `sigma`).
#' @param s Or sigma_sq / s_sq.
#' @param s_sq Sample quasi-variance, used when `sigma` is unknown (alternative
#'   to `s`).
#' @param s_biased Logical; `TRUE` if given sample SDs/variances divide by `n`
#'   instead of `n - 1`.
#' @param N Population size for the finite population correction (default `Inf`,
#'   no correction).
#' @return List($dist, $se, $prob).
#' @examples
#' pipsa_sampling_mean_prob(mu = 6, n = 25, a = -Inf, b = 6.3, sigma = 2)
#' pipsa_sampling_mean_prob(mu = 0, n = 16, a = -8, b = 8, s = 10.85)
#' @export
pipsa_sampling_mean_prob <- function(mu, n, a = -Inf, b = Inf,
                                     sigma = NULL, sigma_sq = NULL,
                                     s = NULL, s_sq = NULL,
                                     s_biased = FALSE, N = Inf) {
  # ---- [1. GUARDS & INPUTS] ----
  if (n < 1 || n != round(n)) stop("n must be a positive integer")
  if (a > b) stop("a must be <= b")
  if (is.finite(N) && n > N) stop("Sample size n cannot exceed finite population N")
  if (is.null(sigma) && !is.null(sigma_sq)) sigma <- sqrt(sigma_sq)
  if (is.null(s) && !is.null(s_sq)) s <- sqrt(s_sq)
  if (!is.null(sigma)) {
    if (sigma <= 0) stop("sigma must be > 0")
  } else {
    if (is.null(s)) stop("Provide either sigma/sigma_sq or s/s_sq")
    if (n < 2) stop("n must be >= 2 when using sample s")
    if (s_biased) s <- s * sqrt(n / (n - 1))
    if (s <= 0) stop("s must be > 0")
  }

  # ---- [2. CORE MATH - EDIT HERE] ----
  piv <- .pipsa_mean_se(n, sigma, s, N)
  se <- piv$se
  if (is.na(piv$df)) {
    prob <- pnorm(b, mu, se) - pnorm(a, mu, se)
  } else {
    pa <- if (is.infinite(a)) 0 else pt((a - mu) / se, df = piv$df)
    pb <- if (is.infinite(b)) 1 else pt((b - mu) / se, df = piv$df)
    prob <- pb - pa
  }

  # ---- [3. OUTPUT] ----
  list(dist = piv$method, se = se, prob = prob)
}

#' Sampling variance probability
#'
#' Probability for sample variance S^2: P(s2_low <= S^2 <= s2_high).
#'
#' @section Theory & Exam Note:
#' Quasi-variance S^2: (n - 1) * S^2 / sigma^2 ~ Chi-square(n - 1).
#' Biased variance S_n^2 (s_biased = TRUE): n * S_n^2 / sigma^2 ~ Chi-square(n -
#' 1).
#' Pass sigma_sq (variance) OR sigma (SD). Alias sigma2 also accepted for
#' variance.
#'
#' Chi-square(n) = Z_1^2 + ... + Z_n^2 with independent Z_i ~ N(0, 1): it is
#' non-negative and additive, with mean n and variance 2n.
#'
#' @param sigma_sq Or sigma / sigma2.
#' @param n Sample size, >= 2.
#' @param s2_low Lower bound for the sample variance S^2 (default 0).
#' @param s2_high Upper bound for the sample variance S^2 (default `Inf`).
#' @param sigma Population standard deviation (alternative to `sigma_sq`).
#' @param sigma2 Alias for `sigma_sq` (known population variance).
#' @param s_biased Logical; `TRUE` if given sample SDs/variances divide by `n`
#'   instead of `n - 1`.
#' @return List($df, $prob).
#' @examples
#' pipsa_sampling_var_prob(sigma = 1200, n = 25, s2_low = 2500, s2_high = Inf)
#' @export
pipsa_sampling_var_prob <- function(sigma_sq = NULL, n, s2_low = 0, s2_high = Inf,
                                    sigma = NULL, sigma2 = NULL, s_biased = FALSE) {
  # ---- [1. GUARDS & INPUTS] ----
  if (is.null(sigma_sq) && !is.null(sigma2)) sigma_sq <- sigma2
  if (is.null(sigma_sq) && !is.null(sigma)) sigma_sq <- sigma^2
  if (is.null(sigma_sq) || sigma_sq <= 0) stop("Provide positive sigma_sq (variance) or sigma (SD)")
  if (n < 2 || n != round(n)) stop("n must be an integer >= 2")
  if (s2_low > s2_high) stop("s2_low must be <= s2_high")

  # ---- [2. CORE MATH] ----
  df <- n - 1
  mult <- if (s_biased) n else (n - 1)
  pa <- if (s2_low <= 0) 0 else pchisq(mult * s2_low / sigma_sq, df)
  pb <- if (is.infinite(s2_high)) 1 else pchisq(mult * s2_high / sigma_sq, df)

  # ---- [3. OUTPUT] ----
  list(df = df, prob = pb - pa)
}

#' Sample size mean
#'
#' Minimum sample size n for mean with max error E at confidence 1-alpha.
#'
#' @section Theory & Exam Note:
#' n0 = (z_(alpha/2) * sigma / E)^2; finite pop: N * n0 / (N - 1 + n0). Always
#' ceiling().
#'
#' Minimum sample size: solve E = z_(alpha/2) * SE for n and ALWAYS round up.
#'
#' @param E Maximum admissible error (half-width of the interval), > 0.
#' @param alpha Significance level in (0, 1) (default 0.05). Ignored if `conf`
#'   is given.
#' @param sigma Population standard deviation, > 0.
#' @param N Population size (for finite population correction, default `Inf`).
#' @param current_n Sample size already collected; the result also reports how
#'   many more observations are needed (default 0).
#' @param conf Optional confidence level in (0, 1), e.g. 0.95; overrides `alpha`
#'   with `1 - conf`.
#' @return List($n_exact, $n_required, $additional_needed).
#' @examples
#' pipsa_sample_size_mean(E = 1.2, conf = 0.95, sigma = 10, current_n = 144)
#' @export
pipsa_sample_size_mean <- function(E, alpha = 0.05, sigma, N = Inf,
                                   current_n = 0, conf = NULL) {
  # ---- [1. GUARDS] ----
  alpha <- .pipsa_alpha(alpha, conf)
  if (E <= 0 || sigma <= 0) stop("E and sigma must be > 0")

  # ---- [2. CORE MATH] ----
  z <- qnorm(1 - alpha / 2)
  n0 <- (z * sigma / E)^2
  n_req <- if (is.finite(N)) ceiling((N * n0) / (N - 1 + n0)) else ceiling(n0)

  # ---- [3. OUTPUT] ----
  list(n_exact = n0, n_required = n_req, additional_needed = max(0, n_req - current_n))
}

#' Sample size prop
#'
#' Minimum sample size n for proportion with max error E (p = 0.5 worst case).
#'
#' @section Theory & Exam Note:
#' Minimum sample size: solve E = z_(alpha/2) * sqrt(p * (1 - p) / n) for n and
#' ALWAYS round up with ceiling(). With unknown p use the worst case p = 0.5.
#'
#' @param E Maximum admissible error (half-width of the interval), > 0.
#' @param alpha Significance level in (0, 1) (default 0.05). Ignored if `conf`
#'   is given.
#' @param p Probability or quantile order in \[0, 1\].
#' @param N Population size (for finite population correction, default `Inf`).
#' @param current_n Sample size already collected; the result also reports how
#'   many more observations are needed (default 0).
#' @param conf Optional confidence level in (0, 1), e.g. 0.95; overrides `alpha`
#'   with `1 - conf`.
#' @return List($n_exact, $n_required, $additional_needed).
#' @examples
#' pipsa_sample_size_prop(E = 0.03, conf = 0.95)
#' @export
pipsa_sample_size_prop <- function(E, alpha = 0.05, p = 0.5, N = Inf,
                                   current_n = 0, conf = NULL) {
  # ---- [1. GUARDS] ----
  alpha <- .pipsa_alpha(alpha, conf)
  if (E <= 0 || p <= 0 || p >= 1) stop("E must be > 0 and p in (0, 1)")

  # ---- [2. CORE MATH] ----
  z <- qnorm(1 - alpha / 2)
  n0 <- (z^2 * p * (1 - p)) / E^2
  n_req <- if (is.finite(N)) ceiling((N * n0) / (N - 1 + n0)) else ceiling(n0)

  # ---- [3. OUTPUT] ----
  list(n_exact = n0, n_required = n_req, additional_needed = max(0, n_req - current_n))
}


# ==============================================================================
# [CAP6-CI] CHAPTER 6B: CONFIDENCE INTERVALS (ANNEX A COMPLETE)
# Naming rule: sigma* = pop SD, s* = sample SD, *_sq = VARIANCE.
# ==============================================================================

#' CI mean
#'
#' Confidence interval for ONE population mean (mu).
#'
#' @section Theory & Exam Note:
#' sigma known or n > 30 -> xbar +- z_(alpha/2) * se
#' sigma unknown & n<=30 -> xbar +- t_(alpha/2, n-1) * se
#' Use s_biased = TRUE if exam gives biased s_n / s_n^2 (divides by n).
#'
#' Confidence level = 1 - alpha (probability that the interval contains the
#' parameter); significance level = alpha (risk of error).
#' T(n) = Z / sqrt(Chi-square(n) / n) is symmetric around 0 and approaches
#' N(0, 1) for n > 30; its variance is n / (n - 2) for n > 2.
#'
#' @param alpha Significance level in (0, 1) (default 0.05). Ignored if `conf`
#'   is given.
#' @param x Numeric vector of raw observations (or distinct values if `ni` is
#'   given).
#' @param ni Optional vector of absolute frequencies matching `x`.
#' @param xbar Sample mean, if `x` is not given.
#' @param n Sample size (positive integer).
#' @param sigma Known population standard deviation (use `sigma_sq` for the
#'   variance).
#' @param sigma_sq Known population variance (alternative to `sigma`).
#' @param s Sample quasi-standard deviation (divides by n - 1; see `s_biased`).
#' @param s_sq Sample quasi-variance (alternative to `s`).
#' @param s_biased Logical; `TRUE` if given sample SDs/variances divide by `n`
#'   instead of `n - 1`.
#' @param N Population size (for finite population correction, default `Inf`).
#' @param conf Optional confidence level in (0, 1) (alternative to `alpha = 1 -
#'   conf`).
#' @return List($method, $estimate, $se, $crit, $margin, $ci).
#' @examples
#' datos <- c(12.1, 11.8, 12.5, 12.0, 11.6, 12.3, 12.2, 11.9)
#' pipsa_ci_mean(conf = 0.95, x = datos)
#' pipsa_ci_mean(alpha = 0.05, xbar = 160, n = 144, sigma = 10)
#' @export
pipsa_ci_mean <- function(alpha = 0.05, x = NULL, ni = NULL,
                          xbar = NULL, n = NULL,
                          sigma = NULL, sigma_sq = NULL,
                          s = NULL, s_sq = NULL,
                          s_biased = FALSE, N = Inf, conf = NULL) {
  # ---- [1. GUARDS & INPUTS - DO NOT EDIT] ----
  alpha <- .pipsa_alpha(alpha, conf)
  if (!is.null(x)) {
    raw <- .pipsa_raw(x, ni)
    xbar <- mean(raw)
    s <- sd(raw)
    n <- length(raw)
  }
  if (is.null(sigma) && !is.null(sigma_sq)) sigma <- sqrt(sigma_sq)
  if (is.null(s) && !is.null(s_sq)) s <- sqrt(s_sq)
  if (is.null(xbar) || is.null(n) || n < 1) stop("Provide x or valid (xbar, n)")
  if (is.finite(N) && n > N) stop("Sample size n cannot exceed finite population N")
  if (s_biased && is.null(x) && !is.null(s)) {
    if (n < 2) stop("n must be >= 2 when s_biased = TRUE")
    s <- s * sqrt(n / (n - 1))
  }
  if (!is.null(sigma)) {
    if (sigma <= 0) stop("sigma must be > 0")
  } else {
    # n first: a single observation has sd(x) = NA
    if (n < 2) stop("n must be >= 2 when sigma is unknown")
    if (is.null(s) || s <= 0) stop("Provide positive s/s_sq or sigma/sigma_sq")
  }

  # ---- [2. CORE MATH - EDIT HERE] ----
  piv <- .pipsa_mean_se(n, sigma, s, N)
  se <- piv$se
  crit <- if (is.na(piv$df)) qnorm(1 - alpha / 2) else qt(1 - alpha / 2, piv$df)
  margin <- crit * se
  ci <- c(lower = xbar - margin, upper = xbar + margin)

  # ---- [3. OUTPUT] ----
  list(method = piv$method, estimate = xbar, se = se, crit = crit, margin = margin, ci = ci)
}

#' CI variance
#'
#' Confidence interval for ONE population variance (sigma^2) and SD (sigma).
#'
#' @section Theory & Exam Note:
#' \[(n - 1)*s^2 / chi2_(1 - alpha/2, n-1) , (n - 1)*s^2 / chi2_(alpha/2, n-1)\].
#' Accepts s (SD), s_sq (variance), or s2 (alias for variance).
#'
#' @param alpha Significance level in (0, 1) (default 0.05). Ignored if `conf`
#'   is given.
#' @param x Numeric vector of observations (or values if `ni` is provided).
#' @param ni Optional vector of absolute frequencies matching `x`.
#' @param s Sample quasi-standard deviation, if `x` is not given.
#' @param s_sq Sample quasi-variance (alternative to `s`).
#' @param s2 Alias for `s_sq` (sample quasi-variance).
#' @param n Sample size (positive integer).
#' @param s_biased Logical; `TRUE` if given sample SDs/variances divide by `n`
#'   instead of `n - 1`.
#' @param conf Optional confidence level in (0, 1) (alternative to `alpha = 1 -
#'   conf`).
#' @return List($s_sq, $df, $ci, $ci_variance, $ci_sd).
#' @examples
#' datos <- c(12.1, 11.8, 12.5, 12.0, 11.6, 12.3, 12.2, 11.9)
#' pipsa_ci_variance(conf = 0.95, x = datos)
#' pipsa_ci_variance(alpha = 0.05, s = 2.1, n = 15)
#' @export
pipsa_ci_variance <- function(alpha = 0.05, x = NULL, ni = NULL,
                              s = NULL, s_sq = NULL, s2 = NULL,
                              n = NULL, s_biased = FALSE, conf = NULL) {
  # ---- [1. GUARDS & INPUTS] ----
  alpha <- .pipsa_alpha(alpha, conf)
  if (!is.null(x)) {
    raw <- .pipsa_raw(x, ni)
    s_sq <- var(raw)
    n <- length(raw)
  }
  if (is.null(s_sq) && !is.null(s2)) s_sq <- s2
  if (is.null(s_sq) && !is.null(s)) s_sq <- s^2
  if (is.null(n) || n < 2) stop("n must be >= 2")
  if (is.null(s_sq) || s_sq <= 0) stop("Provide positive s or s_sq (variance)")
  if (s_biased && is.null(x)) s_sq <- s_sq * n / (n - 1)

  # ---- [2. CORE MATH] ----
  df <- n - 1
  num <- df * s_sq
  ci_var <- c(
    lower = num / qchisq(1 - alpha / 2, df),
    upper = num / qchisq(alpha / 2, df)
  )

  # ---- [3. OUTPUT] ----
  list(s_sq = s_sq, df = df, ci = ci_var, ci_variance = ci_var, ci_sd = sqrt(ci_var))
}

#' CI proportion
#'
#' Confidence interval for ONE population proportion p.
#'
#' @section Theory & Exam Note:
#' p_hat +- z_(alpha/2) * sqrt(p_hat * (1 - p_hat) / n).
#' Finite population of size N (without replacement): multiply the standard
#' error by sqrt((N - n) / (N - 1)), as for the mean.
#'
#' @param alpha Significance level in (0, 1) (default 0.05). Ignored if `conf`
#'   is given.
#' @param n Sample size (positive integer).
#' @param p_hat Sample proportion, if `successes` is not given.
#' @param successes Number of successes in the sample (alternative to `p_hat`).
#' @param conf Optional confidence level in (0, 1) (alternative to `alpha = 1 -
#'   conf`).
#' @param N Population size (for finite population correction, default `Inf`).
#' @return List($p_hat, $se, $crit, $margin, $ci).
#' @examples
#' pipsa_ci_proportion(alpha = 0.05, n = 500, p_hat = 0.43)
#' pipsa_ci_proportion(conf = 0.95, n = 150, successes = 27)
#' pipsa_ci_proportion(conf = 0.95, n = 150, successes = 27, N = 1000)
#' @export
pipsa_ci_proportion <- function(alpha = 0.05, n, p_hat = NULL,
                                successes = NULL, conf = NULL, N = Inf) {
  # ---- [1. GUARDS & INPUTS] ----
  alpha <- .pipsa_alpha(alpha, conf)
  if (missing(n) || is.null(n) || n < 1) stop("n must be >= 1")
  if (is.finite(N) && n > N) {
    stop("Sample size n cannot exceed finite population N")
  }
  if (is.null(p_hat) && is.null(successes)) stop("Provide either p_hat or successes")
  if (is.null(p_hat)) {
    if (successes < 0 || successes > n) stop("successes must be in [0, n]")
    p_hat <- successes / n
  }
  if (p_hat < 0 || p_hat > 1) stop("p_hat must be in [0, 1]")

  # ---- [2. CORE MATH] ----
  fpc <- if (is.finite(N)) sqrt((N - n) / (N - 1)) else 1
  se <- sqrt(p_hat * (1 - p_hat) / n) * fpc
  crit <- qnorm(1 - alpha / 2)
  margin <- crit * se
  ci <- c(lower = p_hat - margin, upper = p_hat + margin)

  # ---- [3. OUTPUT] ----
  list(p_hat = p_hat, se = se, crit = crit, margin = margin, ci = ci)
}

#' CI poisson
#'
#' Confidence interval for Poisson parameter lambda (large n).
#'
#' @section Theory & Exam Note:
#' lambda_hat +- z_(alpha/2) * sqrt(lambda_hat / n).
#'
#' @param alpha Significance level in (0, 1) (default 0.05). Ignored if `conf`
#'   is given.
#' @param x Numeric vector of observations (or values if `ni` is provided).
#' @param ni Optional vector of absolute frequencies matching `x`.
#' @param lambda_hat Sample mean of the Poisson counts, if `x` is not given.
#' @param n Sample size (positive integer).
#' @param conf Optional confidence level in (0, 1) (alternative to `alpha = 1 -
#'   conf`).
#' @return List($lambda_hat, $se, $crit, $margin, $ci).
#' @examples
#' pipsa_ci_poisson(conf = 0.95, lambda_hat = 3.2, n = 50)
#' @export
pipsa_ci_poisson <- function(alpha = 0.05, x = NULL, ni = NULL,
                             lambda_hat = NULL, n = NULL, conf = NULL) {
  # ---- [1. GUARDS & INPUTS] ----
  alpha <- .pipsa_alpha(alpha, conf)
  if (!is.null(x)) {
    raw <- .pipsa_raw(x, ni)
    lambda_hat <- mean(raw)
    n <- length(raw)
  }
  if (is.null(lambda_hat) || is.null(n) || n < 1 || lambda_hat < 0) {
    stop("Provide valid x or (lambda_hat >= 0, n >= 1)")
  }

  # ---- [2. CORE MATH] ----
  se <- sqrt(lambda_hat / n)
  crit <- qnorm(1 - alpha / 2)
  margin <- crit * se
  ci <- c(lower = lambda_hat - margin, upper = lambda_hat + margin)

  # ---- [3. OUTPUT] ----
  list(lambda_hat = lambda_hat, se = se, crit = crit, margin = margin, ci = ci)
}

#' CI diff means
#'
#' CI for mu1 - mu2 (known sigmas, large n, pooled t, Welch UMA, or paired).
#'
#' @section Theory & Exam Note:
#' Welch UMA df: f = (v1 + v2)^2 / (v1^2/(n1+1) + v2^2/(n2+1)) - 2 (NOT R's
#' t.test!).
#' If equal_var = NULL on small samples, runs preliminary two-sided F test.
#' Naming: sigma1/sigma2 = pop SD, s1/s2 = sample SD, *_sq = VARIANCE.
#' Dependencies: .pipsa_alpha(), .pipsa_raw(), .pipsa_two_means_se() (the
#' chapter 6 helpers at the top of the file).
#'
#' Do NOT rely on base R's t.test() for the Welch case: it uses (n_i - 1) and
#' does not subtract 2 from the degrees of freedom.
#'
#' @param alpha Significance level in (0, 1) (default 0.05). Ignored if `conf`
#'   is given.
#' @param x1 Numeric vector of raw observations of sample 1.
#' @param x2 Numeric vector of raw observations of sample 2.
#' @param ni1 Optional absolute frequencies matching `x1`.
#' @param ni2 Optional absolute frequencies matching `x2`.
#' @param xbar1 Sample mean of sample 1, if `x1` is not given.
#' @param xbar2 Sample mean of sample 2, if `x2` is not given.
#' @param n1 Size of sample 1.
#' @param n2 Size of sample 2.
#' @param sigma1 Known population standard deviation of population 1.
#' @param sigma2 Known population standard deviation of population 2.
#' @param sigma1_sq Known population variance of population 1 (alternative to
#'   `sigma1`).
#' @param sigma2_sq Known population variance of population 2 (alternative to
#'   `sigma2`).
#' @param s1 Sample quasi-standard deviation of sample 1.
#' @param s2 Sample quasi-standard deviation of sample 2.
#' @param s1_sq Sample quasi-variance of sample 1 (alternative to `s1`).
#' @param s2_sq Sample quasi-variance of sample 2 (alternative to `s2`).
#' @param s_biased Logical; `TRUE` if given sample SDs/variances divide by `n`
#'   instead of `n - 1`.
#' @param equal_var Logical; assume equal population variances? `NULL` (default)
#'   decides with a preliminary two-sided F test when the samples are small.
#' @param paired Logical; if `TRUE`, `x1` and `x2` are paired observations and
#'   the analysis uses the differences `x1 - x2`.
#' @param round_welch_df Logical; round the Welch degrees of freedom to the
#'   nearest integer (default `FALSE`).
#' @param conf Optional confidence level in (0, 1) (alternative to `alpha = 1 -
#'   conf`).
#' @param mean1 Alias of `xbar1`, as in `pipsa_ht()`.
#' @param mean2 Alias of `xbar2`, as in `pipsa_ht()`.
#' @return List($method, $diff, $se, $df, $crit, $margin, $ci, $equal_var,
#'   $f_ratio).
#' @examples
#' before <- c(72, 75, 70, 68, 74, 71, 69, 73)
#' after <- c(70, 72, 69, 66, 71, 70, 68, 70)
#' pipsa_ci_diff_means(alpha = 0.10, x1 = after, x2 = before, equal_var = FALSE)
#' pipsa_ci_diff_means(
#'   conf = 0.95, xbar1 = 100, xbar2 = 103, n1 = 50, n2 = 55,
#'   s1_sq = 98, s2_sq = 118.8, s_biased = TRUE
#' )
#' @export
pipsa_ci_diff_means <- function(alpha = 0.05, x1 = NULL, x2 = NULL,
                                ni1 = NULL, ni2 = NULL,
                                xbar1 = NULL, xbar2 = NULL, n1 = NULL, n2 = NULL,
                                sigma1 = NULL, sigma2 = NULL,
                                sigma1_sq = NULL, sigma2_sq = NULL,
                                s1 = NULL, s2 = NULL, s1_sq = NULL, s2_sq = NULL,
                                s_biased = FALSE, equal_var = NULL, paired = FALSE,
                                round_welch_df = FALSE, conf = NULL,
                                mean1 = NULL, mean2 = NULL) {
  # ===================== [1. GUARDS & INPUTS - DO NOT EDIT] =====================
  alpha <- .pipsa_alpha(alpha, conf)
  if (is.null(xbar1)) xbar1 <- mean1
  if (is.null(xbar2)) xbar2 <- mean2

  if (paired) {
    if (is.null(x1) || is.null(x2) || length(x1) != length(x2)) {
      stop("paired = TRUE requires numeric x1 and x2 of equal length (for summaries use pipsa_ci_mean)")
    }
    if (anyNA(x1) || anyNA(x2) || !all(is.finite(x1)) || !all(is.finite(x2))) {
      stop("x1 and x2 must be finite numeric with no NA")
    }
    if (length(x1) < 2) stop("paired = TRUE needs at least 2 pairs")
  } else {
    if (!is.null(x1)) {
      raw1 <- .pipsa_raw(x1, ni1, "x1")
      xbar1 <- mean(raw1)
      s1 <- sd(raw1)
      n1 <- length(raw1)
    }
    if (!is.null(x2)) {
      raw2 <- .pipsa_raw(x2, ni2, "x2")
      xbar2 <- mean(raw2)
      s2 <- sd(raw2)
      n2 <- length(raw2)
    }
    if (is.null(sigma1) && !is.null(sigma1_sq)) sigma1 <- sqrt(sigma1_sq)
    if (is.null(sigma2) && !is.null(sigma2_sq)) sigma2 <- sqrt(sigma2_sq)
    if (is.null(s1) && !is.null(s1_sq)) s1 <- sqrt(s1_sq)
    if (is.null(s2) && !is.null(s2_sq)) s2 <- sqrt(s2_sq)

    if (is.null(xbar1) || is.null(xbar2) || is.null(n1) || is.null(n2)) {
      stop("Provide both samples (x1, x2) or summaries (xbar1, xbar2, n1, n2)")
    }
    if (xor(is.null(sigma1), is.null(sigma2))) {
      warning("Only one population sigma was provided; ignoring it and using sample SDs")
    }
    if (s_biased) {
      if (is.null(x1) && !is.null(s1)) {
        if (n1 < 2) stop("n1 must be >= 2 when s_biased = TRUE")
        s1 <- s1 * sqrt(n1 / (n1 - 1))
      }
      if (is.null(x2) && !is.null(s2)) {
        if (n2 < 2) stop("n2 must be >= 2 when s_biased = TRUE")
        s2 <- s2 * sqrt(n2 / (n2 - 1))
      }
    }
    if (!is.null(sigma1) && !is.null(sigma2)) {
      if (sigma1 <= 0 || sigma2 <= 0) stop("sigma1 and sigma2 must be > 0")
    } else {
      if (is.null(s1) || is.null(s2)) stop("Provide both s1/s1_sq and s2/s2_sq")
      if (n1 < 2 || n2 < 2) stop("n1 and n2 must be >= 2 when sigmas are unknown")
    }
  }

  # ===================== [2. CORE MATH - EDIT HERE] =============================
  f_ratio <- NA_real_
  df <- NA_real_

  if (paired) {
    # Case 0: Paired differences d = x1 - x2
    d <- x1 - x2
    nd <- length(d)
    diff_m <- mean(d)
    se <- sd(d) / sqrt(nd)
    if (nd > 30) {
      method <- "Paired Normal (n > 30)"
    } else {
      df <- nd - 1
      method <- paste0("Paired t(", df, ")")
    }
    equal_var <- NA
  } else {
    # Cases 1-4: known sigmas, n1 + n2 > 30, pooled t or Welch UMA t
    diff_m <- xbar1 - xbar2
    tm <- .pipsa_two_means_se(n1, n2, s1^2, s2^2, sigma1, sigma2, alpha, equal_var, round_welch_df)
    se <- tm$se
    df <- tm$df
    f_ratio <- tm$f_ratio
    equal_var <- tm$equal_var
    method <- switch(tm$case,
      known = "Normal (known sigmas)",
      large = "Normal (unknown sigmas, n1 + n2 > 30)",
      pooled = paste0("Pooled t(", df, "), sp = ", sprintf("%.4f", tm$sp)),
      welch = paste0("Welch UMA t(f = ", sprintf("%.4f", df), ")")
    )
  }

  crit <- if (is.na(df)) qnorm(1 - alpha / 2) else qt(1 - alpha / 2, df)
  margin <- crit * se
  ci <- c(lower = diff_m - margin, upper = diff_m + margin)

  # ===================== [3. OUTPUT] ============================================
  list(
    method = method, diff = diff_m, se = se, df = df, crit = crit,
    margin = margin, ci = ci, equal_var = equal_var, f_ratio = f_ratio
  )
}

#' CI ratio variances
#'
#' CI for ratio of variances sigma1^2 / sigma2^2.
#'
#' @section Theory & Exam Note:
#' \[(s1^2/s2^2) / F_(1-alpha/2; n1-1, n2-1) , (s1^2/s2^2) / F_(alpha/2; n1-1,
#' n2-1)\].
#'
#' F(m, n) = (Chi-square(m) / m) / (Chi-square(n) / n) is right-skewed and
#' non-negative. Reciprocal table identity: F(m, n) = 1 / F(n, m), so
#' f_(m, n), p = 1 / f_(n, m), 1 - p.
#'
#' @param alpha Significance level in (0, 1) (default 0.05). Ignored if `conf`
#'   is given.
#' @param x1 Numeric vector of raw observations of sample 1 (or give
#'   `s1`/`s1_sq` and `n1`).
#' @param x2 Numeric vector of raw observations of sample 2 (or give
#'   `s2`/`s2_sq` and `n2`).
#' @param s1 Sample quasi-standard deviation of sample 1.
#' @param s2 Sample quasi-standard deviation of sample 2.
#' @param s1_sq Sample quasi-variance of sample 1 (alternative to `s1`).
#' @param s2_sq Sample quasi-variance of sample 2 (alternative to `s2`).
#' @param n1 Size of sample 1.
#' @param n2 Size of sample 2.
#' @param s_biased Logical; `TRUE` if given sample SDs/variances divide by `n`
#'   instead of `n - 1`.
#' @param conf Optional confidence level in (0, 1) (alternative to `alpha = 1 -
#'   conf`).
#' @return List($ratio, $df, $ci).
#' @examples
#' grupoA <- c(5.1, 4.8, 5.6, 5.0, 4.7, 5.3, 5.2)
#' grupoB <- c(4.9, 5.8, 4.2, 5.5, 6.1, 4.4, 5.0)
#' pipsa_ci_ratio_variances(conf = 0.95, x1 = grupoA, x2 = grupoB)
#' @export
pipsa_ci_ratio_variances <- function(alpha = 0.05, x1 = NULL, x2 = NULL,
                                     s1 = NULL, s2 = NULL,
                                     s1_sq = NULL, s2_sq = NULL,
                                     n1 = NULL, n2 = NULL,
                                     s_biased = FALSE, conf = NULL) {
  # ---- [1. GUARDS & INPUTS] ----
  alpha <- .pipsa_alpha(alpha, conf)
  if (!is.null(x1)) {
    x1 <- .pipsa_raw(x1, name = "x1")
    s1_sq <- var(x1)
    n1 <- length(x1)
  }
  if (!is.null(x2)) {
    x2 <- .pipsa_raw(x2, name = "x2")
    s2_sq <- var(x2)
    n2 <- length(x2)
  }
  if (is.null(s1_sq) && !is.null(s1)) s1_sq <- s1^2
  if (is.null(s2_sq) && !is.null(s2)) s2_sq <- s2^2
  if (is.null(n1) || is.null(n2) || n1 < 2 || n2 < 2) stop("n1 and n2 must be >= 2")
  if (is.null(s1_sq) || is.null(s2_sq) || s1_sq <= 0 || s2_sq <= 0) {
    stop("Both sample variances must be > 0")
  }
  if (s_biased) {
    if (is.null(x1)) s1_sq <- s1_sq * n1 / (n1 - 1)
    if (is.null(x2)) s2_sq <- s2_sq * n2 / (n2 - 1)
  }

  # ---- [2. CORE MATH] ----
  ratio <- s1_sq / s2_sq
  ci <- c(
    lower = ratio / qf(1 - alpha / 2, n1 - 1, n2 - 1),
    upper = ratio / qf(alpha / 2, n1 - 1, n2 - 1)
  )

  # ---- [3. OUTPUT] ----
  list(ratio = ratio, df = c(n1 - 1, n2 - 1), ci = ci)
}

#' CI diff proportions
#'
#' CI for difference of two proportions p1 - p2.
#'
#' @section Theory & Exam Note:
#' (p1_hat - p2_hat) +- z_(alpha/2) * sqrt(p1_hat * (1 - p1_hat) / n1 +
#' p2_hat * (1 - p2_hat) / n2). If 0 falls outside the interval, the two
#' proportions differ at significance level alpha.
#'
#' @param alpha Significance level in (0, 1) (default 0.05). Ignored if `conf`
#'   is given.
#' @param n1 Size of sample 1.
#' @param n2 Size of sample 2.
#' @param p1 Sample proportion of sample 1, if `succ1` is not given.
#' @param p2 Sample proportion of sample 2, if `succ2` is not given.
#' @param succ1 Number of successes in sample 1 (alternative to `p1`).
#' @param succ2 Number of successes in sample 2 (alternative to `p2`).
#' @param conf Optional confidence level in (0, 1) (alternative to `alpha = 1 -
#'   conf`).
#' @return List($diff, $se, $crit, $margin, $ci).
#' @examples
#' pipsa_ci_diff_proportions(
#'   alpha = 0.03, n1 = 250, n2 = 260, succ1 = 40, succ2 = 58
#' )
#' @export
pipsa_ci_diff_proportions <- function(alpha = 0.05, n1, n2,
                                      p1 = NULL, p2 = NULL,
                                      succ1 = NULL, succ2 = NULL, conf = NULL) {
  # ---- [1. GUARDS & INPUTS] ----
  alpha <- .pipsa_alpha(alpha, conf)
  if (missing(n1) || missing(n2) || n1 < 1 || n2 < 1) stop("n1 and n2 must be >= 1")
  if (is.null(p1) && is.null(succ1)) stop("Provide p1 or succ1")
  if (is.null(p2) && is.null(succ2)) stop("Provide p2 or succ2")
  if (is.null(p1)) {
    if (succ1 < 0 || succ1 > n1) stop("succ1 must be in [0, n1]")
    p1 <- succ1 / n1
  }
  if (is.null(p2)) {
    if (succ2 < 0 || succ2 > n2) stop("succ2 must be in [0, n2]")
    p2 <- succ2 / n2
  }
  if (p1 < 0 || p1 > 1 || p2 < 0 || p2 > 1) stop("p1 and p2 must be in [0, 1]")

  # ---- [2. CORE MATH] ----
  diff_p <- p1 - p2
  se <- sqrt(p1 * (1 - p1) / n1 + p2 * (1 - p2) / n2)
  crit <- qnorm(1 - alpha / 2)
  margin <- crit * se
  ci <- c(lower = diff_p - margin, upper = diff_p + margin)

  # ---- [3. OUTPUT] ----
  list(diff = diff_p, se = se, crit = crit, margin = margin, ci = ci)
}


### CHAPTER 6C: HYPOTHESIS TESTING (PARAMETRIC & CHI-SQUARE)

#' Hypothesis test
#'
#' ANY parametric hypothesis test in Annex B (+ CI + min alpha!).
#'
#' @section Theory & Exam Note:
#' type: "mean", "variance", "proportion", "poisson",
#' "diff_means", "ratio_var", "diff_prop".
#' alt : "!=" ("two.sided"), "<" ("less"), ">" ("greater").
#' Naming: sigma* = pop SD, s* = sample SD, *_sq = VARIANCE.
#' 1-sample aliases supported: x, ni, xbar, n, s, s_sq, sigma, sigma_sq,
#' p_hat, successes, alternative, conf.
#' Prints exact AND Moodle 4-decimal truncated values (never rounded).
#' Dependencies: .pipsa_alpha(), .pipsa_raw(), .pipsa_tr(), .pipsa_mean_se(),
#' .pipsa_two_means_se(), .pipsa_pivot() (the chapter 6 helpers at the top of
#' the file).
#'
#' - Decision rule: reject H0 (accept Ha) iff the statistic falls in the
#' rejection region iff p-value <= alpha. The p-value is the minimum
#' significance level at which H0 can be rejected.
#' - Duality with confidence intervals: a two-sided test at level alpha rejects
#' H0 iff the null value falls OUTSIDE the (1 - alpha) interval (reference
#' value 0 for mu1 - mu2 or p1 - p2, and 1 for sigma1^2 / sigma2^2).
#' - The UMA proportion Z-test uses sqrt(p_hat * (1 - p_hat) / n) in the
#' denominator (matching the confidence interval); for small samples
#' (n <= 30) use the exact Binomial X ~ B(n, p0) with exact_binomial = TRUE.
#' - Paired data (before/after on the same individuals): reduce to a one-sample
#' test on the differences d_i = x1_i - x2_i.
#'
#' @param type Test to run: `"mean"`, `"variance"`, `"proportion"`, `"poisson"`,
#'   `"diff_means"`, `"ratio_var"` or `"diff_prop"`.
#' @param alpha Significance level in (0, 1) (default `0.05`).
#' @param alt Alternative hypothesis: `"!="` (two-sided, default), `"<"` or
#'   `">"`. Also accepts `"two.sided"`, `"less"` and `"greater"`.
#' @param null_value Value of the parameter under H0 (e.g. mu0, sigma0^2, p0; 0
#'   for differences and 1 for a ratio of variances).
#' @param x Numeric vector of observations (or values if `ni` is provided).
#' @param ni Optional vector of absolute frequencies matching `x`.
#' @param xbar Sample mean, if `x` is not given.
#' @param n Sample size (positive integer).
#' @param s Sample quasi-standard deviation (divides by n - 1; see `s_biased`).
#' @param s_sq Sample quasi-variance (alternative to `s`).
#' @param sigma Known population standard deviation (use `sigma_sq` for the
#'   variance).
#' @param sigma_sq Known population variance (alternative to `sigma`).
#' @param p_hat Sample proportion, if `successes` is not given.
#' @param successes Number of successes in the sample (alternative to `p_hat`).
#' @param alternative Alias of `alt` (same values, as in base R's tests).
#' @param conf Optional confidence level in (0, 1) (alternative to `alpha = 1 -
#'   conf`).
#' @param x1 Numeric vector of raw observations of sample 1.
#' @param x2 Numeric vector of raw observations of sample 2.
#' @param ni1 Optional absolute frequencies matching `x1`.
#' @param ni2 Optional absolute frequencies matching `x2`.
#' @param mean1 Sample mean of sample 1 (alias of `xbar1`).
#' @param mean2 Sample mean of sample 2 (alias of `xbar2`).
#' @param n1 Size of sample 1.
#' @param n2 Size of sample 2.
#' @param sigma1 Known population standard deviation of population 1.
#' @param sigma2 Known population standard deviation of population 2.
#' @param sigma1_sq Known population variance of population 1 (alternative to
#'   `sigma1`).
#' @param sigma2_sq Known population variance of population 2 (alternative to
#'   `sigma2`).
#' @param s1 Sample quasi-standard deviation of sample 1.
#' @param s2 Sample quasi-standard deviation of sample 2.
#' @param s1_sq Sample quasi-variance of sample 1 (alternative to `s1`).
#' @param s2_sq Sample quasi-variance of sample 2 (alternative to `s2`).
#' @param p1 Sample proportion of sample 1, if `succ1` is not given.
#' @param p2 Sample proportion of sample 2, if `succ2` is not given.
#' @param succ1 Number of successes in sample 1 (alternative to `p1`).
#' @param succ2 Number of successes in sample 2 (alternative to `p2`).
#' @param s_biased Logical; `TRUE` if given sample SDs/variances divide by `n`
#'   instead of `n - 1`.
#' @param equal_var Logical; assume equal population variances? `NULL` (default)
#'   decides with a preliminary two-sided F test when the samples are small.
#' @param paired Logical; if `TRUE`, `x1` and `x2` are paired observations and
#'   the analysis uses the differences `x1 - x2`.
#' @param exact_binomial Logical; for `type = "proportion"`, use the exact
#'   Binomial B(n, p0) test instead of the Normal approximation (recommended for
#'   n <= 30).
#' @param N Population size (for finite population correction, default `Inf`).
#'   Used by `type = "mean"` and by the z test of `type = "proportion"`;
#'   any other test warns and ignores it.
#' @param round_welch_df Logical; round the Welch degrees of freedom to the
#'   nearest integer (default `FALSE`).
#' @param xbar1 Sample mean of sample 1, as in `pipsa_ci_diff_means()`.
#' @param xbar2 Sample mean of sample 2, as in `pipsa_ci_diff_means()`.
#' @return List($test, $statistic, $df, $critical, $p_value, $min_alpha,
#'   $reject, $decision, $ci, $one_sided_bound, $equal_var, $f_ratio).
#' @examples
#' datos <- c(2.3, 1.9, 2.4, 2.6, 2.1, 2.2, 2.5, 1.8)
#' pipsa_ht("mean", alpha = 0.05, alt = "!=", null_value = 2, x = datos)
#' pipsa_ht("proportion",
#'   alpha = 0.05, alt = ">", null_value = 0.5,
#'   n = 20, successes = 15, exact_binomial = TRUE
#' )
#' pipsa_ht("diff_prop",
#'   alpha = 0.03, alt = "!=",
#'   n1 = 250, n2 = 260, succ1 = 40, succ2 = 58
#' )
#' @section All-in-one:
#' Besides the test, gives the confidence interval of [pipsa_ci_mean()],
#' [pipsa_ci_variance()], [pipsa_ci_proportion()], [pipsa_ci_poisson()],
#' [pipsa_ci_diff_means()], [pipsa_ci_ratio_variances()] or
#' [pipsa_ci_diff_proportions()] (`$ci`), depending on `type`.
#' @export
pipsa_ht <- function(type, alpha = 0.05, alt = "!=", null_value = NULL,
                     # 1-sample aliases (avoid partial-matching errors)
                     x = NULL, ni = NULL, xbar = NULL, n = NULL,
                     s = NULL, s_sq = NULL, sigma = NULL, sigma_sq = NULL,
                     p_hat = NULL, successes = NULL,
                     alternative = NULL, conf = NULL,
                     # 2-sample explicit inputs
                     x1 = NULL, x2 = NULL, ni1 = NULL, ni2 = NULL,
                     mean1 = NULL, mean2 = NULL, n1 = NULL, n2 = NULL,
                     sigma1 = NULL, sigma2 = NULL, sigma1_sq = NULL, sigma2_sq = NULL,
                     s1 = NULL, s2 = NULL, s1_sq = NULL, s2_sq = NULL,
                     p1 = NULL, p2 = NULL, succ1 = NULL, succ2 = NULL,
                     # Options
                     s_biased = FALSE, equal_var = NULL, paired = FALSE,
                     exact_binomial = FALSE, N = Inf, round_welch_df = FALSE,
                     xbar1 = NULL, xbar2 = NULL) {
  op <- options(digits = 15) # show exact values in full; restored on exit
  on.exit(options(op), add = TRUE)
  # ===================== [1. GUARDS & INPUTS - DO NOT EDIT] =====================
  type <- match.arg(type, c(
    "mean", "variance", "proportion", "poisson",
    "diff_means", "ratio_var", "diff_prop"
  ))
  alpha <- .pipsa_alpha(alpha, conf)
  if (!is.null(alternative)) alt <- alternative
  alt <- switch(alt,
    "!=" = "two.sided",
    "two.sided" = "two.sided",
    "<" = "less",
    "less" = "less",
    ">" = "greater",
    "greater" = "greater",
    stop("alt must be '!=', '<', '>', 'two.sided', 'less' or 'greater'")
  )

  # Map 1-sample aliases to *_1
  if (is.null(mean1)) mean1 <- xbar1
  if (is.null(mean2)) mean2 <- xbar2
  if (is.null(x1) && !is.null(x)) x1 <- x
  if (is.null(ni1) && !is.null(ni)) ni1 <- ni
  if (is.null(mean1) && !is.null(xbar)) mean1 <- xbar
  if (is.null(n1) && !is.null(n)) n1 <- n
  if (is.null(s1) && !is.null(s)) s1 <- s
  if (is.null(s1_sq) && !is.null(s_sq)) s1_sq <- s_sq
  if (is.null(sigma1) && !is.null(sigma)) sigma1 <- sigma
  if (is.null(sigma1_sq) && !is.null(sigma_sq)) sigma1_sq <- sigma_sq
  if (is.null(p1) && !is.null(p_hat)) p1 <- p_hat
  if (is.null(succ1) && !is.null(successes)) succ1 <- successes

  # Sync SD <-> Variance
  if (is.null(sigma1) && !is.null(sigma1_sq)) sigma1 <- sqrt(sigma1_sq)
  if (is.null(sigma2) && !is.null(sigma2_sq)) sigma2 <- sqrt(sigma2_sq)
  if (is.null(s1) && !is.null(s1_sq)) s1 <- sqrt(s1_sq)
  if (is.null(s2) && !is.null(s2_sq)) s2 <- sqrt(s2_sq)
  if (is.null(s1_sq) && !is.null(s1)) s1_sq <- s1^2
  if (is.null(s2_sq) && !is.null(s2)) s2_sq <- s2^2

  # Paired reduction: d = x1 - x2
  paired_tag <- ""
  if (paired) {
    if (is.null(x1) || is.null(x2) || length(x1) != length(x2)) {
      stop("paired = TRUE requires numeric x1 and x2 of equal length (for summaries use type = 'mean')")
    }
    if (anyNA(x1) || anyNA(x2) || !all(is.finite(x1)) || !all(is.finite(x2))) {
      stop("x1 and x2 must be finite numeric with no NA")
    }
    x1 <- x1 - x2
    x2 <- NULL
    type <- "mean"
    if (is.null(null_value)) null_value <- 0
    paired_tag <- " [paired d = x1 - x2]"
  }

  # Raw data (or frequency tables) -> summary stats
  x1 <- .pipsa_raw(x1, ni1, "x1")
  x2 <- .pipsa_raw(x2, ni2, "x2")
  if (!is.null(x1)) {
    n1 <- length(x1)
    if (type %in% c("proportion", "diff_prop")) {
      if (!all(x1 %in% c(0, 1))) stop("Raw x1 for proportion test must contain only 0 and 1")
      succ1 <- sum(x1)
      p1 <- mean(x1)
    } else {
      mean1 <- mean(x1)
      s1 <- sd(x1)
      s1_sq <- var(x1)
    }
  }
  if (!is.null(x2)) {
    n2 <- length(x2)
    if (type == "diff_prop") {
      if (!all(x2 %in% c(0, 1))) stop("Raw x2 for proportion test must contain only 0 and 1")
      succ2 <- sum(x2)
      p2 <- mean(x2)
    } else {
      mean2 <- mean(x2)
      s2 <- sd(x2)
      s2_sq <- var(x2)
    }
  }

  # Successes -> proportions & biased variance adjustment
  if (is.null(p1) && !is.null(succ1)) {
    if (is.null(n1) || succ1 < 0 || succ1 > n1) stop("succ1 must be in [0, n1]")
    p1 <- succ1 / n1
  }
  if (is.null(p2) && !is.null(succ2)) {
    if (is.null(n2) || succ2 < 0 || succ2 > n2) stop("succ2 must be in [0, n2]")
    p2 <- succ2 / n2
  }
  if (s_biased) {
    if (is.null(x1) && !is.null(s1)) {
      if (is.null(n1) || n1 < 2) stop("n1 must be >= 2 when s_biased = TRUE")
      s1 <- s1 * sqrt(n1 / (n1 - 1))
      s1_sq <- s1^2
    }
    if (is.null(x2) && !is.null(s2)) {
      if (is.null(n2) || n2 < 2) stop("n2 must be >= 2 when s_biased = TRUE")
      s2 <- s2 * sqrt(n2 / (n2 - 1))
      s2_sq <- s2^2
    }
  }

  # Global & per-type parameter guards
  if (is.null(null_value)) {
    null_value <- switch(type,
      ratio_var = 1,
      diff_means = 0,
      diff_prop = 0,
      stop("pipsa_ht: missing null_value (H0 value) for type = '", type, "'")
    )
  }
  if (!is.numeric(null_value) || length(null_value) != 1 || !is.finite(null_value)) {
    stop("null_value must be a single finite number")
  }
  if (is.null(n1) || n1 < 1) stop("n1 (or x / x1) must be provided with n1 >= 1")
  if (is.finite(N) && n1 > N) stop("n1 cannot exceed finite population N")
  if (is.finite(N) && !(type %in% c("mean", "proportion"))) {
    warning("N is only used for type = 'mean' or 'proportion'; ignored here")
  }
  if (is.finite(N) && type == "proportion" && exact_binomial) {
    warning(
      "exact_binomial = TRUE uses B(n, p0), with no finite population ",
      "correction; N is ignored"
    )
  }

  if (type == "mean") {
    if (is.null(mean1)) stop("Provide mean1 (xbar) or raw x")
    if (!is.null(sigma1)) {
      if (sigma1 <= 0) stop("sigma1 must be > 0")
    } else if (is.null(s1) || s1 <= 0 || n1 < 2) stop("Need positive s1/s1_sq and n1 >= 2")
  } else if (type == "variance") {
    if (null_value <= 0) stop("null_value (sigma0^2) must be > 0")
    if (n1 < 2 || is.null(s1_sq) || s1_sq < 0) stop("Variance test needs n1 >= 2 and s1_sq >= 0")
  } else if (type == "proportion") {
    if (is.null(p1) || p1 < 0 || p1 > 1) stop("Provide p1 (or successes) in [0, 1]")
    if (null_value <= 0 || null_value >= 1) stop("null_value (p0) must be in (0, 1)")
  } else if (type == "poisson") {
    if (is.null(mean1) || mean1 < 0 || null_value <= 0) stop("Need mean1 >= 0 and null_value > 0")
  } else if (type == "diff_means") {
    if (is.null(n2) || n2 < 1 || is.null(mean1) || is.null(mean2)) stop("Need both samples")
    if (xor(is.null(sigma1), is.null(sigma2))) warning("Only one sigma provided; using sample SDs")
    if (!is.null(sigma1) && !is.null(sigma2)) {
      if (sigma1 <= 0 || sigma2 <= 0) stop("sigma1 and sigma2 must be > 0")
    } else if (is.null(s1_sq) || is.null(s2_sq) || n1 < 2 || n2 < 2) {
      stop("Need both sample variances and n1, n2 >= 2")
    }
  } else if (type == "ratio_var") {
    if (null_value <= 0) stop("null_value must be > 0 for ratio_var")
    if (is.null(n2) || n1 < 2 || n2 < 2 || is.null(s1_sq) || is.null(s2_sq) ||
      s1_sq <= 0 || s2_sq <= 0) {
      stop("ratio_var needs n1, n2 >= 2 and positive variances")
    }
  } else if (type == "diff_prop") {
    if (is.null(n2) || n2 < 1 || is.null(p1) || is.null(p2)) stop("Need n1, n2, p1, p2")
    if (p1 < 0 || p1 > 1 || p2 < 0 || p2 > 1) stop("p1 and p2 must be in [0, 1]")
    if (p1 * (1 - p1) / n1 + p2 * (1 - p2) / n2 <= 0) stop("Standard error is 0")
  }

  # ===================== [2. CORE MATH - EDIT HERE] =============================
  # Critical value(s), p-value and rejection region for a statistic whose
  # distribution has quantile function qf_fn and cdf pf_fn
  decide <- function(stat, qf_fn, pf_fn, symmetric = TRUE) {
    if (alt == "two.sided" && symmetric) {
      c_val <- qf_fn(1 - alpha / 2)
      pval <- 2 * (1 - pf_fn(abs(stat)))
      rej <- abs(stat) >= c_val
      reg <- paste0("|stat| >= ", sprintf("%.4f", .pipsa_tr(c_val)))
    } else if (alt == "two.sided" && !symmetric) {
      c_lo <- qf_fn(alpha / 2)
      c_hi <- qf_fn(1 - alpha / 2)
      pval <- min(1, 2 * min(pf_fn(stat), 1 - pf_fn(stat)))
      rej <- stat <= c_lo || stat >= c_hi
      reg <- paste0(
        "stat <= ", sprintf("%.4f", .pipsa_tr(c_lo)),
        " or stat >= ", sprintf("%.4f", .pipsa_tr(c_hi))
      )
      c_val <- c(c_lo, c_hi)
    } else if (alt == "less") {
      c_val <- qf_fn(alpha)
      pval <- pf_fn(stat)
      rej <- stat <= c_val
      reg <- paste0("stat <= ", sprintf("%.4f", .pipsa_tr(c_val)))
    } else {
      c_val <- qf_fn(1 - alpha)
      pval <- 1 - pf_fn(stat)
      rej <- stat >= c_val
      reg <- paste0("stat >= ", sprintf("%.4f", .pipsa_tr(c_val)))
    }
    list(crit = c_val, pval = pval, reject = rej, region = reg)
  }

  # Two-sided and one-sided CI for est +- q * se (z or t pivots)
  sym_ci <- function(est, se, qf_fn) {
    two <- c(lower = est - qf_fn(1 - alpha / 2) * se, upper = est + qf_fn(1 - alpha / 2) * se)
    one <- if (alt == "less") {
      c(lower = -Inf, upper = est + qf_fn(1 - alpha) * se)
    } else if (alt == "greater") {
      c(lower = est - qf_fn(1 - alpha) * se, upper = Inf)
    } else {
      two
    }
    list(two = two, one = one)
  }

  # Two-sided and one-sided CI for num / q (chi-square and F pivots)
  skew_ci <- function(num, qf_fn) {
    two <- c(lower = num / qf_fn(1 - alpha / 2), upper = num / qf_fn(alpha / 2))
    one <- if (alt == "less") {
      c(lower = 0, upper = num / qf_fn(alpha))
    } else if (alt == "greater") {
      c(lower = num / qf_fn(1 - alpha), upper = Inf)
    } else {
      two
    }
    list(two = two, one = one)
  }

  df <- NA_real_
  f_ratio <- NA_real_

  if (type == "mean") {
    m <- .pipsa_mean_se(n1, sigma1, s1, N)
    se <- m$se
    df <- m$df
    piv <- .pipsa_pivot(df)
    stat <- (mean1 - null_value) / se
    ev <- decide(stat, piv$q, piv$p, symmetric = TRUE)
    ci_obj <- sym_ci(mean1, se, piv$q)
    name <- if (!is.null(sigma1)) {
      "Mean (z, known sigma)"
    } else if (is.na(df)) {
      "Mean (z, unknown sigma, n > 30)"
    } else {
      paste0("Mean (t, df = ", df, ")")
    }
  } else if (type == "variance") {
    df <- n1 - 1
    stat <- df * s1_sq / null_value
    qf_c <- function(q) qchisq(q, df)
    pf_c <- function(v) pchisq(v, df)
    ev <- decide(stat, qf_c, pf_c, symmetric = FALSE)
    ci_obj <- skew_ci(df * s1_sq, qf_c)
    name <- paste0("Variance (chi-square, df = ", df, ")")
  } else if (type == "proportion") {
    fpc <- if (is.finite(N)) sqrt((N - n1) / (N - 1)) else 1
    ci_obj <- sym_ci(p1, sqrt(p1 * (1 - p1) / n1) * fpc, qnorm)
    if (exact_binomial) {
      k_obs <- if (!is.null(succ1)) succ1 else round(p1 * n1)
      stat <- k_obs
      if (alt == "less") {
        pval <- pbinom(k_obs, n1, null_value)
        c_lo <- qbinom(alpha, n1, null_value)
        if (pbinom(c_lo, n1, null_value) > alpha) c_lo <- c_lo - 1
        crit <- c_lo
        reg <- paste0("X <= ", c_lo)
      } else if (alt == "greater") {
        pval <- 1 - pbinom(k_obs - 1, n1, null_value)
        c_hi <- qbinom(1 - alpha, n1, null_value) + 1
        crit <- c_hi
        reg <- paste0("X >= ", c_hi)
      } else {
        pval <- min(1, 2 * min(pbinom(k_obs, n1, null_value), 1 - pbinom(k_obs - 1, n1, null_value)))
        c_lo <- qbinom(alpha / 2, n1, null_value)
        if (pbinom(c_lo, n1, null_value) > alpha / 2) c_lo <- c_lo - 1
        c_hi <- qbinom(1 - alpha / 2, n1, null_value) + 1
        crit <- c(c_lo, c_hi)
        reg <- paste0("X <= ", c_lo, " or X >= ", c_hi)
      }
      ev <- list(crit = crit, pval = pval, reject = pval <= alpha, region = reg)
      name <- paste0("Exact Binomial B(", n1, ", ", null_value, ")")
    } else {
      se <- sqrt(p1 * (1 - p1) / n1) * fpc
      if (se == 0) se <- sqrt(null_value * (1 - null_value) / n1) * fpc
      stat <- (p1 - null_value) / se
      ev <- decide(stat, qnorm, pnorm, symmetric = TRUE)
      name <- "Proportion (z, UMA denominator)"
    }
  } else if (type == "poisson") {
    se <- sqrt(mean1 / n1)
    if (se == 0) se <- sqrt(null_value / n1)
    stat <- (mean1 - null_value) / se
    ev <- decide(stat, qnorm, pnorm, symmetric = TRUE)
    ci_obj <- sym_ci(mean1, sqrt(mean1 / n1), qnorm)
    name <- "Poisson parameter lambda (z)"
  } else if (type == "diff_means") {
    est <- mean1 - mean2
    tm <- .pipsa_two_means_se(n1, n2, s1_sq, s2_sq, sigma1, sigma2, alpha, equal_var, round_welch_df)
    se <- tm$se
    df <- tm$df
    f_ratio <- tm$f_ratio
    equal_var <- tm$equal_var
    piv <- .pipsa_pivot(df)
    stat <- (est - null_value) / se
    ev <- decide(stat, piv$q, piv$p, symmetric = TRUE)
    ci_obj <- sym_ci(est, se, piv$q)
    name <- switch(tm$case,
      known = "Diff of means (z, known sigmas)",
      large = "Diff of means (z, n1 + n2 > 30)",
      pooled = paste0("Diff of means (pooled t, df = ", df, ", sp = ", sprintf("%.4f", .pipsa_tr(tm$sp)), ")"),
      welch = paste0("Diff of means (Welch UMA t, f = ", sprintf("%.4f", .pipsa_tr(df)), ")")
    )
  } else if (type == "ratio_var") {
    f_ratio <- s1_sq / s2_sq
    stat <- f_ratio / null_value
    df <- c(n1 - 1, n2 - 1)
    qf_f <- function(q) qf(q, df[1], df[2])
    pf_f <- function(v) pf(v, df[1], df[2])
    ev <- decide(stat, qf_f, pf_f, symmetric = FALSE)
    ci_obj <- skew_ci(f_ratio, qf_f)
    name <- paste0("Ratio of variances (F, df = ", df[1], ", ", df[2], ")")
  } else if (type == "diff_prop") {
    se <- sqrt(p1 * (1 - p1) / n1 + p2 * (1 - p2) / n2)
    stat <- (p1 - p2 - null_value) / se
    ev <- decide(stat, qnorm, pnorm, symmetric = TRUE)
    ci_obj <- sym_ci(p1 - p2, se, qnorm)
    name <- "Diff of proportions (z, UMA unpooled SE)"
  }

  # ===================== [3. OUTPUT & MOODLE PRINT] =============================
  if (length(stat) != 1 || is.na(stat) || !is.finite(stat)) {
    stop("pipsa_ht: statistic is NA/NaN/Inf; check inputs (s, n, p, se)")
  }
  name <- paste0(name, paired_tag)
  decision <- if (ev$reject) "REJECT H0 (accept Ha)" else "ACCEPT H0 (no evidence for Ha)"

  cat("Test:", name, "| alpha =", alpha, "| alt =", alt, "| H0 value =", null_value, "\n")
  cat("Exact  : stat =", stat, "| p-value (min alpha) =", ev$pval, "\n")
  cat(
    "Moodle : stat =", sprintf("%.4f", .pipsa_tr(stat)),
    "| crit =", paste(sprintf("%.4f", .pipsa_tr(ev$crit)), collapse = ", "),
    "| p =", sprintf("%.4f", .pipsa_tr(ev$pval)), "\n"
  )
  cat("Region :", ev$region, "| Decision:", decision, "\n")
  cat("CI (", 100 * (1 - alpha), "%): [",
    sprintf("%.4f", .pipsa_tr(ci_obj$two[1])), ", ",
    sprintf("%.4f", .pipsa_tr(ci_obj$two[2])), "] (Moodle trunc4)\n",
    sep = ""
  )

  invisible(list(
    test = name, statistic = stat, df = df, critical = ev$crit,
    p_value = ev$pval, min_alpha = ev$pval, reject = ev$reject, decision = decision,
    ci = ci_obj$two, one_sided_bound = ci_obj$one,
    equal_var = equal_var, f_ratio = f_ratio
  ))
}

#' Chi-square independence
#'
#' Chi-square test of Independence or Homogeneity on contingency table.
#'
#' @section Theory & Exam Note:
#' ALWAYS uses correct = FALSE (no Yates correction on 2x2 tables).
#' Expects integer COUNTS, not proportions. Warns if any e_ij < 5.
#'
#' Expected counts e_ij = o_i. * o_.j / n, df = (k - 1) * (m - 1) for a k x m
#' table; check that every e_ij > 5. When calling chisq.test() yourself, ALWAYS
#' pass correct = FALSE.
#'
#' @param tab Matrix/table >= 2x2 of observed counts.
#' @param alpha Significance level in (0, 1) (default 0.05). Ignored if `conf`
#'   is given.
#' @param conf Optional confidence level in (0, 1) (alternative to `alpha = 1 -
#'   conf`).
#' @return List($statistic, $df, $critical, $p_value, $reject, $expected).
#' @examples
#' tab <- matrix(c(50, 72, 62, 50), nrow = 2, byrow = TRUE)
#' pipsa_chisq_independence(tab, alpha = 0.05)
#' @section All-in-one:
#' Gives in one call the results of [pipsa_chi_square()] (`$statistic`) and
#' [pipsa_expected_frequencies()] (`$expected`).
#' @export
pipsa_chisq_independence <- function(tab, alpha = 0.05, conf = NULL) {
  op <- options(digits = 15) # show exact values in full; restored on exit
  on.exit(options(op), add = TRUE)
  # ---- [1. GUARDS & INPUTS] ----
  alpha <- .pipsa_alpha(alpha, conf)
  o <- as.matrix(tab)
  if (!is.numeric(o) || anyNA(o) || any(o < 0)) stop("tab must contain non-negative finite numbers")
  if (min(dim(o)) < 2) stop("tab must have at least 2 rows and 2 columns")
  if (any(rowSums(o) == 0) || any(colSums(o) == 0)) stop("tab has a row or column with total 0")
  if (any(o != round(o))) warning("Non-integer values in tab: make sure you passed counts, not proportions")

  # ---- [2. CORE MATH - EDIT HERE] ----
  cs <- suppressWarnings(chisq.test(o, correct = FALSE))
  e <- cs$expected
  stat <- unname(cs$statistic)
  df <- unname(cs$parameter)
  crit <- qchisq(1 - alpha, df)
  pval <- cs$p.value
  rej <- stat >= crit

  # ---- [3. OUTPUT & MOODLE PRINT] ----
  if (any(e < 5)) warning("Some expected frequencies e_ij < 5")
  cat("Chi-square Independence/Homogeneity (df =", df, ", alpha =", alpha, ")\n")
  .pipsa_print_chisq(stat, crit, pval)
  cat("Decision:", if (rej) {
    "REJECT H0 (dependent / not homogeneous)"
  } else {
    "ACCEPT H0 (independent / homogeneous)"
  }, "\n")

  invisible(list(
    statistic = stat, df = df, critical = crit, p_value = pval,
    reject = rej, expected = e
  ))
}

#' Chi-square goodness-of-fit
#'
#' Chi-square Goodness-of-Fit test (Uniform, Poisson, Binomial, Normal, or
#' custom expected / probs).
#'
#' @section Theory & Exam Note:
#' - Auto-merges adjacent classes while any e_i < 5 (default: smaller neighbor).
#' - Automatically counts estimated parameters m and uses df = k - m - 1.
#' - For Poisson/Binomial with values, first class absorbs P(X <= `values[1]`)
#' and last class absorbs P(X >= `values[k]`).
#'
#' - Algebraic shortcut (since sum(o_i) = sum(e_i) = n):
#' chi2 = sum((o_i - e_i)^2 / e_i) = sum(o_i^2 / e_i) - n.
#' - Expected counts e_i = n * p_i. Degrees of freedom df = k - m - 1, where k
#' is the number of classes AFTER merging and m the number of parameters
#' estimated from the sample (Poisson/Binomial: m = 1; Normal estimating the
#' mean and quasi-sd S: m = 2).
#' - Base R's chisq.test() does NOT subtract m from df.
#'
#' @param observed Observed absolute frequencies o_i of each class.
#' @param alpha Significance level in (0, 1) (default 0.05). Ignored if `conf`
#'   is given.
#' @param expected Optional expected frequencies e_i (alternative to `probs` or
#'   `dist`).
#' @param probs Optional class probabilities p_i under H0 (alternative to
#'   `expected` or `dist`).
#' @param dist Optional distribution under H0: `"uniform"`, `"poisson"`,
#'   `"binomial"`, `"normal"` or `"exponential"`.
#' @param values Class values for `dist = "poisson"` or `"binomial"`:
#'   consecutive non-negative integers, e.g. `0:6`.
#' @param breaks Class limits (k + 1 values) for `dist = "normal"` or
#'   `"exponential"`, or for `"uniform"` with unequal classes. The first and
#'   last classes take the tails.
#' @param binomial_size Number of trials of the Binomial under H0 (default
#'   `max(values)`).
#' @param params Optional named vector or list of known parameters (`lambda`,
#'   `p`, `mean` and `sd`, or `rate` for the exponential; `mu` and `sigma`
#'   also work, and `lambda` as the exponential's rate); parameters not given
#'   are estimated from the sample (the exponential's rate as 1 / the mean of
#'   the class midpoints) and counted in `m`. Unnamed or unknown names are an
#'   error.
#' @param m Total number of parameters estimated from the sample: the m of
#'   df = k - m - 1, counting those you estimated yourself and passed in
#'   `params` (e.g. `params = c(lambda = xbar)` with `m = 1`). Default 0: only
#'   the ones estimated here count. A smaller m than those is ignored with a
#'   warning.
#' @param merge_rule How to merge classes with e_i < 5: with the `"smaller"`
#'   neighbour (default) or always to the `"right"`.
#' @param conf Optional confidence level in (0, 1) (alternative to `alpha = 1 -
#'   conf`).
#' @return List($statistic, $df, $m_estimated, $critical, $p_value, $reject,
#'   $table).
#' @examples
#' pipsa_chisq_gof(c(200, 220, 150, 68, 25, 10, 4),
#'   dist = "poisson", values = 0:6
#' )
#' pipsa_chisq_gof(c(2, 30, 80, 145, 250, 245, 140, 75, 28, 5),
#'   dist = "normal", breaks = seq(0, 100, 10)
#' )
#' @export
pipsa_chisq_gof <- function(observed, alpha = 0.05, expected = NULL, probs = NULL,
                            dist = NULL, values = NULL, breaks = NULL,
                            binomial_size = NULL, params = NULL, m = 0,
                            merge_rule = c("smaller", "right"), conf = NULL) {
  op <- options(digits = 15) # show exact values in full; restored on exit
  on.exit(options(op), add = TRUE)
  # ===================== [1. GUARDS & INPUTS - DO NOT EDIT] =====================
  merge_rule <- match.arg(merge_rule)
  alpha <- .pipsa_alpha(alpha, conf)
  o <- as.numeric(observed)
  if (length(o) < 2 || anyNA(o) || any(o < 0) || sum(o) <= 0) {
    stop("observed must have at least 2 non-negative finite frequencies")
  }
  n <- sum(o)
  k <- length(o)
  m_user <- m
  m_est <- 0
  labels <- if (!is.null(names(observed))) names(observed) else paste0("C", seq_len(k))

  if (!is.null(expected)) {
    expected <- as.numeric(expected)
    if (length(expected) != k || anyNA(expected) || any(expected <= 0)) {
      stop("expected must have length(observed) positive values")
    }
    if (abs(sum(expected) - n) > 1e-6 * max(1, n)) {
      stop("expected frequencies must add up to sum(observed) = ", n)
    }
  } else if (!is.null(probs)) {
    probs <- as.numeric(probs)
    if (length(probs) != k || anyNA(probs) || any(probs <= 0)) {
      stop("probs must have length(observed) positive probabilities")
    }
    if (abs(sum(probs) - 1) > 1e-6) {
      stop("probs must add up to 1 (got ", sum(probs), "; did you pass percentages?)")
    }
  } else {
    if (is.null(dist)) stop("Provide expected, probs, or dist ('uniform','poisson','binomial','normal','exponential')")
    dist <- tolower(dist)
    if (!(dist %in% c("uniform", "poisson", "binomial", "normal", "exponential"))) {
      stop("dist must be 'uniform', 'poisson', 'binomial', 'normal' or 'exponential'")
    }
    # Consecutive integers only: with gaps (e.g. 0, 2, 4) the probabilities of
    # the missing values would be lost and the e_i would not add up to n
    if (dist %in% c("poisson", "binomial") &&
      (is.null(values) || length(values) != k || any(values < 0) ||
        any(values != round(values)) || any(diff(values) != 1))) {
      stop(dist, " needs k consecutive non-negative integer values, e.g. 0:6")
    }
    if (dist == "binomial" && !is.null(binomial_size) && binomial_size < max(values)) {
      stop("binomial_size must be >= max(values)")
    }
    if ((dist %in% c("normal", "exponential") || (dist == "uniform" && !is.null(breaks))) &&
      (is.null(breaks) || length(breaks) != k + 1 || any(!is.finite(breaks)) || any(diff(breaks) <= 0))) {
      stop(dist, " requires k + 1 strictly increasing finite breaks")
    }
    # params must be named: an unnamed or misspelled one would be silently
    # ignored and estimated from the sample instead (changing m and df)
    if (!is.null(params)) {
      params <- unlist(params)
      p_names <- names(params)
      if (!is.numeric(params) || is.null(p_names) || any(p_names == "")) {
        stop(
          "params must be named, e.g. c(lambda = 2), c(p = 0.3), ",
          "c(mean = 50, sd = 10) or c(rate = 0.2)"
        )
      }
      p_names[p_names == "mu"] <- "mean"
      p_names[p_names == "sigma"] <- "sd"
      p_names[p_names == "lambda" & dist == "exponential"] <- "rate"
      names(params) <- p_names
      allowed <- switch(dist,
        poisson = "lambda",
        binomial = "p",
        normal = c("mean", "sd"),
        exponential = "rate",
        uniform = character(0)
      )
      unknown <- setdiff(p_names, allowed)
      if (length(unknown)) {
        hint <- if (length(allowed)) {
          paste0(" (use ", paste(allowed, collapse = ", "), ")")
        } else {
          " (uniform has no parameters)"
        }
        stop(
          "unknown params for dist = '", dist, "': ",
          paste(unknown, collapse = ", "), hint
        )
      }
    }
  }

  # ===================== [2. CORE MATH - EDIT HERE] =============================
  # Step A: Expected frequencies e_i (m_est = parameters estimated from the data)
  if (!is.null(expected)) {
    e <- expected
    m_est <- m_user
  } else if (!is.null(probs)) {
    e <- n * probs
    m_est <- m_user
  } else if (dist == "uniform") {
    if (!is.null(breaks)) {
      p <- diff(breaks) / (breaks[k + 1] - breaks[1])
      labels <- paste0("[", breaks[-(k + 1)], ",", breaks[-1], ")")
    } else {
      p <- rep(1 / k, k)
    }
    e <- n * p
  } else if (dist %in% c("poisson", "binomial")) {
    if (dist == "poisson") {
      est <- is.null(params) || is.na(params["lambda"])
      lam <- if (est) sum(values * o) / n else params[["lambda"]]
      if (lam <= 0) stop("lambda must be > 0")
      pmf <- function(v) dpois(v, lam)
      cdf <- function(v) ppois(v, lam)
    } else {
      sz <- if (!is.null(binomial_size)) binomial_size else max(values)
      est <- is.null(params) || is.na(params["p"])
      bp <- if (est) sum(values * o) / (n * sz) else params[["p"]]
      if (bp <= 0 || bp >= 1) stop("estimated/given p must be in (0, 1)")
      pmf <- function(v) dbinom(v, sz, bp)
      cdf <- function(v) pbinom(v, sz, bp)
    }
    if (est) m_est <- m_est + 1
    # The first and last classes absorb the tails P(X <= x_1) and P(X >= x_k)
    p <- pmf(values)
    p[1] <- cdf(values[1])
    p[k] <- 1 - cdf(values[k] - 1)
    if (values[1] > 0) message("Note: first class absorbs lower tail P(X <= ", values[1], ")")
    labels <- as.character(values)
    if (values[1] > 0) labels[1] <- paste0("<=", values[1])
    labels[k] <- paste0(">=", values[k])
    e <- n * p
  } else if (dist == "exponential") {
    mids <- (breaks[-1] + breaks[-(k + 1)]) / 2
    est_rate <- is.null(params) || is.na(params["rate"])
    rate <- if (est_rate) n / sum(mids * o) else params[["rate"]]
    if (est_rate) m_est <- m_est + 1
    if (rate <= 0) stop("exponential rate must be > 0")
    p <- diff(c(0, pexp(breaks[2:k], rate), 1))
    labels <- paste0("[", breaks[-(k + 1)], ",", breaks[-1], ")")
    e <- n * p
  } else {
    mids <- (breaks[-1] + breaks[-(k + 1)]) / 2
    est_mu <- is.null(params) || is.na(params["mean"])
    mu <- if (est_mu) sum(mids * o) / n else params[["mean"]]
    if (est_mu) m_est <- m_est + 1
    est_sd <- is.null(params) || is.na(params["sd"])
    sg <- if (est_sd) sqrt(sum(o * (mids - mu)^2) / (n - 1)) else params[["sd"]]
    if (est_sd) m_est <- m_est + 1
    if (sg <= 0) stop("normal sd must be > 0")
    p <- diff(c(0, pnorm(breaks[2:k], mu, sg), 1))
    labels <- paste0("[", breaks[-(k + 1)], ",", breaks[-1], ")")
    e <- n * p
  }

  # Step B: Merge adjacent classes until all e_i >= 5
  while (any(e < 5 - 1e-9) && length(e) > 1) {
    i <- which(e < 5 - 1e-9)[1]
    j <- if (i == 1) {
      2
    } else if (i == length(e)) {
      i - 1
    } else if (merge_rule == "smaller") {
      if (e[i - 1] <= e[i + 1]) i - 1 else i + 1
    } else {
      i + 1
    }
    lo <- min(i, j)
    hi <- max(i, j)
    o[lo] <- o[lo] + o[hi]
    e[lo] <- e[lo] + e[hi]
    labels[lo] <- paste(labels[lo], labels[hi], sep = "+")
    o <- o[-hi]
    e <- e[-hi]
    labels <- labels[-hi]
  }

  # Step C: Chi-square statistic, df = k - m - 1, critical value & p-value
  # m is the total estimated from the sample (by hand in params + here)
  if (m_user > 0 && m_user < m_est) {
    warning("m = ", m_user, " ignored: ", m_est, " parameter(s) were estimated from the sample here")
  }
  m_est <- max(m_est, m_user)
  df <- length(o) - m_est - 1
  if (df < 1) stop("Not enough classes after merging (df = ", df, " < 1)")
  stat <- sum((o - e)^2 / e)
  crit <- qchisq(1 - alpha, df)
  pval <- 1 - pchisq(stat, df)
  rej <- stat >= crit

  # ===================== [3. OUTPUT & MOODLE PRINT] =============================
  tbl <- rbind(observed = o, expected = e)
  colnames(tbl) <- labels

  cat("Chi-square GoF (k =", length(o), ", m =", m_est, ", df =", df, ", alpha =", alpha, ")\n")
  print(.pipsa_tr(tbl))
  .pipsa_print_chisq(stat, crit, pval)
  cat("Decision:", if (rej) {
    "REJECT H0 (does NOT follow distribution)"
  } else {
    "ACCEPT H0 (consistent with distribution)"
  }, "\n")

  invisible(list(
    statistic = stat, df = df, m_estimated = m_est,
    critical = crit, p_value = pval, reject = rej, table = tbl
  ))
}

#' Sampling distribution probability for a sample proportion
#'
#' Computes `P(a <= p_hat <= b)` using the normal approximation
#' `p_hat ~ N(p, sqrt(p * (1 - p) / n))`.
#'
#' @param p Population proportion in (0, 1).
#' @param n Sample size (> 0).
#' @param a Lower bound for p_hat (default `-Inf`).
#' @param b Upper bound for p_hat (default `Inf`).
#' @return List with `se`, `prob`, `p_above_a`, `p_below_b`.
#' @examples
#' pipsa_sampling_prop_prob(p = 0.4, n = 100, a = 0.35, b = 0.45)
#' @export
pipsa_sampling_prop_prob <- function(p, n, a = -Inf, b = Inf) {
  if (p <= 0 || p >= 1) stop("p must be in (0, 1)")
  if (n <= 0) stop("n must be > 0")
  se <- sqrt(p * (1 - p) / n)
  pa <- if (is.finite(a)) pnorm(a, p, se) else 0
  pb <- if (is.finite(b)) pnorm(b, p, se) else 1
  list(
    se = se,
    prob = max(0, pb - pa),
    p_above_a = 1 - pa,
    p_below_b = pb
  )
}

#' Compare linear estimators (unbiasedness and efficiency)
#'
#' Given weight vectors `T1, T2, ...` for linear estimators `T = sum(w_i * X_i)`
#' of a population mean `mu`, checks whether each estimator is unbiased
#' (`sum(w_i) == 1`), computes its variance factor `sum(w_i^2)` (so
#' `Var(T) = sum(w_i^2) * sigma^2`), and identifies the best (minimum-variance
#' unbiased) estimator.
#'
#' @param ... Named (or unnamed) numeric weight vectors.
#' @return List with `summary` data.frame (`mean_factor`, `var_factor`,
#'   `unbiased`) and `best` (name of the most efficient unbiased estimator).
#' @examples
#' pipsa_compare_estimators(T1 = c(1/3, 1/3, 1/3), T2 = c(0.5, 0.25, 0.25), T3 = c(0.5, 0.5, 0.5))
#' @export
pipsa_compare_estimators <- function(...) {
  L <- list(...)
  if (!length(L)) stop("Provide at least one estimator weight vector")
  if (is.null(names(L))) names(L) <- paste0("T", seq_along(L))
  mf <- vapply(L, sum, numeric(1))
  vf <- vapply(L, function(w) sum(w^2), numeric(1))
  unb <- abs(mf - 1) < 1e-9
  best <- if (any(unb)) names(which.min(vf[unb])) else NA_character_
  df <- data.frame(
    estimator = names(L),
    mean_factor = unname(mf),
    var_factor = unname(vf),
    unbiased = unname(unb),
    stringsAsFactors = FALSE
  )
  list(summary = df, best = best)
}

#' Power and Type I / Type II errors of a hypothesis test
#'
#' Computes Type I error (`alpha`), Type II error (`beta`), and power
#' (`1 - beta`) for a test of a mean (known `sigma`), a normal proportion test,
#' or an exact binomial test.
#'
#' @section Theory & Exam Note:
#' For `type = "proportion"` the rejection region uses the SE under H0,
#' sqrt(p0 * (1 - p0) / n), and beta uses sqrt(p1 * (1 - p1) / n) under H1:
#' the usual way to compute power, since p_hat is not known before sampling.
#' `pipsa_ht()` puts p_hat in the SE instead (UMA convention), so its region
#' for an observed sample can differ slightly from `$critical` here.
#'
#' @param type One of `"mean"`, `"proportion"`, or `"binom"`.
#' @param null_value Value under H0 (`mu0` or `p0`).
#' @param alt_value True value under H1 (`mu1` or `p1`).
#' @param n Sample size.
#' @param alpha Significance level (default `0.05`).
#' @param alt Alternative hypothesis: `"!="`, `">"`, or `"<"`.
#' @param sigma Known population SD (required when `type = "mean"`).
#' @param k_crit Optional explicit critical count `k` for `type = "binom"`
#'   (reject if `X >= k_crit` for `">"`, or `X <= k_crit` for `"<"`). The
#'   exact binomial test needs a one-sided `alt` (`">"` or `"<"`): it says
#'   which tail `k_crit` belongs to.
#' @return List with `type_I_error`, `type_II_error`, `power`, and `critical`.
#' @examples
#' pipsa_ht_power("mean", null_value = 100, alt_value = 105, n = 25, alpha = 0.05, alt = ">", sigma = 15)
#' pipsa_ht_power("proportion", null_value = 0.5, alt_value = 0.6, n = 100, alpha = 0.05, alt = ">")
#' pipsa_ht_power("binom", null_value = 0.2, alt_value = 0.4, n = 10, alt = ">", k_crit = 5)
#' @export
pipsa_ht_power <- function(type = c("mean", "proportion", "binom"),
                           null_value, alt_value, n, alpha = 0.05,
                           alt = c("!=", ">", "<"), sigma = NULL, k_crit = NULL) {
  type <- match.arg(type)
  alt <- match.arg(alt)
  if (type == "mean") {
    if (is.null(sigma) || sigma <= 0) stop("sigma > 0 is required for type = 'mean'")
    se <- sigma / sqrt(n)
    if (alt == ">") {
      crit <- null_value + qnorm(1 - alpha) * se
      pwr <- 1 - pnorm(crit, alt_value, se)
    } else if (alt == "<") {
      crit <- null_value - qnorm(1 - alpha) * se
      pwr <- pnorm(crit, alt_value, se)
    } else {
      z <- qnorm(1 - alpha / 2)
      crit <- c(null_value - z * se, null_value + z * se)
      pwr <- pnorm(crit[1], alt_value, se) + (1 - pnorm(crit[2], alt_value, se))
    }
    return(list(type_I_error = alpha, type_II_error = 1 - pwr, power = pwr, critical = crit))
  }
  if (type == "proportion") {
    se0 <- sqrt(null_value * (1 - null_value) / n)
    se1 <- sqrt(alt_value * (1 - alt_value) / n)
    if (alt == ">") {
      crit <- null_value + qnorm(1 - alpha) * se0
      pwr <- 1 - pnorm(crit, alt_value, se1)
    } else if (alt == "<") {
      crit <- null_value - qnorm(1 - alpha) * se0
      pwr <- pnorm(crit, alt_value, se1)
    } else {
      z <- qnorm(1 - alpha / 2)
      crit <- c(null_value - z * se0, null_value + z * se0)
      pwr <- pnorm(crit[1], alt_value, se1) + (1 - pnorm(crit[2], alt_value, se1))
    }
    return(list(type_I_error = alpha, type_II_error = 1 - pwr, power = pwr, critical = crit))
  }
  # Exact binomial: the rejection region is one tail, so alt must say which
  if (alt == "!=") {
    stop("For type = 'binom', give a one-sided alt ('>' or '<'): it says which tail k_crit belongs to")
  }
  xs <- 0:n
  if (is.null(k_crit)) {
    if (alt == ">") {
      tail_p <- 1 - pbinom(xs - 1, n, null_value)
      rej <- xs[tail_p <= alpha]
      k_crit <- if (length(rej)) min(rej) else n + 1
    } else if (alt == "<") {
      tail_p <- pbinom(xs, n, null_value)
      rej <- xs[tail_p <= alpha]
      k_crit <- if (length(rej)) max(rej) else -1
    }
  }
  rej_prob <- function(p) {
    if (alt == ">") 1 - pbinom(k_crit - 1, n, p) else pbinom(k_crit, n, p)
  }
  a_exact <- rej_prob(null_value)
  pwr <- rej_prob(alt_value)
  list(type_I_error = a_exact, type_II_error = 1 - pwr, power = pwr, critical = k_crit)
}
