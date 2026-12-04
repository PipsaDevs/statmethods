### POINT ESTIMATION & SAMPLING DISTRIBUTIONS

#' Point estimators
#'
#' Computes the unbiased, minimum-variance point estimators for the population
#' mean, variance (sample quasi-variance), and optionally a population
#' proportion from raw data or a frequency table.
#'
#' @section Theory & Exam Note:
#' Unbiased, minimum-variance point estimators: sample mean Xbar estimates mu,
#' sample quasi-variance S^2 (divides by n - 1, R's var()) estimates sigma^2,
#' and sample proportion p_hat estimates p. Do not confuse S^2 with the biased
#' sample variance s_n^2 = ((n - 1) / n) * S^2.
#'
#' @param x Numeric vector of raw observations, or distinct values if \code{ni}
#' is provided
#' @param ni Optional integer vector of absolute frequencies matching \code{x}
#' @param prop_cond Optional logical function applied to the expanded sample to
#' compute a sample proportion (e.g. \code{function(v) v >= 2})
#' @return A list containing \code{n}, \code{mean}, \code{quasivariance},
#' \code{quasisd}, \code{var_biased}, and \code{proportion}
#' @examples
#' # Class exercise (slide 11): scores 0:5 with absolute frequencies
#' pipsa_point_estimators(0:5,
#'   ni = c(10, 8, 12, 9, 7, 3),
#'   prop_cond = function(v) v >= 2
#' )
#' @export
pipsa_point_estimators <- function(x, ni = NULL, prop_cond = NULL) {
  if (!is.numeric(x) || length(x) == 0 || anyNA(x) || !all(is.finite(x))) {
    stop("'x' must be a non-empty vector of finite numbers")
  }
  if (!is.null(ni)) {
    if (!is.numeric(ni) || length(ni) != length(x) || anyNA(ni) ||
      any(ni < 0) || any(ni != round(ni))) {
      stop("'ni' must be non-negative integers with the same length as 'x'")
    }
    raw <- rep(x, ni)
  } else {
    raw <- x
  }
  n <- length(raw)
  if (n < 2) stop("at least 2 observations are needed to compute quasi-variance")

  m <- mean(raw)
  qv <- var(raw)
  vb <- qv * (n - 1) / n
  p_hat <- if (is.null(prop_cond)) NA_real_ else mean(prop_cond(raw))

  list(
    n = n,
    mean = m,
    quasivariance = qv,
    quasisd = sqrt(qv),
    var_biased = vb,
    proportion = p_hat
  )
}

#' Sampling distribution probability for the sample mean
#'
#' Computes \code{P(a <= Xbar <= b)} for the sample mean of a sample of size
#' \code{n} drawn from a population with mean \code{mu}. Uses the Normal
#' distribution when \code{sigma} is known or \code{n > 30}, and Student's t
#' with \code{n - 1} degrees of freedom when \code{sigma} is unknown and
#' \code{n <= 30}. Supports finite population correction when \code{N} is finite.
#'
#' @section Theory & Exam Note:
#' Sampling pivots: Xbar ~ N(mu, sigma / sqrt(n)) when sigma is known (or n > 30
#' with S); (Xbar - mu) / (S / sqrt(n)) ~ t_(n - 1) when sigma is unknown and
#' n <= 30. Without replacement from a finite population N, multiply the
#' standard error by sqrt((N - n) / (N - 1)).
#'
#' @param mu Population mean
#' @param n Sample size (positive integer)
#' @param a Lower bound of the interval (default is \code{-Inf})
#' @param b Upper bound of the interval (default is \code{Inf})
#' @param sigma Known population standard deviation (optional)
#' @param sigma_sq Known population variance (optional alternative to \code{sigma})
#' @param s Sample quasi-standard deviation (optional)
#' @param s_sq Sample quasi-variance (optional alternative to \code{s})
#' @param s_biased Logical; set to \code{TRUE} if \code{s} or \code{s_sq}
#' divides by \code{n} instead of \code{n - 1} (default is \code{FALSE})
#' @param N Population size for finite population correction (default is \code{Inf})
#' @return A list with \code{dist}, \code{se}, and \code{prob}
#' @examples
#' # Known sigma (slide 15): mu = 6, sigma = 2, n = 25, P(Xbar <= 6.3)
#' pipsa_sampling_mean_prob(mu = 6, n = 25, b = 6.3, sigma = 2)
#'
#' # Unknown sigma, small sample (slide 17): n = 16, s = 10.85, P(|Xbar - mu| <= 8)
#' pipsa_sampling_mean_prob(mu = 0, n = 16, a = -8, b = 8, s = 10.85)
#' @export
pipsa_sampling_mean_prob <- function(mu, n, a = -Inf, b = Inf,
                                     sigma = NULL, sigma_sq = NULL,
                                     s = NULL, s_sq = NULL,
                                     s_biased = FALSE, N = Inf) {
  if (!is.numeric(n) || length(n) != 1 || is.na(n) || n < 1 || n != round(n)) {
    stop("'n' must be a single positive integer")
  }
  if (a > b) stop("'a' must be less than or equal to 'b'")
  if (is.finite(N) && n > N) stop("'n' cannot exceed finite population size 'N'")

  if (is.null(sigma) && !is.null(sigma_sq)) sigma <- sqrt(sigma_sq)
  if (is.null(s) && !is.null(s_sq)) s <- sqrt(s_sq)

  fpc <- if (is.finite(N)) sqrt((N - n) / (N - 1)) else 1

  if (!is.null(sigma)) {
    if (sigma <= 0) stop("'sigma' must be positive")
    se <- (sigma / sqrt(n)) * fpc
    return(list(
      dist = "Normal (known sigma)",
      se = se,
      prob = pnorm(b, mu, se) - pnorm(a, mu, se)
    ))
  }

  if (is.null(s)) stop("provide either 'sigma'/'sigma_sq' or 's'/'s_sq'")
  if (n < 2) stop("'n' must be >= 2 when using sample 's'")
  if (s_biased) s <- s * sqrt(n / (n - 1))
  if (s <= 0) stop("'s' must be positive")

  se <- (s / sqrt(n)) * fpc
  if (n > 30) {
    list(
      dist = "Normal (unknown sigma, n > 30)",
      se = se,
      prob = pnorm(b, mu, se) - pnorm(a, mu, se)
    )
  } else {
    pa <- if (is.infinite(a)) 0 else pt((a - mu) / se, df = n - 1)
    pb <- if (is.infinite(b)) 1 else pt((b - mu) / se, df = n - 1)
    list(dist = paste0("t(", n - 1, ")"), se = se, prob = pb - pa)
  }
}

#' Sampling distribution probability for the sample variance
#'
#' Computes \code{P(s2_low <= S^2 <= s2_high)} for the sample variance of a
#' sample of size \code{n} from a Normal population with variance
#' \code{sigma_sq} (or standard deviation \code{sigma}).
#'
#' @section Theory & Exam Note:
#' For a Normal population, (n - 1) * S^2 / sigma^2 ~ Chi-square(n - 1) for the
#' sample quasi-variance S^2, and n * S_n^2 / sigma^2 ~ Chi-square(n - 1) for
#' the biased sample variance S_n^2.
#'
#' @param sigma_sq Known population variance (optional if \code{sigma} is given)
#' @param n Sample size (integer >= 2)
#' @param s2_low Lower variance threshold (default is \code{0})
#' @param s2_high Upper variance threshold (default is \code{Inf})
#' @param sigma Known population standard deviation (optional alternative to
#' \code{sigma_sq})
#' @param s_biased Logical; set to \code{TRUE} if the threshold refers to the
#' biased sample variance \code{S_n^2} (default is \code{FALSE})
#' @return A list with \code{df} and \code{prob}
#' @examples
#' # Class exercise (20-11-2): sigma = 1200, n = 25, P(S^2 > 2500)
#' pipsa_sampling_var_prob(sigma = 1200, n = 25, s2_low = 2500)
#' @export
pipsa_sampling_var_prob <- function(sigma_sq = NULL, n, s2_low = 0,
                                    s2_high = Inf, sigma = NULL,
                                    s_biased = FALSE) {
  if (is.null(sigma_sq) && !is.null(sigma)) sigma_sq <- sigma^2
  if (is.null(sigma_sq) || !is.numeric(sigma_sq) || sigma_sq <= 0) {
    stop("provide a positive 'sigma_sq' (variance) or 'sigma' (SD)")
  }
  if (!is.numeric(n) || length(n) != 1 || is.na(n) || n < 2 || n != round(n)) {
    stop("'n' must be an integer >= 2")
  }
  if (s2_low > s2_high) stop("'s2_low' must be less than or equal to 's2_high'")

  df <- n - 1
  mult <- if (s_biased) n else (n - 1)
  pa <- if (s2_low <= 0) 0 else pchisq(mult * s2_low / sigma_sq, df)
  pb <- if (is.infinite(s2_high)) 1 else pchisq(mult * s2_high / sigma_sq, df)
  list(df = df, prob = pb - pa)
}

### SAMPLE SIZE DETERMINATION

#' Minimum sample size for a population mean
#'
#' Computes the minimum sample size \code{n} required to estimate a population
#' mean with maximum error \code{E} at confidence level \code{1 - alpha}.
#'
#' @section Theory & Exam Note:
#' Solves E = z_(alpha/2) * sigma / sqrt(n), giving n0 = (z * sigma / E)^2, and
#' always rounds up with ceiling(). For a finite population N, applies
#' n = ceiling(N * n0 / (N - 1 + n0)).
#'
#' @param E Maximum allowed estimation error (positive)
#' @param alpha Significance level in (0, 1) (default is \code{0.05})
#' @param sigma Known population standard deviation (positive)
#' @param N Population size (default is \code{Inf})
#' @param current_n Already collected sample size to compute additional
#' observations needed (default is \code{0})
#' @return A list with \code{n_exact}, \code{n_required}, and
#' \code{additional_needed}
#' @examples
#' # Slides exercise: var = 100 (sigma = 10), 95% CI, E = 1.2, current_n = 144
#' pipsa_sample_size_mean(E = 1.2, alpha = 0.05, sigma = 10, current_n = 144)
#' @export
pipsa_sample_size_mean <- function(E, alpha = 0.05, sigma, N = Inf,
                                   current_n = 0) {
  if (!is.numeric(alpha) || length(alpha) != 1 || alpha <= 0 || alpha >= 1) {
    stop("'alpha' must be a single number in (0, 1)")
  }
  if (E <= 0 || sigma <= 0) stop("'E' and 'sigma' must be positive")

  z <- qnorm(1 - alpha / 2)
  n0 <- (z * sigma / E)^2
  n_req <- if (is.finite(N)) ceiling((N * n0) / (N - 1 + n0)) else ceiling(n0)
  list(
    n_exact = n0,
    n_required = n_req,
    additional_needed = max(0, n_req - current_n)
  )
}

#' Minimum sample size for a population proportion
#'
#' Computes the minimum sample size \code{n} required to estimate a population
#' proportion with maximum error \code{E} at confidence level \code{1 - alpha}.
#' Defaults to \code{p = 0.5} (worst-case maximum variance) when no pilot
#' estimate is known.
#'
#' @section Theory & Exam Note:
#' Solves E = z_(alpha/2) * sqrt(p * (1 - p) / n), always rounding up with
#' ceiling(). Since p*(1 - p) reaches its maximum 0.25 at p = 0.5, using
#' p = 0.5 guarantees the error bound for any true proportion.
#'
#' @param E Maximum allowed estimation error (positive)
#' @param alpha Significance level in (0, 1) (default is \code{0.05})
#' @param p Expected proportion in (0, 1) (default is \code{0.5})
#' @param N Population size (default is \code{Inf})
#' @param current_n Already collected sample size (default is \code{0})
#' @return A list with \code{n_exact}, \code{n_required}, and
#' \code{additional_needed}
#' @examples
#' pipsa_sample_size_prop(E = 0.03, alpha = 0.05)
#' @export
pipsa_sample_size_prop <- function(E, alpha = 0.05, p = 0.5, N = Inf,
                                   current_n = 0) {
  if (!is.numeric(alpha) || length(alpha) != 1 || alpha <= 0 || alpha >= 1) {
    stop("'alpha' must be a single number in (0, 1)")
  }
  if (E <= 0 || p <= 0 || p >= 1) stop("'E' must be > 0 and 'p' in (0, 1)")

  z <- qnorm(1 - alpha / 2)
  n0 <- (z^2 * p * (1 - p)) / E^2
  n_req <- if (is.finite(N)) ceiling((N * n0) / (N - 1 + n0)) else ceiling(n0)
  list(
    n_exact = n0,
    n_required = n_req,
    additional_needed = max(0, n_req - current_n)
  )
}

### CONFIDENCE INTERVALS (ANNEX A)

#' Confidence interval for a population mean
#'
#' Computes a two-sided \code{(1 - alpha)} confidence interval for one
#' population mean \code{mu}, automatically selecting Normal (known sigma or
#' \code{n > 30}) or Student's t (\code{n <= 30} with unknown sigma).
#'
#' @section Theory & Exam Note:
#' Confidence level is 1 - alpha and significance level is alpha. By CI-test
#' duality, a two-sided test rejects H0: mu = mu0 at level alpha iff mu0 falls
#' outside this interval.
#'
#' @param alpha Significance level in (0, 1) (default is \code{0.05})
#' @param x Optional numeric vector of raw data (or values if \code{ni} is given)
#' @param ni Optional integer vector of absolute frequencies
#' @param xbar Sample mean (if \code{x} is not given)
#' @param n Sample size (if \code{x} is not given)
#' @param sigma Known population standard deviation (optional)
#' @param sigma_sq Known population variance (optional)
#' @param s Sample quasi-standard deviation (optional)
#' @param s_sq Sample quasi-variance (optional)
#' @param s_biased Logical; \code{TRUE} if given \code{s}/\code{s_sq} divides by
#' \code{n} instead of \code{n - 1} (default is \code{FALSE})
#' @param N Finite population size (default is \code{Inf})
#' @return A list with \code{method}, \code{estimate}, \code{se}, \code{crit},
#' \code{margin}, and \code{ci}
#' @examples
#' # Class exercise (24-11-2): small normal sample, unknown variance
#' x <- c(
#'   2.2, 2.66, 2.74, 3.41, 2.46, 2.96, 3.34, 2.16, 2.46, 2.71,
#'   2.04, 3.74, 3.24, 3.92, 2.38, 2.82, 2.2, 2.42, 2.82, 2.84,
#'   4.22, 3.64, 1.77, 3.44, 1.53
#' )
#' pipsa_ci_mean(alpha = 0.05, x = x)$ci
#' @export
pipsa_ci_mean <- function(alpha = 0.05, x = NULL, ni = NULL,
                          xbar = NULL, n = NULL,
                          sigma = NULL, sigma_sq = NULL,
                          s = NULL, s_sq = NULL,
                          s_biased = FALSE, N = Inf) {
  if (!is.numeric(alpha) || length(alpha) != 1 || alpha <= 0 || alpha >= 1) {
    stop("'alpha' must be a single number in (0, 1)")
  }
  if (!is.null(x)) {
    if (anyNA(x) || !all(is.finite(x))) stop("'x' must contain finite numbers without NA")
    raw <- if (!is.null(ni)) rep(x, ni) else x
    xbar <- mean(raw)
    s <- sd(raw)
    n <- length(raw)
  }
  if (is.null(sigma) && !is.null(sigma_sq)) sigma <- sqrt(sigma_sq)
  if (is.null(s) && !is.null(s_sq)) s <- sqrt(s_sq)
  if (is.null(xbar) || is.null(n) || n < 1) stop("provide 'x' or valid ('xbar', 'n')")
  if (is.finite(N) && n > N) stop("'n' cannot exceed finite population size 'N'")

  if (s_biased && is.null(x) && !is.null(s)) {
    if (n < 2) stop("'n' must be >= 2 when 's_biased = TRUE'")
    s <- s * sqrt(n / (n - 1))
  }

  fpc <- if (is.finite(N)) sqrt((N - n) / (N - 1)) else 1

  if (!is.null(sigma)) {
    if (sigma <= 0) stop("'sigma' must be positive")
    se <- (sigma / sqrt(n)) * fpc
    crit <- qnorm(1 - alpha / 2)
    method <- "Normal (known sigma)"
  } else {
    if (is.null(s) || s <= 0) stop("provide positive 's'/'s_sq' or 'sigma'/'sigma_sq'")
    if (n < 2) stop("'n' must be >= 2 when sigma is unknown")
    se <- (s / sqrt(n)) * fpc
    if (n > 30) {
      crit <- qnorm(1 - alpha / 2)
      method <- "Normal (unknown sigma, n > 30)"
    } else {
      crit <- qt(1 - alpha / 2, n - 1)
      method <- paste0("t(", n - 1, ")")
    }
  }

  margin <- crit * se
  list(
    method = method,
    estimate = xbar,
    se = se,
    crit = crit,
    margin = margin,
    ci = c(lower = xbar - margin, upper = xbar + margin)
  )
}

#' Confidence interval for a population variance
#'
#' Computes a two-sided \code{(1 - alpha)} confidence interval for the variance
#' \code{sigma^2} (and standard deviation \code{sigma}) of a Normal population.
#'
#' @section Theory & Exam Note:
#' Uses the chi-square pivot (n - 1) * S^2 / sigma^2 ~ Chi-square(n - 1),
#' yielding [(n - 1)*S^2 / chi2_(1 - alpha/2, n - 1), (n - 1)*S^2 / chi2_(alpha/2, n - 1)].
#'
#' @param alpha Significance level in (0, 1) (default is \code{0.05})
#' @param x Optional raw data vector (or values if \code{ni} is given)
#' @param ni Optional integer vector of absolute frequencies
#' @param s_sq Sample quasi-variance (optional)
#' @param s Sample quasi-standard deviation (optional alternative to \code{s_sq})
#' @param n Sample size (integer >= 2, if \code{x} is not given)
#' @param s_biased Logical; \code{TRUE} if \code{s_sq}/\code{s} divides by
#' \code{n} instead of \code{n - 1} (default is \code{FALSE})
#' @return A list with \code{s_sq}, \code{df}, \code{ci_variance}, and \code{ci_sd}
#' @examples
#' pipsa_ci_variance(alpha = 0.05, s = 2.1, n = 15)
#' @export
pipsa_ci_variance <- function(alpha = 0.05, x = NULL, ni = NULL,
                              s_sq = NULL, s = NULL, n = NULL,
                              s_biased = FALSE) {
  if (!is.numeric(alpha) || length(alpha) != 1 || alpha <= 0 || alpha >= 1) {
    stop("'alpha' must be a single number in (0, 1)")
  }
  if (!is.null(x)) {
    if (anyNA(x) || !all(is.finite(x))) stop("'x' must contain finite numbers without NA")
    raw <- if (!is.null(ni)) rep(x, ni) else x
    s_sq <- var(raw)
    n <- length(raw)
  }
  if (is.null(s_sq) && !is.null(s)) s_sq <- s^2
  if (is.null(n) || n < 2) stop("'n' must be >= 2")
  if (is.null(s_sq) || s_sq <= 0) stop("provide positive 's_sq' or 's'")
  if (s_biased && is.null(x)) s_sq <- s_sq * n / (n - 1)

  df <- n - 1
  num <- df * s_sq
  ci_var <- c(
    lower = num / qchisq(1 - alpha / 2, df),
    upper = num / qchisq(alpha / 2, df)
  )
  list(s_sq = s_sq, df = df, ci_variance = ci_var, ci_sd = sqrt(ci_var))
}

#' Confidence interval for a population proportion
#'
#' Computes a two-sided \code{(1 - alpha)} confidence interval for parameter
#' \code{p} of a Binomial distribution \code{B(n, p)} (large sample Normal
#' approximation).
#'
#' @section Theory & Exam Note:
#' Uses I = p_hat +- z_(alpha/2) * sqrt(p_hat * (1 - p_hat) / n).
#'
#' @param alpha Significance level in (0, 1) (default is \code{0.05})
#' @param n Sample size (positive integer)
#' @param p_hat Sample proportion in [0, 1] (optional if \code{successes} given)
#' @param successes Number of successes in [0, n] (optional if \code{p_hat} given)
#' @return A list with \code{p_hat}, \code{se}, \code{crit}, \code{margin}, and
#' \code{ci}
#' @examples
#' # Class exercise (24-11-1): 500 voters, pA = 0.43
#' pipsa_ci_proportion(alpha = 0.05, n = 500, p_hat = 0.43)$ci
#' # Class exercise (slide 24): 27 infested out of 150 fruits
#' pipsa_ci_proportion(alpha = 0.05, n = 150, successes = 27)$ci
#' @export
pipsa_ci_proportion <- function(alpha = 0.05, n, p_hat = NULL,
                                successes = NULL) {
  if (!is.numeric(alpha) || length(alpha) != 1 || alpha <= 0 || alpha >= 1) {
    stop("'alpha' must be a single number in (0, 1)")
  }
  if (missing(n) || is.null(n) || n < 1) stop("'n' must be >= 1")
  if (is.null(p_hat) && is.null(successes)) {
    stop("provide either 'p_hat' or 'successes'")
  }
  if (is.null(p_hat)) {
    if (successes < 0 || successes > n) stop("'successes' must be in [0, n]")
    p_hat <- successes / n
  }
  if (p_hat < 0 || p_hat > 1) stop("'p_hat' must be in [0, 1]")

  se <- sqrt(p_hat * (1 - p_hat) / n)
  crit <- qnorm(1 - alpha / 2)
  margin <- crit * se
  list(
    p_hat = p_hat,
    se = se,
    crit = crit,
    margin = margin,
    ci = c(lower = p_hat - margin, upper = p_hat + margin)
  )
}

#' Confidence interval for a Poisson parameter lambda
#'
#' Computes a two-sided \code{(1 - alpha)} large-sample confidence interval for
#' the mean rate \code{lambda} of a Poisson distribution \code{P(lambda)}.
#'
#' @section Theory & Exam Note:
#' From Annex A of Tables.pdf: I = lambda_hat +- z_(alpha/2) * sqrt(lambda_hat / n),
#' where lambda_hat = Xbar.
#'
#' @param alpha Significance level in (0, 1) (default is \code{0.05})
#' @param x Optional raw sample vector (or values if \code{ni} is given)
#' @param ni Optional integer vector of absolute frequencies
#' @param lambda_hat Sample mean rate (if \code{x} is not given)
#' @param n Sample size (if \code{x} is not given)
#' @return A list with \code{lambda_hat}, \code{se}, \code{crit}, \code{margin},
#' and \code{ci}
#' @examples
#' pipsa_ci_poisson(alpha = 0.05, lambda_hat = 3.2, n = 50)$ci
#' @export
pipsa_ci_poisson <- function(alpha = 0.05, x = NULL, ni = NULL,
                             lambda_hat = NULL, n = NULL) {
  if (!is.numeric(alpha) || length(alpha) != 1 || alpha <= 0 || alpha >= 1) {
    stop("'alpha' must be a single number in (0, 1)")
  }
  if (!is.null(x)) {
    if (anyNA(x) || !all(is.finite(x))) stop("'x' must contain finite numbers without NA")
    raw <- if (!is.null(ni)) rep(x, ni) else x
    lambda_hat <- mean(raw)
    n <- length(raw)
  }
  if (is.null(lambda_hat) || is.null(n) || n < 1 || lambda_hat < 0) {
    stop("provide valid 'x' or ('lambda_hat' >= 0, 'n' >= 1)")
  }

  se <- sqrt(lambda_hat / n)
  crit <- qnorm(1 - alpha / 2)
  margin <- crit * se
  list(
    lambda_hat = lambda_hat,
    se = se,
    crit = crit,
    margin = margin,
    ci = c(lower = lambda_hat - margin, upper = lambda_hat + margin)
  )
}

#' Confidence interval for the difference of two population means
#'
#' Computes a two-sided \code{(1 - alpha)} confidence interval for
#' \code{mu1 - mu2} across all cases in Annex A: paired differences, known
#' sigmas, large samples (\code{n1 + n2 > 30}), small samples with equal
#' variances (pooled t), and small samples with different variances (Welch
#' approximation using the UMA course formula).
#'
#' When \code{n1 + n2 <= 30} and \code{equal_var = NULL}, a preliminary
#' two-sided F test at level \code{alpha} decides whether variances are equal.
#'
#' @section Theory & Exam Note:
#' Welch UMA convention: df = (v1 + v2)^2 / (v1^2/(n1 + 1) + v2^2/(n2 + 1)) - 2
#' with v_i = s_i^2 / n_i. This differs from base R's t.test(), which uses
#' (n_i - 1) and does not subtract 2. If 0 falls outside the CI, the difference
#' between means is statistically significant at level alpha.
#'
#' @param alpha Significance level in (0, 1) (default is \code{0.05})
#' @param x1,x2 Optional raw numeric vectors for sample 1 and sample 2
#' @param xbar1,xbar2 Sample means (if raw vectors are not given)
#' @param n1,n2 Sample sizes (if raw vectors are not given)
#' @param sigma1,sigma2 Known population standard deviations (optional)
#' @param s1,s2 Sample quasi-standard deviations (optional)
#' @param s1_sq,s2_sq Sample quasi-variances (optional)
#' @param s_biased Logical; \code{TRUE} if given sample SDs/variances divide by
#' \code{n} instead of \code{n - 1} (default is \code{FALSE})
#' @param equal_var Logical or \code{NULL}; \code{TRUE} forces pooled t,
#' \code{FALSE} forces UMA Welch t, \code{NULL} runs a preliminary F test
#' @param paired Logical; \code{TRUE} for paired observations
#' (\code{d = x1 - x2}, default is \code{FALSE})
#' @param round_welch_df Logical; whether to round Welch degrees of freedom to
#' the nearest integer (default is \code{FALSE}, matching the slides solution)
#' @return A list with \code{method}, \code{diff}, \code{se}, \code{df},
#' \code{crit}, \code{margin}, \code{ci}, \code{equal_var}, and \code{f_ratio}
#' @examples
#' # Class exercise (24-11): fever medication, Welch UMA CI at 90%
#' before <- c(39.3, 39.7, 39.9, 40.0, 38.9, 39.7, 39.3)
#' after <- c(38.1, 38.0, 38.3, 37.9, 38.7, 38.3, 37.0)
#' pipsa_ci_diff_means(alpha = 0.10, x1 = after, x2 = before, equal_var = FALSE)$ci
#' @export
pipsa_ci_diff_means <- function(alpha = 0.05, x1 = NULL, x2 = NULL,
                                xbar1 = NULL, xbar2 = NULL,
                                n1 = NULL, n2 = NULL,
                                sigma1 = NULL, sigma2 = NULL,
                                s1 = NULL, s2 = NULL,
                                s1_sq = NULL, s2_sq = NULL,
                                s_biased = FALSE, equal_var = NULL,
                                paired = FALSE, round_welch_df = FALSE) {
  if (!is.numeric(alpha) || length(alpha) != 1 || alpha <= 0 || alpha >= 1) {
    stop("'alpha' must be a single number in (0, 1)")
  }

  if (paired) {
    if (is.null(x1) || is.null(x2) || length(x1) != length(x2)) {
      stop("'paired = TRUE' requires numeric 'x1' and 'x2' of equal length")
    }
    if (anyNA(x1) || anyNA(x2) || !all(is.finite(x1)) || !all(is.finite(x2))) {
      stop("'x1' and 'x2' must contain finite numbers without NA")
    }
    d <- x1 - x2
    nd <- length(d)
    if (nd < 2) stop("'paired = TRUE' needs at least 2 pairs")
    res <- pipsa_ci_mean(alpha = alpha, x = d)
    return(list(
      method = paste("Paired", res$method),
      diff = res$estimate,
      se = res$se,
      df = if (nd > 30) NA_real_ else nd - 1,
      crit = res$crit,
      margin = res$margin,
      ci = res$ci,
      equal_var = NA,
      f_ratio = NA_real_
    ))
  }

  if (!is.null(x1)) {
    if (anyNA(x1) || !all(is.finite(x1))) stop("'x1' must contain finite numbers without NA")
    xbar1 <- mean(x1)
    s1 <- sd(x1)
    n1 <- length(x1)
  }
  if (!is.null(x2)) {
    if (anyNA(x2) || !all(is.finite(x2))) stop("'x2' must contain finite numbers without NA")
    xbar2 <- mean(x2)
    s2 <- sd(x2)
    n2 <- length(x2)
  }
  if (is.null(s1) && !is.null(s1_sq)) s1 <- sqrt(s1_sq)
  if (is.null(s2) && !is.null(s2_sq)) s2 <- sqrt(s2_sq)
  if (is.null(xbar1) || is.null(xbar2) || is.null(n1) || is.null(n2)) {
    stop("provide both samples ('x1', 'x2') or summaries ('xbar1', 'xbar2', 'n1', 'n2')")
  }
  if (xor(is.null(sigma1), is.null(sigma2))) {
    warning("only one population sigma was provided; ignoring it and using sample SDs")
  }
  if (s_biased) {
    if (is.null(x1) && !is.null(s1)) {
      if (n1 < 2) stop("'n1' must be >= 2 when 's_biased = TRUE'")
      s1 <- s1 * sqrt(n1 / (n1 - 1))
    }
    if (is.null(x2) && !is.null(s2)) {
      if (n2 < 2) stop("'n2' must be >= 2 when 's_biased = TRUE'")
      s2 <- s2 * sqrt(n2 / (n2 - 1))
    }
  }

  diff_m <- xbar1 - xbar2
  f_ratio <- NA_real_
  df <- NA_real_

  if (!is.null(sigma1) && !is.null(sigma2)) {
    if (sigma1 <= 0 || sigma2 <= 0) stop("'sigma1' and 'sigma2' must be positive")
    se <- sqrt(sigma1^2 / n1 + sigma2^2 / n2)
    crit <- qnorm(1 - alpha / 2)
    method <- "Normal (known sigmas)"
  } else {
    if (is.null(s1) || is.null(s2)) stop("provide both sample SDs/variances")
    if (n1 < 2 || n2 < 2) stop("'n1' and 'n2' must be >= 2 when sigmas are unknown")
    if (n1 + n2 > 30) {
      se <- sqrt(s1^2 / n1 + s2^2 / n2)
      crit <- qnorm(1 - alpha / 2)
      method <- "Normal (unknown sigmas, n1 + n2 > 30)"
    } else {
      f_ratio <- s1^2 / s2^2
      if (is.null(equal_var)) {
        equal_var <- f_ratio >= qf(alpha / 2, n1 - 1, n2 - 1) &&
          f_ratio <= qf(1 - alpha / 2, n1 - 1, n2 - 1)
      }
      if (equal_var) {
        sp <- sqrt(((n1 - 1) * s1^2 + (n2 - 1) * s2^2) / (n1 + n2 - 2))
        se <- sp * sqrt(1 / n1 + 1 / n2)
        df <- n1 + n2 - 2
        crit <- qt(1 - alpha / 2, df)
        method <- paste0("Pooled t(", df, ")")
      } else {
        v1 <- s1^2 / n1
        v2 <- s2^2 / n2
        f_val <- (v1 + v2)^2 / (v1^2 / (n1 + 1) + v2^2 / (n2 + 1)) - 2
        df <- if (round_welch_df) max(1, round(f_val)) else f_val
        se <- sqrt(v1 + v2)
        crit <- qt(1 - alpha / 2, df)
        method <- paste0("Welch UMA t(f = ", round(df, 4), ")")
      }
    }
  }

  margin <- crit * se
  list(
    method = method,
    diff = diff_m,
    se = se,
    df = df,
    crit = crit,
    margin = margin,
    ci = c(lower = diff_m - margin, upper = diff_m + margin),
    equal_var = equal_var,
    f_ratio = f_ratio
  )
}

#' Confidence interval for the ratio of two population variances
#'
#' Computes a two-sided \code{(1 - alpha)} confidence interval for
#' \code{sigma1^2 / sigma2^2} of two independent Normal populations.
#'
#' @section Theory & Exam Note:
#' Uses the Fisher-Snedecor pivot (S1^2/sigma1^2) / (S2^2/sigma2^2) ~ F(n1-1, n2-1).
#' Reference value for equal variances is 1 (if 1 is outside the CI, variances
#' differ significantly at level alpha).
#'
#' @param alpha Significance level in (0, 1) (default is \code{0.05})
#' @param x1,x2 Optional raw numeric vectors
#' @param s1_sq,s2_sq Sample quasi-variances (optional)
#' @param s1,s2 Sample quasi-standard deviations (optional)
#' @param n1,n2 Sample sizes (integers >= 2, if raw vectors are not given)
#' @param s_biased Logical; \code{TRUE} if given sample SDs/variances divide by
#' \code{n} instead of \code{n - 1} (default is \code{FALSE})
#' @return A list with \code{ratio}, \code{df}, and \code{ci}
#' @examples
#' pipsa_ci_ratio_variances(alpha = 0.05, s1_sq = 12, s2_sq = 8, n1 = 15, n2 = 20)
#' @export
pipsa_ci_ratio_variances <- function(alpha = 0.05, x1 = NULL, x2 = NULL,
                                     s1_sq = NULL, s2_sq = NULL,
                                     s1 = NULL, s2 = NULL,
                                     n1 = NULL, n2 = NULL, s_biased = FALSE) {
  if (!is.numeric(alpha) || length(alpha) != 1 || alpha <= 0 || alpha >= 1) {
    stop("'alpha' must be a single number in (0, 1)")
  }
  if (!is.null(x1)) {
    if (anyNA(x1) || !all(is.finite(x1))) stop("'x1' must contain finite numbers without NA")
    s1_sq <- var(x1)
    n1 <- length(x1)
  }
  if (!is.null(x2)) {
    if (anyNA(x2) || !all(is.finite(x2))) stop("'x2' must contain finite numbers without NA")
    s2_sq <- var(x2)
    n2 <- length(x2)
  }
  if (is.null(s1_sq) && !is.null(s1)) s1_sq <- s1^2
  if (is.null(s2_sq) && !is.null(s2)) s2_sq <- s2^2
  if (is.null(n1) || is.null(n2) || n1 < 2 || n2 < 2) stop("'n1' and 'n2' must be >= 2")
  if (is.null(s1_sq) || is.null(s2_sq) || s1_sq <= 0 || s2_sq <= 0) {
    stop("both sample variances must be positive")
  }
  if (s_biased) {
    if (is.null(x1)) s1_sq <- s1_sq * n1 / (n1 - 1)
    if (is.null(x2)) s2_sq <- s2_sq * n2 / (n2 - 1)
  }

  ratio <- s1_sq / s2_sq
  ci <- c(
    lower = ratio / qf(1 - alpha / 2, n1 - 1, n2 - 1),
    upper = ratio / qf(alpha / 2, n1 - 1, n2 - 1)
  )
  list(ratio = ratio, df = c(n1 - 1, n2 - 1), ci = ci)
}

#' Confidence interval for the difference of two proportions
#'
#' Computes a two-sided \code{(1 - alpha)} large-sample confidence interval for
#' \code{p1 - p2} of two Binomial distributions \code{B(n1, p1)} and
#' \code{B(n2, p2)}.
#'
#' @section Theory & Exam Note:
#' Uses I = (p1 - p2) +- z_(alpha/2) * sqrt(p1*(1-p1)/n1 + p2*(1-p2)/n2).
#' If 0 falls outside the interval, the proportions differ significantly.
#'
#' @param alpha Significance level in (0, 1) (default is \code{0.05})
#' @param n1,n2 Sample sizes (positive integers)
#' @param p1,p2 Sample proportions in [0, 1] (optional if \code{succ1}/\code{succ2} given)
#' @param succ1,succ2 Success counts (optional if \code{p1}/\code{p2} given)
#' @return A list with \code{diff}, \code{se}, \code{crit}, \code{margin}, and
#' \code{ci}
#' @examples
#' # Jan 2026 exam (Ex 5): 40/250 vs 58/260 at alpha = 0.03
#' pipsa_ci_diff_proportions(
#'   alpha = 0.03, n1 = 250, n2 = 260,
#'   succ1 = 40, succ2 = 58
#' )$ci
#' @export
pipsa_ci_diff_proportions <- function(alpha = 0.05, n1, n2,
                                      p1 = NULL, p2 = NULL,
                                      succ1 = NULL, succ2 = NULL) {
  if (!is.numeric(alpha) || length(alpha) != 1 || alpha <= 0 || alpha >= 1) {
    stop("'alpha' must be a single number in (0, 1)")
  }
  if (missing(n1) || missing(n2) || n1 < 1 || n2 < 1) stop("'n1' and 'n2' must be >= 1")
  if (is.null(p1) && is.null(succ1)) stop("provide 'p1' or 'succ1'")
  if (is.null(p2) && is.null(succ2)) stop("provide 'p2' or 'succ2'")
  if (is.null(p1)) {
    if (succ1 < 0 || succ1 > n1) stop("'succ1' must be in [0, n1]")
    p1 <- succ1 / n1
  }
  if (is.null(p2)) {
    if (succ2 < 0 || succ2 > n2) stop("'succ2' must be in [0, n2]")
    p2 <- succ2 / n2
  }
  if (p1 < 0 || p1 > 1 || p2 < 0 || p2 > 1) stop("'p1' and 'p2' must be in [0, 1]")

  diff_p <- p1 - p2
  se <- sqrt(p1 * (1 - p1) / n1 + p2 * (1 - p2) / n2)
  crit <- qnorm(1 - alpha / 2)
  margin <- crit * se
  list(
    diff = diff_p,
    se = se,
    crit = crit,
    margin = margin,
    ci = c(lower = diff_p - margin, upper = diff_p + margin)
  )
}

### HYPOTHESIS TESTING (ANNEX B & NON-PARAMETRIC CHI-SQUARE)

#' Parametric hypothesis test (Annex B)
#'
#' Performs any one-sample or two-sample parametric hypothesis test from the
#' UMA course (Annex B of Tables.pdf), returning the test statistic, critical
#' value(s), p-value (minimum alpha to reject H0), decision, and matching
#' confidence interval.
#'
#' Supported \code{type} values:
#' \itemize{
#'   \item \code{"mean"}: one-sample mean (z or t)
#'   \item \code{"variance"}: one-sample variance (chi-square)
#'   \item \code{"proportion"}: one-sample proportion (z with UMA denominator
#'     \code{sqrt(p_hat*(1-p_hat)/n)}, or exact binomial when
#'     \code{exact_binomial = TRUE})
#'   \item \code{"poisson"}: one-sample Poisson parameter lambda (z)
#'   \item \code{"diff_means"}: difference of two means (z, pooled t, UMA Welch
#'     t, or paired differences when \code{paired = TRUE})
#'   \item \code{"ratio_var"}: ratio of two variances (F)
#'   \item \code{"diff_prop"}: difference of two proportions (z)
#' }
#'
#' @section Theory & Exam Note:
#' Universal decision rule: reject H0 (accept Ha) iff test statistic falls in
#' the rejection region iff p-value <= alpha. Corollary: the p-value is the
#' minimum significance level alpha for which H0 can be rejected.
#'
#' @param type Test type (see Details)
#' @param alpha Significance level in (0, 1) (default is \code{0.05})
#' @param alternative Alternative hypothesis: \code{"two.sided"} (or \code{"!="}),
#' \code{"less"} (or \code{"<"}), or \code{"greater"} (or \code{">"})
#' @param null_value Null hypothesis value (required for one-sample tests;
#' defaults to \code{0} for differences and \code{1} for \code{"ratio_var"})
#' @param x1,x2 Optional raw data vectors (for 0/1 raw data in proportion tests,
#' proportions are computed automatically)
#' @param ni1,ni2 Optional integer frequency vectors matching \code{x1}, \code{x2}
#' @param mean1,mean2 Sample means (if raw data not given)
#' @param n1,n2 Sample sizes (if raw data not given)
#' @param sigma1,sigma2 Known population standard deviations (optional)
#' @param s1,s2 Sample quasi-standard deviations (optional)
#' @param s1_sq,s2_sq Sample quasi-variances (optional)
#' @param p1,p2 Sample proportions in [0, 1] (optional)
#' @param succ1,succ2 Success counts (optional)
#' @param s_biased Logical; \code{TRUE} if given sample SDs/variances divide by
#' \code{n} instead of \code{n - 1} (default is \code{FALSE})
#' @param equal_var Logical or \code{NULL} for small-sample \code{"diff_means"}
#' @param paired Logical; \code{TRUE} for paired data \code{d = x1 - x2}
#' @param exact_binomial Logical; \code{TRUE} for exact Binomial test on
#' \code{X ~ B(n, p0)}
#' @param N Finite population size for one-sample mean test (default is \code{Inf})
#' @param round_welch_df Logical; whether to round Welch df (default is \code{FALSE})
#' @return A list with \code{test}, \code{statistic}, \code{df}, \code{critical},
#' \code{p_value}, \code{min_alpha}, \code{reject}, \code{decision}, \code{ci},
#' \code{one_sided_bound}, \code{equal_var}, and \code{f_ratio}
#' @examples
#' # Class exercise (25-11-1): coin flip 15/20, Ha: p > 0.5 (exact binomial)
#' pipsa_hypothesis_test("proportion",
#'   alpha = 0.05, alternative = "greater",
#'   null_value = 0.5, n1 = 20, succ1 = 15,
#'   exact_binomial = TRUE
#' )$p_value
#'
#' # Class exercise (25-11-2): normal sample n = 25, Ha: mu != 2
#' x <- c(
#'   2.2, 2.66, 2.74, 3.41, 2.46, 2.96, 3.34, 2.16, 2.46, 2.71,
#'   2.04, 3.74, 3.24, 3.92, 2.38, 2.82, 2.2, 2.42, 2.82, 2.84,
#'   4.22, 3.64, 1.77, 3.44, 1.53
#' )
#' pipsa_hypothesis_test("mean",
#'   alpha = 0.05, alternative = "!=",
#'   null_value = 2, x1 = x
#' )$decision
#' @export
pipsa_hypothesis_test <- function(type, alpha = 0.05,
                                  alternative = "two.sided",
                                  null_value = NULL,
                                  x1 = NULL, x2 = NULL,
                                  ni1 = NULL, ni2 = NULL,
                                  mean1 = NULL, mean2 = NULL,
                                  n1 = NULL, n2 = NULL,
                                  sigma1 = NULL, sigma2 = NULL,
                                  s1 = NULL, s2 = NULL,
                                  s1_sq = NULL, s2_sq = NULL,
                                  p1 = NULL, p2 = NULL,
                                  succ1 = NULL, succ2 = NULL,
                                  s_biased = FALSE, equal_var = NULL,
                                  paired = FALSE, exact_binomial = FALSE,
                                  N = Inf, round_welch_df = FALSE) {
  type <- match.arg(type, c(
    "mean", "variance", "proportion", "poisson",
    "diff_means", "ratio_var", "diff_prop"
  ))
  if (!is.numeric(alpha) || length(alpha) != 1 || alpha <= 0 || alpha >= 1) {
    stop("'alpha' must be a single number in (0, 1)")
  }
  alt <- switch(alternative,
    "!=" = "two.sided",
    "two.sided" = "two.sided",
    "<" = "less",
    "less" = "less",
    ">" = "greater",
    "greater" = "greater",
    stop("'alternative' must be 'two.sided' ('!='), 'less' ('<'), or 'greater' ('>')")
  )

  if (paired) {
    if (is.null(x1) || is.null(x2) || length(x1) != length(x2)) {
      stop("'paired = TRUE' requires numeric 'x1' and 'x2' of equal length")
    }
    if (anyNA(x1) || anyNA(x2) || !all(is.finite(x1)) || !all(is.finite(x2))) {
      stop("'x1' and 'x2' must contain finite numbers without NA")
    }
    x1 <- x1 - x2
    x2 <- NULL
    type <- "mean"
    if (is.null(null_value)) null_value <- 0
  }

  if (!is.null(ni1)) x1 <- rep(x1, ni1)
  if (!is.null(ni2)) x2 <- rep(x2, ni2)

  if (!is.null(x1)) {
    if (anyNA(x1) || !all(is.finite(x1))) stop("'x1' must contain finite numbers without NA")
    n1 <- length(x1)
    if (type %in% c("proportion", "diff_prop")) {
      if (!all(x1 %in% c(0, 1))) stop("raw 'x1' for proportion test must contain only 0 and 1")
      succ1 <- sum(x1)
      p1 <- mean(x1)
    } else {
      mean1 <- mean(x1)
      s1 <- sd(x1)
      s1_sq <- var(x1)
    }
  }
  if (!is.null(x2)) {
    if (anyNA(x2) || !all(is.finite(x2))) stop("'x2' must contain finite numbers without NA")
    n2 <- length(x2)
    if (type == "diff_prop") {
      if (!all(x2 %in% c(0, 1))) stop("raw 'x2' for proportion test must contain only 0 and 1")
      succ2 <- sum(x2)
      p2 <- mean(x2)
    } else {
      mean2 <- mean(x2)
      s2 <- sd(x2)
      s2_sq <- var(x2)
    }
  }

  if (is.null(s1) && !is.null(s1_sq)) s1 <- sqrt(s1_sq)
  if (is.null(s2) && !is.null(s2_sq)) s2 <- sqrt(s2_sq)
  if (is.null(s1_sq) && !is.null(s1)) s1_sq <- s1^2
  if (is.null(s2_sq) && !is.null(s2)) s2_sq <- s2^2

  if (is.null(p1) && !is.null(succ1)) {
    if (is.null(n1) || succ1 < 0 || succ1 > n1) stop("'succ1' must be in [0, n1]")
    p1 <- succ1 / n1
  }
  if (is.null(p2) && !is.null(succ2)) {
    if (is.null(n2) || succ2 < 0 || succ2 > n2) stop("'succ2' must be in [0, n2]")
    p2 <- succ2 / n2
  }
  if (s_biased) {
    if (is.null(x1) && !is.null(s1)) {
      if (is.null(n1) || n1 < 2) stop("'n1' must be >= 2 when 's_biased = TRUE'")
      s1 <- s1 * sqrt(n1 / (n1 - 1))
      s1_sq <- s1^2
    }
    if (is.null(x2) && !is.null(s2)) {
      if (is.null(n2) || n2 < 2) stop("'n2' must be >= 2 when 's_biased = TRUE'")
      s2 <- s2 * sqrt(n2 / (n2 - 1))
      s2_sq <- s2^2
    }
  }

  if (is.null(null_value)) {
    null_value <- switch(type,
      ratio_var = 1,
      diff_means = 0,
      diff_prop = 0,
      stop("missing 'null_value' (H0 value) for type = '", type, "'")
    )
  }
  if (is.null(n1) || n1 < 1) stop("'n1' (or 'x1') must be provided with n1 >= 1")
  if (is.finite(N) && n1 > N) stop("'n1' cannot exceed finite population size 'N'")

  decide <- function(stat, qf_fn, pf_fn, symmetric = TRUE) {
    if (alt == "two.sided" && symmetric) {
      c_val <- qf_fn(1 - alpha / 2)
      pval <- 2 * (1 - pf_fn(abs(stat)))
      rej <- abs(stat) >= c_val
    } else if (alt == "two.sided" && !symmetric) {
      c_lo <- qf_fn(alpha / 2)
      c_hi <- qf_fn(1 - alpha / 2)
      pval <- min(1, 2 * min(pf_fn(stat), 1 - pf_fn(stat)))
      rej <- stat <= c_lo || stat >= c_hi
      c_val <- c(c_lo, c_hi)
    } else if (alt == "less") {
      c_val <- qf_fn(alpha)
      pval <- pf_fn(stat)
      rej <- stat <= c_val
    } else {
      c_val <- qf_fn(1 - alpha)
      pval <- 1 - pf_fn(stat)
      rej <- stat >= c_val
    }
    list(crit = c_val, pval = pval, reject = rej)
  }

  sym_ci <- function(est, se, qf_fn) {
    two <- c(
      lower = est - qf_fn(1 - alpha / 2) * se,
      upper = est + qf_fn(1 - alpha / 2) * se
    )
    one <- if (alt == "less") {
      c(lower = -Inf, upper = est + qf_fn(1 - alpha) * se)
    } else if (alt == "greater") {
      c(lower = est - qf_fn(1 - alpha) * se, upper = Inf)
    } else {
      two
    }
    list(two = two, one = one)
  }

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
  fpc <- if (is.finite(N)) sqrt((N - n1) / (N - 1)) else 1

  if (type == "mean") {
    if (is.null(mean1)) stop("provide 'mean1' or 'x1'")
    if (!is.null(sigma1)) {
      if (sigma1 <= 0) stop("'sigma1' must be positive")
      se <- (sigma1 / sqrt(n1)) * fpc
      stat <- (mean1 - null_value) / se
      ev <- decide(stat, qnorm, pnorm, symmetric = TRUE)
      ci_obj <- sym_ci(mean1, se, qnorm)
      name <- "Mean (z, known sigma)"
    } else {
      if (is.null(s1) || s1 <= 0 || n1 < 2) stop("need positive 's1' and 'n1' >= 2")
      se <- (s1 / sqrt(n1)) * fpc
      stat <- (mean1 - null_value) / se
      if (n1 > 30) {
        ev <- decide(stat, qnorm, pnorm, symmetric = TRUE)
        ci_obj <- sym_ci(mean1, se, qnorm)
        name <- "Mean (z, unknown sigma, n > 30)"
      } else {
        df <- n1 - 1
        qf_t <- function(q) qt(q, df)
        pf_t <- function(v) pt(v, df)
        ev <- decide(stat, qf_t, pf_t, symmetric = TRUE)
        ci_obj <- sym_ci(mean1, se, qf_t)
        name <- paste0("Mean (t, df = ", df, ")")
      }
    }
  } else if (type == "variance") {
    if (null_value <= 0) stop("'null_value' (sigma0^2) must be positive")
    if (n1 < 2 || is.null(s1_sq) || s1_sq < 0) stop("need 'n1' >= 2 and 's1_sq' >= 0")
    df <- n1 - 1
    stat <- df * s1_sq / null_value
    qf_c <- function(q) qchisq(q, df)
    pf_c <- function(v) pchisq(v, df)
    ev <- decide(stat, qf_c, pf_c, symmetric = FALSE)
    ci_obj <- skew_ci(df * s1_sq, qf_c)
    name <- paste0("Variance (chi-square, df = ", df, ")")
  } else if (type == "proportion") {
    if (is.null(p1) || p1 < 0 || p1 > 1) stop("'p1' must be in [0, 1]")
    if (null_value <= 0 || null_value >= 1) stop("'null_value' (p0) must be in (0, 1)")
    ci_obj <- sym_ci(p1, sqrt(p1 * (1 - p1) / n1), qnorm)
    if (exact_binomial) {
      k_obs <- if (!is.null(succ1)) succ1 else round(p1 * n1)
      stat <- k_obs
      if (alt == "less") {
        pval <- pbinom(k_obs, n1, null_value)
        c_lo <- qbinom(alpha, n1, null_value)
        if (pbinom(c_lo, n1, null_value) > alpha) c_lo <- c_lo - 1
        crit <- c_lo
      } else if (alt == "greater") {
        pval <- 1 - pbinom(k_obs - 1, n1, null_value)
        crit <- qbinom(1 - alpha, n1, null_value) + 1
      } else {
        pval <- min(1, 2 * min(
          pbinom(k_obs, n1, null_value),
          1 - pbinom(k_obs - 1, n1, null_value)
        ))
        c_lo <- qbinom(alpha / 2, n1, null_value)
        if (pbinom(c_lo, n1, null_value) > alpha / 2) c_lo <- c_lo - 1
        c_hi <- qbinom(1 - alpha / 2, n1, null_value) + 1
        crit <- c(c_lo, c_hi)
      }
      ev <- list(crit = crit, pval = pval, reject = pval <= alpha)
      name <- paste0("Exact Binomial B(", n1, ", ", null_value, ")")
    } else {
      se <- sqrt(p1 * (1 - p1) / n1)
      if (se == 0) se <- sqrt(null_value * (1 - null_value) / n1)
      stat <- (p1 - null_value) / se
      ev <- decide(stat, qnorm, pnorm, symmetric = TRUE)
      name <- "Proportion (z, UMA denominator)"
    }
  } else if (type == "poisson") {
    if (is.null(mean1) || mean1 < 0 || null_value <= 0) {
      stop("need 'mean1' >= 0 and 'null_value' > 0")
    }
    se <- sqrt(mean1 / n1)
    if (se == 0) se <- sqrt(null_value / n1)
    stat <- (mean1 - null_value) / se
    ev <- decide(stat, qnorm, pnorm, symmetric = TRUE)
    ci_obj <- sym_ci(mean1, sqrt(mean1 / n1), qnorm)
    name <- "Poisson parameter lambda (z)"
  } else if (type == "diff_means") {
    if (is.null(n2) || n2 < 1 || is.null(mean1) || is.null(mean2)) {
      stop("need both samples for 'diff_means'")
    }
    est <- mean1 - mean2
    d <- est - null_value
    if (!is.null(sigma1) && !is.null(sigma2)) {
      if (sigma1 <= 0 || sigma2 <= 0) stop("'sigma1' and 'sigma2' must be positive")
      se <- sqrt(sigma1^2 / n1 + sigma2^2 / n2)
      stat <- d / se
      ev <- decide(stat, qnorm, pnorm, symmetric = TRUE)
      ci_obj <- sym_ci(est, se, qnorm)
      name <- "Difference of means (z, known sigmas)"
    } else {
      if (is.null(s1_sq) || is.null(s2_sq) || n1 < 2 || n2 < 2) {
        stop("need both sample variances and n1, n2 >= 2")
      }
      if (n1 + n2 > 30) {
        se <- sqrt(s1_sq / n1 + s2_sq / n2)
        stat <- d / se
        ev <- decide(stat, qnorm, pnorm, symmetric = TRUE)
        ci_obj <- sym_ci(est, se, qnorm)
        name <- "Difference of means (z, n1 + n2 > 30)"
      } else {
        f_ratio <- s1_sq / s2_sq
        if (is.null(equal_var)) {
          equal_var <- f_ratio >= qf(alpha / 2, n1 - 1, n2 - 1) &&
            f_ratio <= qf(1 - alpha / 2, n1 - 1, n2 - 1)
        }
        if (equal_var) {
          sp <- sqrt(((n1 - 1) * s1_sq + (n2 - 1) * s2_sq) / (n1 + n2 - 2))
          se <- sp * sqrt(1 / n1 + 1 / n2)
          df <- n1 + n2 - 2
          stat <- d / se
          qf_t <- function(q) qt(q, df)
          pf_t <- function(v) pt(v, df)
          ev <- decide(stat, qf_t, pf_t, symmetric = TRUE)
          ci_obj <- sym_ci(est, se, qf_t)
          name <- paste0("Difference of means (pooled t, df = ", df, ")")
        } else {
          v1 <- s1_sq / n1
          v2 <- s2_sq / n2
          f_val <- (v1 + v2)^2 / (v1^2 / (n1 + 1) + v2^2 / (n2 + 1)) - 2
          df <- if (round_welch_df) max(1, round(f_val)) else f_val
          se <- sqrt(v1 + v2)
          stat <- d / se
          qf_t <- function(q) qt(q, df)
          pf_t <- function(v) pt(v, df)
          ev <- decide(stat, qf_t, pf_t, symmetric = TRUE)
          ci_obj <- sym_ci(est, se, qf_t)
          name <- paste0("Difference of means (Welch UMA t, f = ", round(df, 4), ")")
        }
      }
    }
  } else if (type == "ratio_var") {
    if (null_value <= 0) stop("'null_value' must be positive for 'ratio_var'")
    if (is.null(n2) || n1 < 2 || n2 < 2 || is.null(s1_sq) || is.null(s2_sq) ||
      s1_sq <= 0 || s2_sq <= 0) {
      stop("'ratio_var' needs n1, n2 >= 2 and positive variances")
    }
    f_ratio <- s1_sq / s2_sq
    stat <- f_ratio / null_value
    df <- c(n1 - 1, n2 - 1)
    qf_f <- function(q) qf(q, df[1], df[2])
    pf_f <- function(v) pf(v, df[1], df[2])
    ev <- decide(stat, qf_f, pf_f, symmetric = FALSE)
    ci_obj <- skew_ci(f_ratio, qf_f)
    name <- paste0("Ratio of variances (F, df = ", df[1], ", ", df[2], ")")
  } else {
    if (is.null(n2) || n2 < 1 || is.null(p1) || is.null(p2)) {
      stop("'diff_prop' needs n1, n2, p1, p2")
    }
    if (p1 < 0 || p1 > 1 || p2 < 0 || p2 > 1) stop("'p1' and 'p2' must be in [0, 1]")
    se <- sqrt(p1 * (1 - p1) / n1 + p2 * (1 - p2) / n2)
    if (se <= 0) stop("standard error is 0")
    stat <- (p1 - p2 - null_value) / se
    ev <- decide(stat, qnorm, pnorm, symmetric = TRUE)
    ci_obj <- sym_ci(p1 - p2, se, qnorm)
    name <- "Difference of proportions (z, UMA unpooled SE)"
  }

  decision <- if (ev$reject) "REJECT H0 (accept Ha)" else "ACCEPT H0 (no evidence for Ha)"
  list(
    test = if (paired) paste(name, "[paired]") else name,
    statistic = stat,
    df = df,
    critical = ev$crit,
    p_value = ev$pval,
    min_alpha = ev$pval,
    reject = ev$reject,
    decision = decision,
    ci = ci_obj$two,
    one_sided_bound = ci_obj$one,
    equal_var = equal_var,
    f_ratio = f_ratio
  )
}

#' Chi-square test of independence or homogeneity
#'
#' Performs Pearson's chi-square test on a two-way contingency table of
#' observed counts without Yates' continuity correction (\code{correct = FALSE}),
#' matching the UMA course formula.
#'
#' @section Theory & Exam Note:
#' Under H0 (independence/homogeneity), e_ij = o_i. * o_.j / n and
#' chi2 = sum((o_ij - e_ij)^2 / e_ij) = sum(o_ij^2 / e_ij) - n ~ Chi-square((k-1)(m-1)).
#' Always disable Yates' correction on 2x2 tables and check that e_ij >= 5.
#'
#' @param tab Matrix or table (at least 2x2) of observed non-negative counts
#' @param alpha Significance level in (0, 1) (default is \code{0.05})
#' @return A list with \code{statistic}, \code{df}, \code{critical},
#' \code{p_value}, \code{reject}, \code{decision}, and \code{expected}
#' @examples
#' # Feb 2025 exam (Ex 5): gender vs product preference
#' tab <- matrix(c(50, 72, 62, 50), nrow = 2, byrow = TRUE)
#' pipsa_chisq_independence(tab, alpha = 0.05)
#' @export
pipsa_chisq_independence <- function(tab, alpha = 0.05) {
  if (!is.numeric(alpha) || length(alpha) != 1 || alpha <= 0 || alpha >= 1) {
    stop("'alpha' must be a single number in (0, 1)")
  }
  o <- as.matrix(tab)
  if (!is.numeric(o) || anyNA(o) || any(o < 0)) {
    stop("'tab' must contain non-negative finite numbers")
  }
  if (min(dim(o)) < 2) stop("'tab' must have at least 2 rows and 2 columns")
  if (any(rowSums(o) == 0) || any(colSums(o) == 0)) {
    stop("'tab' has a row or column with total 0")
  }
  if (any(o != round(o))) {
    warning("non-integer counts detected; make sure you passed counts, not proportions")
  }

  cs <- suppressWarnings(chisq.test(o, correct = FALSE))
  e <- cs$expected
  if (any(e < 5)) warning("some expected frequencies e_ij are < 5")

  stat <- unname(cs$statistic)
  df <- unname(cs$parameter)
  crit <- qchisq(1 - alpha, df)
  pval <- cs$p.value
  rej <- stat >= crit

  list(
    statistic = stat,
    df = df,
    critical = crit,
    p_value = pval,
    reject = rej,
    decision = if (rej) {
      "REJECT H0 (dependent / not homogeneous)"
    } else {
      "ACCEPT H0 (independent / homogeneous)"
    },
    expected = e
  )
}

#' Chi-square goodness-of-fit test
#'
#' Tests whether observed class frequencies follow a proposed distribution
#' (\code{"uniform"}, \code{"poisson"}, \code{"binomial"}, \code{"normal"}, or
#' custom \code{expected} / \code{probs}). Automatically estimates unspecified
#' parameters, merges adjacent classes while any expected frequency is below 5,
#' and computes the p-value with \code{df = k - m - 1} degrees of freedom.
#'
#' @section Theory & Exam Note:
#' Unlike base R's chisq.test() (which always uses k - 1 df), the course uses
#' df = k - m - 1 where k is the number of classes AFTER merging any e_i < 5
#' and m is the number of parameters estimated from the sample (Poisson/Binomial:
#' m = 1; Normal estimating mean and quasi-sd S: m = 2).
#'
#' @param observed Numeric vector of observed absolute frequencies (length >= 2)
#' @param alpha Significance level in (0, 1) (default is \code{0.05})
#' @param expected Optional vector of expected frequencies summing to
#' \code{sum(observed)}
#' @param probs Optional vector of class probabilities summing to 1
#' @param dist Distribution name: \code{"uniform"}, \code{"poisson"},
#' \code{"binomial"}, or \code{"normal"}
#' @param values Class values for \code{"poisson"} or \code{"binomial"}
#' @param breaks Class limits (length \code{k + 1}) for \code{"normal"} or
#' grouped \code{"uniform"}
#' @param binomial_size Number of trials N for \code{"binomial"} (defaults to
#' \code{max(values)})
#' @param params Optional named numeric vector of known parameters (e.g.
#' \code{c(lambda = 1.2)}, \code{c(mean = 50, sd = 10)})
#' @param m Number of externally estimated parameters (only used with
#' \code{expected} or \code{probs}; counted automatically with \code{dist})
#' @param merge_rule Neighbor selection when merging an interior class with
#' \code{e_i < 5}: \code{"smaller"} (default) or \code{"right"}
#' @return A list with \code{statistic}, \code{df}, \code{m_estimated},
#' \code{critical}, \code{p_value}, \code{reject}, \code{decision}, and
#' \code{table}
#' @examples
#' # Slides example: Geiger counter alpha particles fitted to Poisson
#' pipsa_chisq_gof(c(200, 220, 150, 68, 25, 10, 4), dist = "poisson", values = 0:6)
#' @export
pipsa_chisq_gof <- function(observed, alpha = 0.05, expected = NULL,
                            probs = NULL, dist = NULL, values = NULL, breaks = NULL, binomial_size = NULL,
                            params = NULL, m = 0,
                            merge_rule = c("smaller", "right")) {
  merge_rule <- match.arg(merge_rule)
  if (!is.numeric(alpha) || length(alpha) != 1 || alpha <= 0 || alpha >= 1) {
    stop("'alpha' must be a single number in (0, 1)")
  }
  o <- as.numeric(observed)
  if (length(o) < 2 || anyNA(o) || any(o < 0) || sum(o) <= 0) {
    stop("'observed' must have at least 2 non-negative finite frequencies")
  }

  n <- sum(o)
  k <- length(o)
  m_user <- m
  m_est <- 0
  labels <- if (!is.null(names(observed))) names(observed) else paste0("C", seq_len(k))

  if (!is.null(expected)) {
    e <- as.numeric(expected)
    if (length(e) != k || anyNA(e) || any(e <= 0)) {
      stop("'expected' must have length(observed) positive values")
    }
    if (abs(sum(e) - n) > 1e-6 * max(1, n)) {
      stop("'expected' frequencies must add up to sum(observed) = ", n)
    }
    m_est <- m_user
  } else if (!is.null(probs)) {
    p <- as.numeric(probs)
    if (length(p) != k || anyNA(p) || any(p <= 0)) {
      stop("'probs' must have length(observed) positive probabilities")
    }
    if (abs(sum(p) - 1) > 1e-6) {
      stop("'probs' must add up to 1 (got ", sum(p), "; did you pass percentages?)")
    }
    e <- n * p
    m_est <- m_user
  } else {
    if (is.null(dist)) {
      stop("provide 'expected', 'probs', or 'dist' ('uniform', 'poisson', 'binomial', 'normal')")
    }
    if (m_user > 0) {
      warning("'m' is counted automatically when 'dist' is provided; ignoring manual m = ", m_user)
    }
    dist <- tolower(dist)

    if (dist == "uniform") {
      if (!is.null(breaks)) {
        if (length(breaks) != k + 1 || any(!is.finite(breaks)) || any(diff(breaks) <= 0)) {
          stop("'breaks' must be k + 1 strictly increasing finite numbers")
        }
        p <- diff(breaks) / (breaks[k + 1] - breaks[1])
        labels <- paste0("[", breaks[-(k + 1)], ",", breaks[-1], ")")
      } else {
        p <- rep(1 / k, k)
      }
    } else if (dist == "poisson") {
      if (is.null(values) || length(values) != k || any(diff(values) <= 0) || any(values < 0)) {
        stop("'poisson' requires k strictly increasing non-negative 'values'")
      }
      est_lambda <- is.null(params) || is.na(params["lambda"])
      lam <- if (est_lambda) sum(values * o) / n else params[["lambda"]]
      if (est_lambda) m_est <- m_est + 1
      if (lam <= 0) stop("'lambda' must be positive")
      p <- dpois(values, lam)
      p[1] <- ppois(values[1], lam)
      p[k] <- 1 - ppois(values[k] - 1, lam)
      if (values[1] > 0) message("Note: first class absorbs lower tail P(X <= ", values[1], ")")
      labels <- as.character(values)
      if (values[1] > 0) labels[1] <- paste0("<=", values[1])
      labels[k] <- paste0(">=", values[k])
    } else if (dist == "binomial") {
      if (is.null(values) || length(values) != k || any(diff(values) <= 0) || any(values < 0)) {
        stop("'binomial' requires k strictly increasing non-negative 'values'")
      }
      sz <- if (!is.null(binomial_size)) binomial_size else max(values)
      if (sz < max(values)) stop("'binomial_size' must be >= max(values)")
      est_p <- is.null(params) || is.na(params["p"])
      bp <- if (est_p) sum(values * o) / (n * sz) else params[["p"]]
      if (est_p) m_est <- m_est + 1
      if (bp <= 0 || bp >= 1) stop("estimated/given 'p' must be in (0, 1)")
      p <- dbinom(values, sz, bp)
      p[1] <- pbinom(values[1], sz, bp)
      p[k] <- 1 - pbinom(values[k] - 1, sz, bp)
      if (values[1] > 0) message("Note: first class absorbs lower tail P(X <= ", values[1], ")")
      labels <- as.character(values)
      if (values[1] > 0) labels[1] <- paste0("<=", values[1])
      labels[k] <- paste0(">=", values[k])
    } else if (dist == "normal") {
      if (is.null(breaks) || length(breaks) != k + 1 || any(!is.finite(breaks)) || any(diff(breaks) <= 0)) {
        stop("'normal' requires k + 1 strictly increasing finite 'breaks'")
      }
      mids <- (breaks[-1] + breaks[-(k + 1)]) / 2
      est_mu <- is.null(params) || is.na(params["mean"])
      mu <- if (est_mu) sum(mids * o) / n else params[["mean"]]
      if (est_mu) m_est <- m_est + 1

      est_sd <- is.null(params) || is.na(params["sd"])
      sg <- if (est_sd) sqrt(sum(o * (mids - mu)^2) / (n - 1)) else params[["sd"]]
      if (est_sd) m_est <- m_est + 1
      if (sg <= 0) stop("normal 'sd' must be positive")

      p <- diff(c(0, pnorm(breaks[2:k], mu, sg), 1))
      labels <- paste0("[", breaks[-(k + 1)], ",", breaks[-1], ")")
    } else {
      stop("'dist' must be 'uniform', 'poisson', 'binomial', or 'normal'")
    }
    e <- n * p
  }

  # Merge adjacent classes until all expected frequencies satisfy e_i >= 5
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

  df <- length(o) - m_est - 1
  if (df < 1) stop("not enough classes after merging (df = ", df, " < 1)")

  stat <- sum((o - e)^2 / e)
  crit <- qchisq(1 - alpha, df)
  pval <- 1 - pchisq(stat, df)
  rej <- stat >= crit

  tbl <- rbind(observed = o, expected = e)
  colnames(tbl) <- labels

  list(
    statistic = stat,
    df = df,
    m_estimated = m_est,
    critical = crit,
    p_value = pval,
    reject = rej,
    decision = if (rej) {
      "REJECT H0 (does NOT follow distribution)"
    } else {
      "ACCEPT H0 (consistent with distribution)"
    },
    table = tbl
  )
}
