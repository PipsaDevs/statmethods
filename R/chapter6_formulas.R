# ==============================================================================
# CHAPTER 6: STATISTICAL INFERENCE — THEORY & EXAM NOTES (WIP)
# Move each note block into the @section Theory & Exam Note: of its function
# as Chapter 6 functions are implemented.
# ==============================================================================

# --- 1. POINT ESTIMATION & SAMPLING DISTRIBUTIONS -----------------------------
# - Unbiased, minimum-variance point estimators: sample mean Xbar estimates mu,
#   sample quasi-variance S^2 estimates sigma^2, and sample proportion p_hat
#   estimates p.
# - R trap: var(x) ALREADY computes the sample quasi-variance S^2 (divides by
#   n - 1). If an exercise gives biased sample variance s_n^2 (divides by n),
#   convert via S^2 = (n / (n - 1)) * s_n^2.
# - Sampling pivots from N(mu, sigma):
#   * Xbar ~ N(mu, sigma / sqrt(n)) when sigma is known (or n > 30 with S).
#   * (Xbar - mu) / (S / sqrt(n)) ~ t_(n - 1) when sigma is unknown & n <= 30.
#   * (n - 1) * S^2 / sigma^2 ~ Chi-square(n - 1) for sample quasi-variance.
#   * Finite population N (without replacement): multiply SE by sqrt((N-n)/(N-1)).
#   * Large-sample proportion: p_hat ~ N(p, sqrt(p*(1 - p) / n)).

# --- 2. SAMPLING MODEL FAMILY (CHI-SQUARE, T-STUDENT, F-SNEDECOR) -------------
# - All three derive from independent Z_i ~ N(0, 1):
#   * Chi-square(n) = Z_1^2 + ... + Z_n^2 (>= 0, additive, mean = n, var = 2n).
#   * T(n) = Z / sqrt(Chi-square(n) / n) (symmetric at 0, approaches N(0, 1)
#     for n > 30; var = n / (n - 2) for n > 2).
#   * F(m, n) = (Chi-square(m) / m) / (Chi-square(n) / n) (right-skewed, >= 0).
#     Reciprocal table identity: F(m, n) = 1 / F(n, m), so
#     f_(m, n), p = 1 / f_(n, m), 1 - p.

# --- 3. CONFIDENCE INTERVALS (ANNEX A) & SAMPLE SIZE --------------------------
# - Confidence level = 1 - alpha (prob. interval contains theta);
#   significance level = alpha (risk of error).
# - Duality CI <-> two-sided Hypothesis Test: at level alpha, reject H0 iff the
#   null value theta_0 falls OUTSIDE the (1 - alpha) two-sided CI (reference
#   value is 0 for mu1 - mu2 or p1 - p2, and 1 for sigma1^2 / sigma2^2).
# - Two-sample small-n different variances (Welch UMA convention):
#   df = (v1 + v2)^2 / (v1^2 / (n1 + 1) + v2^2 / (n2 + 1)) - 2 with v_i = s_i^2/n_i.
#   Do NOT rely on base R's t.test() here, which uses (n_i - 1) and no -2.
# - Minimum sample size n: solve E = z_(alpha/2) * SE and ALWAYS round up with
#   ceiling(). For proportions with unknown p, use worst-case p = 0.5.

# --- 4. PARAMETRIC HYPOTHESIS TESTS (ANNEX B) ---------------------------------
# - Universal decision rule: reject H0 (accept Ha) iff test statistic falls in
#   the rejection region R iff p-value <= alpha.
# - Corollary: the p-value is the minimum significance level alpha for which H0
#   can be rejected.
# - UMA proportion Z-test uses sqrt(p_hat * (1 - p_hat) / n) in the denominator
#   (matching the CI table); for small samples (n <= 30), use exact Binomial
#   X ~ B(n, p0).
# - Paired data (before/after on same individuals): reduce to a 1-sample test
#   on the differences d_i = x1_i - x2_i.

# --- 5. NON-PARAMETRIC CHI-SQUARE TESTS (GOF, INDEPENDENCE, HOMOGENEITY) ------
# - Algebraic shortcut (since sum(o_i) = sum(e_i) = n):
#   chi2 = sum((o_i - e_i)^2 / e_i) = sum(o_i^2 / e_i) - n.
# - Goodness of Fit: e_i = n * p_i. If any e_i < 5, merge with adjacent classes
#   until all e_i >= 5. Degrees of freedom: df = k - m - 1, where k is the number
#   of classes AFTER merging and m is the number of parameters estimated from the
#   sample (Poisson/Binomial: m = 1; Normal estimating mean & quasi-sd S: m = 2).
#   Note: base R's chisq.test() does NOT subtract m from df.
# - Independence / Homogeneity (k x m contingency table): e_ij = o_i. * o_.j / n,
#   df = (k - 1) * (m - 1), check e_ij > 5. ALWAYS pass correct = FALSE in
#   chisq.test() to disable Yates' continuity correction on 2x2 tables.


### CHAPTER 6A: POINT ESTIMATION, SAMPLING DISTRIBUTIONS & SAMPLE SIZE

#' Point estimators
#'
#' Unbiased point estimators (mean, quasi-variance s^2, proportion).
#'
#' @section Theory & Exam Note:
#' R's var(raw) ALREADY divides by n - 1 (quasi-variance). Do NOT rescale it!
#'
#' @param x Raw vector or values.
#' @param ni Integer counts.
#' @param prop_cond E.g. function(v.
#' @return List($n, $mean, $quasivariance, $quasisd, $var_biased, $proportion).
#' @examples
#' pipsa_point_estimators(0:5, ni = c(10, 8, 12, 9, 7, 3), prop_cond = function(v) v >= 2)
#' @export
pipsa_point_estimators <- function(x, ni = NULL, prop_cond = NULL) {
  # ---- [1. GUARDS & INPUTS] ----
  if (anyNA(x) || !all(is.finite(x))) stop("x must be finite numeric with no NA")
  if (!is.null(ni)) {
    if (length(ni) != length(x) || anyNA(ni) || any(ni < 0) || any(ni != round(ni))) {
      stop("ni must be non-negative integers with the same length as x")
    }
    raw <- rep(x, ni)
  } else {
    raw <- x
  }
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
#' @param mu Parameter `mu` (see Details).
#' @param n Sample size (positive integer).
#' @param a Lower bound or first parameter.
#' @param b Upper bound or second parameter.
#' @param sigma Parameter `sigma` (see Details).
#' @param sigma_sq Parameter `sigma_sq` (see Details).
#' @param s Or sigma_sq / s_sq.
#' @param s_sq Parameter `s_sq` (see Details).
#' @param s_biased Logical; `TRUE` if given sample SDs/variances divide by `n` instead of `n - 1`.
#' @param N Finite pop.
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
  fpc <- if (is.finite(N)) sqrt((N - n) / (N - 1)) else 1

  if (!is.null(sigma)) {
    se <- (sigma / sqrt(n)) * fpc
    prob <- pnorm(b, mu, se) - pnorm(a, mu, se)
    dist <- "Normal (known sigma)"
  } else if (n > 30) {
    se <- (s / sqrt(n)) * fpc
    prob <- pnorm(b, mu, se) - pnorm(a, mu, se)
    dist <- "Normal (unknown sigma, n > 30)"
  } else {
    se <- (s / sqrt(n)) * fpc
    pa <- if (is.infinite(a)) 0 else pt((a - mu) / se, df = n - 1)
    pb <- if (is.infinite(b)) 1 else pt((b - mu) / se, df = n - 1)
    prob <- pb - pa
    dist <- paste0("t(", n - 1, ")")
  }

  # ---- [3. OUTPUT] ----
  list(dist = dist, se = se, prob = prob)
}

#' Sampling variance probability
#'
#' Probability for sample variance S^2: P(s2_low <= S^2 <= s2_high).
#'
#' @section Theory & Exam Note:
#' Quasi-variance S^2: (n - 1) * S^2 / sigma^2 ~ Chi-square(n - 1).
#' Biased variance S_n^2 (s_biased = TRUE): n * S_n^2 / sigma^2 ~ Chi-square(n - 1).
#' Pass sigma_sq (variance) OR sigma (SD). Alias sigma2 also accepted for variance.
#'
#' @param sigma_sq Or sigma / sigma2.
#' @param n >= 2.
#' @param s2_low Parameter `s2_low` (see Details).
#' @param s2_high Parameter `s2_high` (see Details).
#' @param sigma Parameter `sigma` (see Details).
#' @param sigma2 Alias for `sigma_sq` (known population variance).
#' @param s_biased Logical; `TRUE` if given sample SDs/variances divide by `n` instead of `n - 1`.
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
#' n0 = (z_(alpha/2) * sigma / E)^2; finite pop: N * n0 / (N - 1 + n0). Always ceiling().
#'
#' @param E > 0.
#' @param alpha Or conf = 0.95.
#' @param sigma > 0.
#' @param N Population size (for finite population correction, default `Inf`).
#' @param current_n Parameter `current_n` (see Details).
#' @param conf 0.95).
#' @return List($n_exact, $n_required, $additional_needed).
#' @examples
#' pipsa_sample_size_mean(E = 1.2, conf = 0.95, sigma = 10, current_n = 144)
#' @export
pipsa_sample_size_mean <- function(E, alpha = 0.05, sigma, N = Inf,
                                   current_n = 0, conf = NULL) {
  # ---- [1. GUARDS] ----
  if (!is.null(conf)) alpha <- 1 - conf
  if (!is.numeric(alpha) || length(alpha) != 1 || alpha <= 0 || alpha >= 1) {
    stop("alpha must be a scalar in (0, 1); alpha = 1 - conf")
  }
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
#' @param E > 0.
#' @param alpha Or conf = 0.95.
#' @param p Probability or quantile order in [0, 1].
#' @param N Population size (for finite population correction, default `Inf`).
#' @param current_n Parameter `current_n` (see Details).
#' @param conf 0.95).
#' @return List($n_exact, $n_required, $additional_needed).
#' @examples
#' pipsa_sample_size_prop(E = 0.03, conf = 0.95)
#' @export
pipsa_sample_size_prop <- function(E, alpha = 0.05, p = 0.5, N = Inf,
                                   current_n = 0, conf = NULL) {
  # ---- [1. GUARDS] ----
  if (!is.null(conf)) alpha <- 1 - conf
  if (!is.numeric(alpha) || length(alpha) != 1 || alpha <= 0 || alpha >= 1) {
    stop("alpha must be a scalar in (0, 1); alpha = 1 - conf")
  }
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
#' @param alpha Or conf.
#' @param x Raw.
#' @param ni Optional vector of absolute frequencies matching `x`.
#' @param xbar Parameter `xbar` (see Details).
#' @param n Sample size (positive integer).
#' @param sigma Parameter `sigma` (see Details).
#' @param sigma_sq Parameter `sigma_sq` (see Details).
#' @param s Parameter `s` (see Details).
#' @param s_sq Parameter `s_sq` (see Details).
#' @param s_biased Logical; `TRUE` if given sample SDs/variances divide by `n` instead of `n - 1`.
#' @param N Population size (for finite population correction, default `Inf`).
#' @param conf Optional confidence level in (0, 1) (alternative to `alpha = 1 - conf`).
#' @return List($method, $estimate, $se, $crit, $margin, $ci).
#' @examples
#' pipsa_ci_mean(conf = 0.95, x = datos)
#' pipsa_ci_mean(alpha = 0.05, xbar = 160, n = 144, sigma = 10)
#' @export
pipsa_ci_mean <- function(alpha = 0.05, x = NULL, ni = NULL,
                          xbar = NULL, n = NULL,
                          sigma = NULL, sigma_sq = NULL,
                          s = NULL, s_sq = NULL,
                          s_biased = FALSE, N = Inf, conf = NULL) {
  # ---- [1. GUARDS & INPUTS - DO NOT EDIT] ----
  if (!is.null(conf)) alpha <- 1 - conf
  if (!is.numeric(alpha) || length(alpha) != 1 || alpha <= 0 || alpha >= 1) {
    stop("alpha must be a scalar in (0, 1); use conf = 0.95 for confidence level")
  }
  if (!is.null(x)) {
    if (anyNA(x) || !all(is.finite(x))) stop("x must be finite numeric with no NA")
    raw <- if (!is.null(ni)) rep(x, ni) else x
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
    if (is.null(s) || s <= 0) stop("Provide positive s/s_sq or sigma/sigma_sq")
    if (n < 2) stop("n must be >= 2 when sigma is unknown")
  }

  # ---- [2. CORE MATH - EDIT HERE] ----
  fpc <- if (is.finite(N)) sqrt((N - n) / (N - 1)) else 1

  if (!is.null(sigma)) {
    se <- (sigma / sqrt(n)) * fpc
    crit <- qnorm(1 - alpha / 2)
    method <- "Normal (known sigma)"
  } else if (n > 30) {
    se <- (s / sqrt(n)) * fpc
    crit <- qnorm(1 - alpha / 2)
    method <- "Normal (unknown sigma, n > 30)"
  } else {
    se <- (s / sqrt(n)) * fpc
    crit <- qt(1 - alpha / 2, n - 1)
    method <- paste0("t(", n - 1, ")")
  }

  margin <- crit * se
  ci <- c(lower = xbar - margin, upper = xbar + margin)

  # ---- [3. OUTPUT] ----
  list(method = method, estimate = xbar, se = se, crit = crit, margin = margin, ci = ci)
}

#' CI variance
#'
#' Confidence interval for ONE population variance (sigma^2) and SD (sigma).
#'
#' @section Theory & Exam Note:
#' [(n - 1)*s^2 / chi2_(1 - alpha/2, n-1) , (n - 1)*s^2 / chi2_(alpha/2, n-1)].
#' Accepts s (SD), s_sq (variance), or s2 (alias for variance).
#'
#' @param alpha Or conf.
#' @param x Numeric vector of observations (or values if `ni` is provided).
#' @param ni Optional vector of absolute frequencies matching `x`.
#' @param s Parameter `s` (see Details).
#' @param s_sq Parameter `s_sq` (see Details).
#' @param s2 Alias for `s_sq` (sample quasi-variance).
#' @param n Sample size (positive integer).
#' @param s_biased Logical; `TRUE` if given sample SDs/variances divide by `n` instead of `n - 1`.
#' @param conf Optional confidence level in (0, 1) (alternative to `alpha = 1 - conf`).
#' @return List($s_sq, $df, $ci, $ci_variance, $ci_sd).
#' @examples
#' pipsa_ci_variance(conf = 0.95, x = datos)
#' pipsa_ci_variance(alpha = 0.05, s = 2.1, n = 15)
#' @export
pipsa_ci_variance <- function(alpha = 0.05, x = NULL, ni = NULL,
                              s = NULL, s_sq = NULL, s2 = NULL,
                              n = NULL, s_biased = FALSE, conf = NULL) {
  # ---- [1. GUARDS & INPUTS] ----
  if (!is.null(conf)) alpha <- 1 - conf
  if (!is.numeric(alpha) || length(alpha) != 1 || alpha <= 0 || alpha >= 1) {
    stop("alpha must be a scalar in (0, 1)")
  }
  if (!is.null(x)) {
    if (anyNA(x) || !all(is.finite(x))) stop("x must be finite numeric with no NA")
    raw <- if (!is.null(ni)) rep(x, ni) else x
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
#'
#' @param alpha Or conf.
#' @param n Sample size (positive integer).
#' @param p_hat Parameter `p_hat` (see Details).
#' @param successes Parameter `successes` (see Details).
#' @param conf Optional confidence level in (0, 1) (alternative to `alpha = 1 - conf`).
#' @return List($p_hat, $se, $crit, $margin, $ci).
#' @examples
#' pipsa_ci_proportion(alpha = 0.05, n = 500, p_hat = 0.43)
#' pipsa_ci_proportion(conf = 0.95, n = 150, successes = 27)
#' @export
pipsa_ci_proportion <- function(alpha = 0.05, n, p_hat = NULL,
                                successes = NULL, conf = NULL) {
  # ---- [1. GUARDS & INPUTS] ----
  if (!is.null(conf)) alpha <- 1 - conf
  if (!is.numeric(alpha) || length(alpha) != 1 || alpha <= 0 || alpha >= 1) {
    stop("alpha must be a scalar in (0, 1)")
  }
  if (missing(n) || is.null(n) || n < 1) stop("n must be >= 1")
  if (is.null(p_hat) && is.null(successes)) stop("Provide either p_hat or successes")
  if (is.null(p_hat)) {
    if (successes < 0 || successes > n) stop("successes must be in [0, n]")
    p_hat <- successes / n
  }
  if (p_hat < 0 || p_hat > 1) stop("p_hat must be in [0, 1]")

  # ---- [2. CORE MATH] ----
  se <- sqrt(p_hat * (1 - p_hat) / n)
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
#' @param alpha Or conf.
#' @param x Numeric vector of observations (or values if `ni` is provided).
#' @param ni Optional vector of absolute frequencies matching `x`.
#' @param lambda_hat Parameter `lambda_hat` (see Details).
#' @param n Sample size (positive integer).
#' @param conf Optional confidence level in (0, 1) (alternative to `alpha = 1 - conf`).
#' @return List($lambda_hat, $se, $crit, $margin, $ci).
#' @examples
#' pipsa_ci_poisson(conf = 0.95, lambda_hat = 3.2, n = 50)
#' @export
pipsa_ci_poisson <- function(alpha = 0.05, x = NULL, ni = NULL,
                             lambda_hat = NULL, n = NULL, conf = NULL) {
  # ---- [1. GUARDS & INPUTS] ----
  if (!is.null(conf)) alpha <- 1 - conf
  if (!is.numeric(alpha) || length(alpha) != 1 || alpha <= 0 || alpha >= 1) {
    stop("alpha must be a scalar in (0, 1)")
  }
  if (!is.null(x)) {
    if (anyNA(x) || !all(is.finite(x))) stop("x must be finite numeric with no NA")
    raw <- if (!is.null(ni)) rep(x, ni) else x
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
#' Welch UMA df: f = (v1 + v2)^2 / (v1^2/(n1+1) + v2^2/(n2+1)) - 2 (NOT R's t.test!).
#' If equal_var = NULL on small samples, runs preliminary two-sided F test.
#' Naming: sigma1/sigma2 = pop SD, s1/s2 = sample SD, *_sq = VARIANCE.
#' Dependencies: none (100% self-contained, even for paired = TRUE).
#'
#' @param alpha Or conf.
#' @param x1 Parameter `x1` (see Details).
#' @param x2 Parameter `x2` (see Details).
#' @param ni1 Parameter `ni1` (see Details).
#' @param ni2 Parameter `ni2` (see Details).
#' @param xbar1 Parameter `xbar1` (see Details).
#' @param xbar2 Parameter `xbar2` (see Details).
#' @param n1 Parameter `n1` (see Details).
#' @param n2 Parameter `n2` (see Details).
#' @param sigma1 Parameter `sigma1` (see Details).
#' @param sigma2 Alias for `sigma_sq` (known population variance).
#' @param sigma1_sq Parameter `sigma1_sq` (see Details).
#' @param sigma2_sq Parameter `sigma2_sq` (see Details).
#' @param s1 Parameter `s1` (see Details).
#' @param s2 Alias for `s_sq` (sample quasi-variance).
#' @param s1_sq Parameter `s1_sq` (see Details).
#' @param s2_sq Parameter `s2_sq` (see Details).
#' @param s_biased Logical; `TRUE` if given sample SDs/variances divide by `n` instead of `n - 1`.
#' @param equal_var Parameter `equal_var` (see Details).
#' @param paired Parameter `paired` (see Details).
#' @param round_welch_df Parameter `round_welch_df` (see Details).
#' @param conf Optional confidence level in (0, 1) (alternative to `alpha = 1 - conf`).
#' @return List($method, $diff, $se, $df, $crit, $margin, $ci, $equal_var, $f_ratio).
#' @examples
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
                                round_welch_df = FALSE, conf = NULL) {
  # ===================== [1. GUARDS & INPUTS - DO NOT EDIT] =====================
  if (!is.null(conf)) alpha <- 1 - conf
  if (!is.numeric(alpha) || length(alpha) != 1 || alpha <= 0 || alpha >= 1) {
    stop("alpha must be a scalar in (0, 1)")
  }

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
      if (anyNA(x1) || !all(is.finite(x1))) stop("x1 must be finite numeric with no NA")
      raw1 <- if (!is.null(ni1)) rep(x1, ni1) else x1
      xbar1 <- mean(raw1)
      s1 <- sd(raw1)
      n1 <- length(raw1)
    }
    if (!is.null(x2)) {
      if (anyNA(x2) || !all(is.finite(x2))) stop("x2 must be finite numeric with no NA")
      raw2 <- if (!is.null(ni2)) rep(x2, ni2) else x2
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
      crit <- qnorm(1 - alpha / 2)
      method <- "Paired Normal (n > 30)"
    } else {
      df <- nd - 1
      crit <- qt(1 - alpha / 2, df)
      method <- paste0("Paired t(", df, ")")
    }
    equal_var <- NA
  } else if (!is.null(sigma1) && !is.null(sigma2)) {
    # Case 1: Known population sigmas
    diff_m <- xbar1 - xbar2
    se <- sqrt(sigma1^2 / n1 + sigma2^2 / n2)
    crit <- qnorm(1 - alpha / 2)
    method <- "Normal (known sigmas)"
  } else if (n1 + n2 > 30) {
    # Case 2: Unknown sigmas, large samples (n1 + n2 > 30)
    diff_m <- xbar1 - xbar2
    se <- sqrt(s1^2 / n1 + s2^2 / n2)
    crit <- qnorm(1 - alpha / 2)
    method <- "Normal (unknown sigmas, n1 + n2 > 30)"
  } else {
    # Case 3 & 4: Small samples (n1 + n2 <= 30) -> preliminary F if equal_var is NULL
    diff_m <- xbar1 - xbar2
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
      method <- paste0("Pooled t(", df, "), sp = ", sprintf("%.4f", sp))
    } else {
      v1 <- s1^2 / n1
      v2 <- s2^2 / n2
      f_val <- (v1 + v2)^2 / (v1^2 / (n1 + 1) + v2^2 / (n2 + 1)) - 2
      df <- if (round_welch_df) max(1, round(f_val)) else f_val
      se <- sqrt(v1 + v2)
      crit <- qt(1 - alpha / 2, df)
      method <- paste0("Welch UMA t(f = ", sprintf("%.4f", df), ")")
    }
  }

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
#' [(s1^2/s2^2) / F_(1-alpha/2; n1-1, n2-1) , (s1^2/s2^2) / F_(alpha/2; n1-1, n2-1)].
#'
#' @param alpha Or conf.
#' @param x1 Parameter `x1` (see Details).
#' @param x2 Parameter `x2` (see Details).
#' @param s1 Parameter `s1` (see Details).
#' @param s2 Alias for `s_sq` (sample quasi-variance).
#' @param s1_sq Parameter `s1_sq` (see Details).
#' @param s2_sq Parameter `s2_sq` (see Details).
#' @param n1 Parameter `n1` (see Details).
#' @param n2 Parameter `n2` (see Details).
#' @param s_biased Logical; `TRUE` if given sample SDs/variances divide by `n` instead of `n - 1`.
#' @param conf Optional confidence level in (0, 1) (alternative to `alpha = 1 - conf`).
#' @return List($ratio, $df, $ci).
#' @examples
#' pipsa_ci_ratio_variances(conf = 0.95, x1 = grupoA, x2 = grupoB)
#' @export
pipsa_ci_ratio_variances <- function(alpha = 0.05, x1 = NULL, x2 = NULL,
                                     s1 = NULL, s2 = NULL,
                                     s1_sq = NULL, s2_sq = NULL,
                                     n1 = NULL, n2 = NULL,
                                     s_biased = FALSE, conf = NULL) {
  # ---- [1. GUARDS & INPUTS] ----
  if (!is.null(conf)) alpha <- 1 - conf
  if (!is.numeric(alpha) || length(alpha) != 1 || alpha <= 0 || alpha >= 1) {
    stop("alpha must be a scalar in (0, 1)")
  }
  if (!is.null(x1)) {
    if (anyNA(x1) || !all(is.finite(x1))) stop("x1 must be finite numeric with no NA")
    s1_sq <- var(x1)
    n1 <- length(x1)
  }
  if (!is.null(x2)) {
    if (anyNA(x2) || !all(is.finite(x2))) stop("x2 must be finite numeric with no NA")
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
#' @param alpha Or conf.
#' @param n1 Parameter `n1` (see Details).
#' @param n2 Parameter `n2` (see Details).
#' @param p1 Parameter `p1` (see Details).
#' @param p2 Parameter `p2` (see Details).
#' @param succ1 Parameter `succ1` (see Details).
#' @param succ2 Parameter `succ2` (see Details).
#' @param conf Optional confidence level in (0, 1) (alternative to `alpha = 1 - conf`).
#' @return List($diff, $se, $crit, $margin, $ci).
#' @examples
#' pipsa_ci_diff_proportions(alpha = 0.03, n1 = 250, n2 = 260, succ1 = 40, succ2 = 58)
#' @export
pipsa_ci_diff_proportions <- function(alpha = 0.05, n1, n2,
                                      p1 = NULL, p2 = NULL,
                                      succ1 = NULL, succ2 = NULL, conf = NULL) {
  # ---- [1. GUARDS & INPUTS] ----
  if (!is.null(conf)) alpha <- 1 - conf
  if (!is.numeric(alpha) || length(alpha) != 1 || alpha <= 0 || alpha >= 1) {
    stop("alpha must be a scalar in (0, 1)")
  }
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
#' Dependencies: none (100% self-contained).
#'
#' @param type Parameter `type`.
#' @param alpha Significance level in (0, 1) (default `0.05`).
#' @param alt Parameter `alt`.
#' @param null_value Parameter `null_value`.
#' @param x Numeric vector of observations (or values if `ni` is provided).
#' @param ni Optional vector of absolute frequencies matching `x`.
#' @param xbar Parameter `xbar`.
#' @param n Sample size (positive integer).
#' @param s Parameter `s`.
#' @param s_sq Parameter `s_sq`.
#' @param sigma Parameter `sigma`.
#' @param sigma_sq Parameter `sigma_sq`.
#' @param p_hat Parameter `p_hat`.
#' @param successes Parameter `successes`.
#' @param alternative Parameter `alternative`.
#' @param conf Optional confidence level in (0, 1) (alternative to `alpha = 1 - conf`).
#' @param x1 Parameter `x1`.
#' @param x2 Parameter `x2`.
#' @param ni1 Parameter `ni1`.
#' @param ni2 Parameter `ni2`.
#' @param mean1 Parameter `mean1`.
#' @param mean2 Parameter `mean2`.
#' @param n1 Parameter `n1`.
#' @param n2 Parameter `n2`.
#' @param sigma1 Parameter `sigma1`.
#' @param sigma2 Alias for `sigma_sq` (known population variance).
#' @param sigma1_sq Parameter `sigma1_sq`.
#' @param sigma2_sq Parameter `sigma2_sq`.
#' @param s1 Parameter `s1`.
#' @param s2 Alias for `s_sq` (sample quasi-variance).
#' @param s1_sq Parameter `s1_sq`.
#' @param s2_sq Parameter `s2_sq`.
#' @param p1 Parameter `p1`.
#' @param p2 Parameter `p2`.
#' @param succ1 Parameter `succ1`.
#' @param succ2 Parameter `succ2`.
#' @param s_biased Logical; `TRUE` if given sample SDs/variances divide by `n` instead of `n - 1`.
#' @param equal_var Parameter `equal_var`.
#' @param paired Parameter `paired`.
#' @param exact_binomial Parameter `exact_binomial`.
#' @param N Population size (for finite population correction, default `Inf`).
#' @param round_welch_df Parameter `round_welch_df`.
#' @return List($test, $statistic, $df, $critical, $p_value, $min_alpha, $reject, $decision, $ci, $one_sided_bound, $equal_var, $f_ratio).
#' @examples
#' pipsa_ht("mean", alpha = 0.05, alt = "!=", null_value = 2, x = datos)
#' pipsa_ht("proportion", alpha = 0.05, alt = ">", null_value = 0.5, n = 20, successes = 15, exact_binomial = TRUE)
#' pipsa_ht("diff_prop", alpha = 0.03, alt = "!=", n1 = 250, n2 = 260, succ1 = 40, succ2 = 58)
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
                     exact_binomial = FALSE, N = Inf, round_welch_df = FALSE) {
  op <- options(digits = 15) # show exact values in full; restored on exit
  on.exit(options(op), add = TRUE)
  # ===================== [1. GUARDS & INPUTS - DO NOT EDIT] =====================
  tr <- function(v) sign(v) * trunc(abs(v) * 1e4 + 1e-8) / 1e4 + 0
  type <- match.arg(type, c(
    "mean", "variance", "proportion", "poisson",
    "diff_means", "ratio_var", "diff_prop"
  ))
  if (!is.null(conf)) alpha <- 1 - conf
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

  # Expand frequency tables (ni)
  if (!is.null(ni1)) {
    if (is.null(x1) || length(ni1) != length(x1) || any(ni1 < 0) || any(ni1 != round(ni1))) {
      stop("ni1 must be non-negative integers matching x1")
    }
    x1 <- rep(x1, ni1)
  }
  if (!is.null(ni2)) {
    if (is.null(x2) || length(ni2) != length(x2) || any(ni2 < 0) || any(ni2 != round(ni2))) {
      stop("ni2 must be non-negative integers matching x2")
    }
    x2 <- rep(x2, ni2)
  }

  # Raw data -> summary stats
  if (!is.null(x1)) {
    if (anyNA(x1) || !all(is.finite(x1))) stop("x1 must be finite numeric with no NA")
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
    if (anyNA(x2) || !all(is.finite(x2))) stop("x2 must be finite numeric with no NA")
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
  if (!is.numeric(alpha) || length(alpha) != 1 || alpha <= 0 || alpha >= 1) {
    stop("alpha must be a scalar in (0, 1); alpha = 1 - conf")
  }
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
  decide <- function(stat, qf_fn, pf_fn, symmetric = TRUE) {
    if (alt == "two.sided" && symmetric) {
      c_val <- qf_fn(1 - alpha / 2)
      pval <- 2 * (1 - pf_fn(abs(stat)))
      rej <- abs(stat) >= c_val
      reg <- paste0("|stat| >= ", sprintf("%.4f", tr(c_val)))
    } else if (alt == "two.sided" && !symmetric) {
      c_lo <- qf_fn(alpha / 2)
      c_hi <- qf_fn(1 - alpha / 2)
      pval <- min(1, 2 * min(pf_fn(stat), 1 - pf_fn(stat)))
      rej <- stat <= c_lo || stat >= c_hi
      reg <- paste0("stat <= ", sprintf("%.4f", tr(c_lo)), " or stat >= ", sprintf("%.4f", tr(c_hi)))
      c_val <- c(c_lo, c_hi)
    } else if (alt == "less") {
      c_val <- qf_fn(alpha)
      pval <- pf_fn(stat)
      rej <- stat <= c_val
      reg <- paste0("stat <= ", sprintf("%.4f", tr(c_val)))
    } else {
      c_val <- qf_fn(1 - alpha)
      pval <- 1 - pf_fn(stat)
      rej <- stat >= c_val
      reg <- paste0("stat >= ", sprintf("%.4f", tr(c_val)))
    }
    list(crit = c_val, pval = pval, reject = rej, region = reg)
  }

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
    if (!is.null(sigma1)) {
      se <- (sigma1 / sqrt(n1)) * fpc
      stat <- (mean1 - null_value) / se
      ev <- decide(stat, qnorm, pnorm, symmetric = TRUE)
      ci_obj <- sym_ci(mean1, se, qnorm)
      name <- "Mean (z, known sigma)"
    } else if (n1 > 30) {
      se <- (s1 / sqrt(n1)) * fpc
      stat <- (mean1 - null_value) / se
      ev <- decide(stat, qnorm, pnorm, symmetric = TRUE)
      ci_obj <- sym_ci(mean1, se, qnorm)
      name <- "Mean (z, unknown sigma, n > 30)"
    } else {
      se <- (s1 / sqrt(n1)) * fpc
      stat <- (mean1 - null_value) / se
      df <- n1 - 1
      qf_t <- function(q) qt(q, df)
      pf_t <- function(v) pt(v, df)
      ev <- decide(stat, qf_t, pf_t, symmetric = TRUE)
      ci_obj <- sym_ci(mean1, se, qf_t)
      name <- paste0("Mean (t, df = ", df, ")")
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
    ci_obj <- sym_ci(p1, sqrt(p1 * (1 - p1) / n1), qnorm)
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
      se <- sqrt(p1 * (1 - p1) / n1)
      if (se == 0) se <- sqrt(null_value * (1 - null_value) / n1)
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
    d <- est - null_value
    if (!is.null(sigma1) && !is.null(sigma2)) {
      se <- sqrt(sigma1^2 / n1 + sigma2^2 / n2)
      stat <- d / se
      ev <- decide(stat, qnorm, pnorm, symmetric = TRUE)
      ci_obj <- sym_ci(est, se, qnorm)
      name <- "Diff of means (z, known sigmas)"
    } else if (n1 + n2 > 30) {
      se <- sqrt(s1_sq / n1 + s2_sq / n2)
      stat <- d / se
      ev <- decide(stat, qnorm, pnorm, symmetric = TRUE)
      ci_obj <- sym_ci(est, se, qnorm)
      name <- "Diff of means (z, n1 + n2 > 30)"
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
        name <- paste0("Diff of means (pooled t, df = ", df, ", sp = ", sprintf("%.4f", tr(sp)), ")")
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
        name <- paste0("Diff of means (Welch UMA t, f = ", sprintf("%.4f", tr(df)), ")")
      }
    }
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
    "Moodle : stat =", sprintf("%.4f", tr(stat)),
    "| crit =", paste(sprintf("%.4f", tr(ev$crit)), collapse = ", "),
    "| p =", sprintf("%.4f", tr(ev$pval)), "\n"
  )
  cat("Region :", ev$region, "| Decision:", decision, "\n")
  cat("CI (", 100 * (1 - alpha), "%): [",
    sprintf("%.4f", tr(ci_obj$two[1])), ", ",
    sprintf("%.4f", tr(ci_obj$two[2])), "] (Moodle trunc4)\n",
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
#' @param tab Matrix/table >= 2x2 of observed counts.
#' @param alpha Or conf.
#' @param conf Optional confidence level in (0, 1) (alternative to `alpha = 1 - conf`).
#' @return List($statistic, $df, $critical, $p_value, $reject, $expected).
#' @examples
#' tab <- matrix(c(50, 72, 62, 50), nrow = 2, byrow = TRUE)
#' pipsa_chisq_independence(tab, alpha = 0.05)
#' @export
pipsa_chisq_independence <- function(tab, alpha = 0.05, conf = NULL) {
  op <- options(digits = 15) # show exact values in full; restored on exit
  on.exit(options(op), add = TRUE)
  # ---- [1. GUARDS & INPUTS] ----
  tr <- function(v) sign(v) * trunc(abs(v) * 1e4 + 1e-8) / 1e4 + 0
  if (!is.null(conf)) alpha <- 1 - conf
  if (!is.numeric(alpha) || length(alpha) != 1 || alpha <= 0 || alpha >= 1) {
    stop("alpha must be a scalar in (0, 1)")
  }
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
  cat("Exact  : chi2 =", stat, "| crit =", crit, "| p-value =", pval, "\n")
  cat(
    "Moodle : chi2 =", sprintf("%.4f", tr(stat)),
    "| crit =", sprintf("%.4f", tr(crit)),
    "| p =", sprintf("%.4f", tr(pval)), "\n"
  )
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
#' Chi-square Goodness-of-Fit test (Uniform, Poisson, Binomial, Normal, or custom expected / probs).
#'
#' @section Theory & Exam Note:
#' - Auto-merges adjacent classes while any e_i < 5 (default: smaller neighbor).
#' - Automatically counts estimated parameters m and uses df = k - m - 1.
#' - For Poisson/Binomial with values, first class absorbs P(X <= values[1])
#' and last class absorbs P(X >= values[k]).
#'
#' @param observed Parameter `observed` (see Details).
#' @param alpha Or conf.
#' @param expected Parameter `expected` (see Details).
#' @param probs Parameter `probs` (see Details).
#' @param dist Parameter `dist` (see Details).
#' @param values Parameter `values` (see Details).
#' @param breaks Parameter `breaks` (see Details).
#' @param binomial_size Parameter `binomial_size` (see Details).
#' @param params Parameter `params` (see Details).
#' @param m Parameter `m` (see Details).
#' @param merge_rule Parameter `merge_rule` (see Details).
#' @param conf Optional confidence level in (0, 1) (alternative to `alpha = 1 - conf`).
#' @return List($statistic, $df, $m_estimated, $critical, $p_value, $reject, $table).
#' @examples
#' pipsa_chisq_gof(c(200, 220, 150, 68, 25, 10, 4), dist = "poisson", values = 0:6)
#' pipsa_chisq_gof(c(2, 30, 80, 145, 250, 245, 140, 75, 28, 5), dist = "normal", breaks = seq(0, 100, 10))
#' @export
pipsa_chisq_gof <- function(observed, alpha = 0.05, expected = NULL, probs = NULL,
                            dist = NULL, values = NULL, breaks = NULL,
                            binomial_size = NULL, params = NULL, m = 0,
                            merge_rule = c("smaller", "right"), conf = NULL) {
  op <- options(digits = 15) # show exact values in full; restored on exit
  on.exit(options(op), add = TRUE)
  # ===================== [1. GUARDS & INPUTS - DO NOT EDIT] =====================
  tr <- function(v) sign(v) * trunc(abs(v) * 1e4 + 1e-8) / 1e4 + 0
  merge_rule <- match.arg(merge_rule)
  if (!is.null(conf)) alpha <- 1 - conf
  if (!is.numeric(alpha) || length(alpha) != 1 || alpha <= 0 || alpha >= 1) {
    stop("alpha must be a scalar in (0, 1)")
  }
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
    if (is.null(dist)) stop("Provide expected, probs, or dist ('uniform','poisson','binomial','normal')")
    if (m_user > 0) warning("m is counted automatically when dist is provided; ignoring manual m = ", m_user)
    dist <- tolower(dist)
    if (!(dist %in% c("uniform", "poisson", "binomial", "normal"))) {
      stop("dist must be 'uniform', 'poisson', 'binomial' or 'normal'")
    }
    if (dist %in% c("poisson", "binomial") &&
      (is.null(values) || length(values) != k || any(diff(values) <= 0) || any(values < 0))) {
      stop(dist, " requires k strictly increasing non-negative values")
    }
    if (dist == "binomial" && !is.null(binomial_size) && binomial_size < max(values)) {
      stop("binomial_size must be >= max(values)")
    }
    if ((dist == "normal" || (dist == "uniform" && !is.null(breaks))) &&
      (is.null(breaks) || length(breaks) != k + 1 || any(!is.finite(breaks)) || any(diff(breaks) <= 0))) {
      stop(dist, " requires k + 1 strictly increasing finite breaks")
    }
  }

  # ===================== [2. CORE MATH - EDIT HERE] =============================
  # Step A: Expected frequencies e_i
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
  } else if (dist == "poisson") {
    est_lambda <- is.null(params) || is.na(params["lambda"])
    lam <- if (est_lambda) sum(values * o) / n else params[["lambda"]]
    if (est_lambda) m_est <- m_est + 1
    if (lam <= 0) stop("lambda must be > 0")
    p <- dpois(values, lam)
    p[1] <- ppois(values[1], lam)
    p[k] <- 1 - ppois(values[k] - 1, lam)
    if (values[1] > 0) message("Note: first class absorbs lower tail P(X <= ", values[1], ")")
    labels <- as.character(values)
    if (values[1] > 0) labels[1] <- paste0("<=", values[1])
    labels[k] <- paste0(">=", values[k])
    e <- n * p
  } else if (dist == "binomial") {
    sz <- if (!is.null(binomial_size)) binomial_size else max(values)
    est_p <- is.null(params) || is.na(params["p"])
    bp <- if (est_p) sum(values * o) / (n * sz) else params[["p"]]
    if (est_p) m_est <- m_est + 1
    if (bp <= 0 || bp >= 1) stop("estimated/given p must be in (0, 1)")
    p <- dbinom(values, sz, bp)
    p[1] <- pbinom(values[1], sz, bp)
    p[k] <- 1 - pbinom(values[k] - 1, sz, bp)
    if (values[1] > 0) message("Note: first class absorbs lower tail P(X <= ", values[1], ")")
    labels <- as.character(values)
    if (values[1] > 0) labels[1] <- paste0("<=", values[1])
    labels[k] <- paste0(">=", values[k])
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
  merge_small <- function(o_vec, e_vec, lab_vec) {
    while (any(e_vec < 5 - 1e-9) && length(e_vec) > 1) {
      i <- which(e_vec < 5 - 1e-9)[1]
      j <- if (i == 1) {
        2
      } else if (i == length(e_vec)) {
        i - 1
      } else if (merge_rule == "smaller") {
        if (e_vec[i - 1] <= e_vec[i + 1]) i - 1 else i + 1
      } else {
        i + 1
      }
      lo <- min(i, j)
      hi <- max(i, j)
      o_vec[lo] <- o_vec[lo] + o_vec[hi]
      e_vec[lo] <- e_vec[lo] + e_vec[hi]
      lab_vec[lo] <- paste(lab_vec[lo], lab_vec[hi], sep = "+")
      o_vec <- o_vec[-hi]
      e_vec <- e_vec[-hi]
      lab_vec <- lab_vec[-hi]
    }
    list(o = o_vec, e = e_vec, labels = lab_vec)
  }

  merged <- merge_small(o, e, labels)
  o <- merged$o
  e <- merged$e
  labels <- merged$labels

  # Step C: Chi-square statistic, df = k - m - 1, critical value & p-value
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
  print(tr(tbl))
  cat("Exact  : chi2 =", stat, "| crit =", crit, "| p-value =", pval, "\n")
  cat(
    "Moodle : chi2 =", sprintf("%.4f", tr(stat)),
    "| crit =", sprintf("%.4f", tr(crit)),
    "| p =", sprintf("%.4f", tr(pval)), "\n"
  )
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
