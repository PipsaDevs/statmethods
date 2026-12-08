# ==============================================================================
# UMA STATISTICAL METHODS - FORMULARY PART 2 v2 HYBRID (CHAPTERS 4, 5 & 6)
# 100% Base R (no external packages). Pure ASCII. Exam-ready & GitHub-ready.
# ==============================================================================
# HYBRID ARCHITECTURE INSIDE EVERY FUNCTION:
#   [1. GUARDS & INPUTS]        -> Safety checks & aliases (DO NOT EDIT in exam)
#   [2. CORE MATH - EDIT HERE]  -> Pure statistical formulas (safe to tweak)
#   [3. OUTPUT]                 -> Exact + Moodle trunc4 display & return list
# ==============================================================================
# CONVENTIONS (UMA course - DO NOT CHANGE):
# * Moodle numeric answers are TRUNCATED (cut) to 4 decimals, NEVER rounded.
# * Geometric (UMA): X = trials until 1st success, support {1, 2, ...}.
# * Chapter 6 sample variance = quasi-variance s^2 (divides by n - 1, R's var()).
#   If an exercise gives biased variance s_n^2 (divides by n), set s_biased = TRUE.
# * Naming rule: sigma* = population SD, s* = sample SD, *_sq = VARIANCE.
# * Welch df (UMA): f = (v1 + v2)^2 / (v1^2/(n1 + 1) + v2^2/(n2 + 1)) - 2.
# * Chi-square independence / homogeneity uses correct = FALSE (no Yates).
# * Chi-square GoF merges adjacent classes until all e_i >= 5, df = k - m - 1.
# * Binomial approx: n > 30 & (np < 5 or nq < 5) -> Poisson;
#                    n > 30 & np >= 5 & nq >= 5  -> Normal with +-0.5 CC.
# * Poisson approx:  lambda > 10                 -> Normal with +-0.5 CC.
# ==============================================================================
# FAST DECISION TREE (60-MIN EXAM NAVIGATION)
# - Copy/paste numbers or truncate for Moodle      -> [HEADER]
# - Combinations, permutations, urns without repl. -> [CAP4-COMB] [CAP4-HYPERGEOM]
# - Unions, independence of 2 events               -> [CAP4-EVENTS]
# - Total prob, Bayes, missing P(D|C), medical     -> [CAP4-TOTAL] [CAP4-BAYES]
#                                                     [CAP4-MISSING-COND] [CAP4-DIAGNOSTIC]
# - Discrete RV table, F(x), stats, P(a < X <= b)  -> [CAP5-DISC-*]
# - Discrete Unif / Bern / Binom / Geom / Poisson  -> [CAP5-DISC-DIST]
# - Continuous piecewise f(x) or F(x), stats, P()  -> [CAP5-CONT-*]
# - Find unknown k or upper limit or c for prob    -> [CAP5-FIND-*]
# - Normal probs, find sigma, find (mu, sigma)     -> [CAP5-NORMAL-*]
# - Sum or mean of n iid variables (CLT)           -> [CAP5-CLT]
# - Approx Binomial/Poisson + error vs exact       -> [CAP5-APPROX-*]
# - Point estimators, sampling prob of Xbar / S^2  -> [CAP6-POINT] [CAP6-SAMP-*]
# - Required sample size n for max error E         -> [CAP6-N-MEAN] [CAP6-N-PROP]
# - Confidence intervals (1 or 2 populations)      -> [CAP6-CI-*]
# - Parametric hypothesis test (+ CI + min alpha)  -> [CAP6-HT-PARAM]
# - Contingency table independence / homogeneity   -> [CAP6-CHISQ-IND]
# - Goodness of fit (Unif / Pois / Binom / Normal) -> [CAP6-CHISQ-GOF]
# ==============================================================================
# SEARCH-TAG INDEX (Ctrl + F):
# [HEADER]  [HEADER-TRUNC4] [HEADER-SHOW] [HEADER-PARSE]
# [CAP4]    [CAP4-COMB] [CAP4-PERM] [CAP4-HYPERGEOM] [CAP4-EVENTS]
#           [CAP4-TOTAL] [CAP4-BAYES] [CAP4-MISSING-COND] [CAP4-DIAGNOSTIC]
# [CAP5-D]  [CAP5-DISC-TABLE] [CAP5-DISC-CDF] [CAP5-DISC-INTERVAL]
#           [CAP5-DISC-STATS] [CAP5-DISC-DIST]
# [CAP5-C]  [CAP5-CONT-INT] [CAP5-CONT-CDF] [CAP5-CONT-PDF-FROM-CDF]
#           [CAP5-CONT-PROB] [CAP5-CONT-COND] [CAP5-CONT-QUANTILE]
#           [CAP5-CONT-STATS] [CAP5-FIND-K-SCALE] [CAP5-FIND-UPPER-PDF]
#           [CAP5-FIND-UPPER-CDF] [CAP5-FIND-C-PROB]
# [CAP5-N]  [CAP5-NORMAL-PROB] [CAP5-NORMAL-SIGMA] [CAP5-NORMAL-PARAMS]
#           [CAP5-CLT] [CAP5-APPROX-BINOM] [CAP5-APPROX-POISSON]
# [CAP6-S]  [CAP6-POINT] [CAP6-SAMP-MEAN] [CAP6-SAMP-VAR]
#           [CAP6-N-MEAN] [CAP6-N-PROP]
# [CAP6-CI] [CAP6-CI-MEAN] [CAP6-CI-VAR] [CAP6-CI-PROP] [CAP6-CI-POISSON]
#           [CAP6-CI-DIFF-MEANS] [CAP6-CI-RATIO-VAR] [CAP6-CI-DIFF-PROP]
# [CAP6-HT] [CAP6-HT-PARAM] [CAP6-CHISQ-IND] [CAP6-CHISQ-GOF]
# ==============================================================================


### UTILITIES: pipsa_trunc4(), pipsa_show() and pipsa_parse() live in R/utils.R.
### The functions below that print exact values set digits = 15 locally.

### CHAPTER 4: PROBABILITY, TOTAL PROBABILITY & BAYES

#' Comb
#'
#' Unordered selections without repetition: C(n, k) = n! / (k!(n-k)!).
#'
#' @param n Total items.
#' @param k Chosen items.
#' @return Exact count (numeric).
#' @examples
#' pipsa_comb(49, 6)
#' @export
pipsa_comb <- function(n, k) {
  # ---- [CORE MATH] ----
  choose(n, k)
}

#' Perm
#'
#' Ordered arrangements without repetition: V(n, k) = n! / (n - k)!.
#'
#' @section Theory & Exam Note:
#' Uses prod((n - k + 1):n) instead of exp(lfactorial(...)) for exact integers.
#'
#' @param n Non-negative integer.
#' @param k Integer 0 <= k <= n; default n for n!.
#' @return Exact integer count.
#' @examples
#' pipsa_perm(20, 10) # 670442572800
#' pipsa_perm(10) # 3628800
#' @export
pipsa_perm <- function(n, k = n) {
  # ---- [1. GUARDS] ----
  if (n < 0 || n != round(n) || k != round(k)) stop("n and k must be integers with n >= 0")

  # ---- [2. CORE MATH] ----
  if (k < 0 || k > n) {
    return(0)
  }
  if (k == 0) {
    return(1)
  }
  prod((n - k + 1):n)
}

#' Hypergeom
#'
#' Sampling WITHOUT replacement (urns, lotteries, batch inspection).
#'
#' @section Theory & Exam Note:
#' P(X = k) = C(K, k) * C(N - K, n - k) / C(N, n).
#'
#' @param N Population size.
#' @param K Total successes in pop.
#' @param n Sample draws.
#' @param k Observed successes, scalar or vector.
#' @return Probability P(X = k).
#' @examples
#' pipsa_hypergeom(N = 20, K = 3, n = 4, k = 1) # 0.4210526
#' @export
pipsa_hypergeom <- function(N, K, n, k) {
  # ---- [1. GUARDS] ----
  if (N < 1 || K < 0 || K > N || n < 0 || n > N) stop("Invalid N, K, or n for hypergeometric")

  # ---- [2. CORE MATH] ----
  dhyper(k, K, N - K, n)
}

#' Events
#'
#' Union, conditionals and independence check for two events A, B.
#'
#' @section Theory & Exam Note:
#' P(A U B) = P(A) + P(B) - P(A n B); independent iff P(A n B) = P(A) * P(B).
#'
#' @param pA Parameter `pA` (see Details).
#' @param pB Parameter `pB` (see Details).
#' @param pAB Probabilities in [0, 1].
#' @return List($p_union, $pA_given_B, $pB_given_A, $p_only_A, $p_only_B, $p_neither, $independent).
#' @examples
#' pipsa_events(pA = 6 / 8, pB = 4 / 8, pAB = 3 / 8)
#' @export
pipsa_events <- function(pA, pB, pAB) {
  # ---- [1. GUARDS] ----
  if (any(c(pA, pB, pAB) < 0) || any(c(pA, pB, pAB) > 1)) stop("All probabilities must be in [0, 1]")
  if (pAB > min(pA, pB) + 1e-12) stop("pAB cannot exceed min(pA, pB)")
  if (pA + pB - pAB > 1 + 1e-12) stop("Invalid probabilities: P(A U B) > 1")

  # ---- [2. CORE MATH] ----
  p_union <- pA + pB - pAB
  pA_given_B <- if (pB > 0) pAB / pB else NA_real_
  pB_given_A <- if (pA > 0) pAB / pA else NA_real_
  independent <- abs(pAB - pA * pB) < 1e-9

  # ---- [3. OUTPUT] ----
  list(
    p_union = p_union, pA_given_B = pA_given_B, pB_given_A = pB_given_A,
    p_only_A = pA - pAB, p_only_B = pB - pAB, p_neither = 1 - p_union,
    independent = independent
  )
}

#' Total probability
#'
#' Theorem of Total Probability P(B) = sum( P(A_i) * P(B | A_i) ).
#'
#' @param priors C(P(A1).
#' @param conds C(P(B|A1).
#' @return Numeric scalar P(B).
#' @examples
#' pipsa_total_prob(c(0.5, 0.3, 0.2), c(0.03, 0.05, 0.10))
#' @export
pipsa_total_prob <- function(priors, conds) {
  # ---- [1. GUARDS] ----
  if (length(priors) != length(conds)) stop("priors and conds must have equal length")
  if (any(priors < 0) || any(priors > 1) || any(conds < 0) || any(conds > 1)) {
    stop("All probabilities must be in [0, 1]")
  }
  if (abs(sum(priors) - 1) > 1e-6) warning("priors do not add up to 1")

  # ---- [2. CORE MATH] ----
  sum(priors * conds)
}

#' Bayes
#'
#' Full Bayes Theorem for BOTH B and complement not-B.
#'
#' @section Theory & Exam Note:
#' P(A_i | B) = P(A_i) * P(B | A_i) / P(B).
#' Also computes P(A_i | not B) using 1 - P(B | A_i) and finds the winner.
#'
#' @param priors P(A_i).
#' @param conds P(B | A_i).
#' @param names Optional labels.
#' @return List($p_B, $p_not_B, $posterior_given_B, $posterior_given_not_B, $most_likely_given_B, $most_likely_given_not_B).
#' @examples
#' pipsa_bayes(c(1 / 6, 1 / 2, 1 / 3), c(0.18, 0.08, 0.09), c("Arg", "Bel", "Chi"))
#' @export
pipsa_bayes <- function(priors, conds, names = NULL) {
  # ---- [1. GUARDS & INPUTS] ----
  if (length(priors) != length(conds)) stop("priors and conds must have equal length")
  if (any(priors < 0) || any(priors > 1) || any(conds < 0) || any(conds > 1)) {
    stop("All probabilities must be in [0, 1]")
  }
  if (abs(sum(priors) - 1) > 1e-6) warning("priors do not add up to 1")
  if (is.null(names)) names <- paste0("A", seq_along(priors))

  # ---- [2. CORE MATH - EDIT HERE] ----
  pB <- sum(priors * conds)
  p_notB <- 1 - pB
  post_B <- if (pB > 0) (priors * conds) / pB else rep(NA_real_, length(priors))
  post_notB <- if (p_notB > 0) (priors * (1 - conds)) / p_notB else rep(NA_real_, length(priors))

  # ---- [3. OUTPUT] ----
  names(post_B) <- names
  names(post_notB) <- names
  list(
    p_B = pB, p_not_B = p_notB,
    posterior_given_B = post_B,
    posterior_given_not_B = post_notB,
    most_likely_given_B = if (pB > 0) names[which.max(post_B)] else NA_character_,
    most_likely_given_not_B = if (p_notB > 0) names[which.max(post_notB)] else NA_character_
  )
}

#' Solve missing conditional
#'
#' Solve unknown P(D | A_k) when overall P(D) is given (masks exercise).
#'
#' @section Theory & Exam Note:
#' P(D | A_k) = ( P(D) - sum_{j != k} P(A_j) * P(D | A_j) ) / P(A_k).
#'
#' @param known_priors Parameter `known_priors` (see Details).
#' @param known_conds Parameter `known_conds` (see Details).
#' @param missing_prior > 0.
#' @param total_p Parameter `total_p` (see Details).
#' @return Numeric scalar P(D | A_k).
#' @examples
#' pipsa_solve_missing_cond(c(1 / 6, 1 / 2), c(0.18, 2 / 25), 1 / 3, 0.10) # 0.09
#' @export
pipsa_solve_missing_cond <- function(known_priors, known_conds, missing_prior, total_p) {
  # ---- [1. GUARDS] ----
  if (length(known_priors) != length(known_conds)) stop("known_priors and known_conds must match")
  if (missing_prior <= 0) stop("missing_prior must be > 0")
  if (total_p < 0 || total_p > 1) stop("total_p must be in [0, 1]")

  # ---- [2. CORE MATH] ----
  res <- (total_p - sum(known_priors * known_conds)) / missing_prior

  # ---- [3. OUTPUT GUARD] ----
  if (res < -1e-9 || res > 1 + 1e-9) warning("Solved prob outside [0, 1]: ", res)
  res
}

#' Diagnostic test
#'
#' Clinical/diagnostic tests (sensitivity = P(+|E), specificity = P(-|not E)).
#'
#' @param prevalence P(E).
#' @param sensitivity P(+|E).
#' @param specificity P(-|not E).
#' @return List($p_pos, $p_neg, $ppv_E_given_pos, $npv_notE_given_neg, $false_pos_rate, $false_neg_rate).
#' @examples
#' pipsa_diagnostic_test(prevalence = 0.10, sensitivity = 0.95, specificity = 0.90)
#' @export
pipsa_diagnostic_test <- function(prevalence, sensitivity, specificity) {
  # ---- [1. GUARDS] ----
  if (any(c(prevalence, sensitivity, specificity) < 0) ||
    any(c(prevalence, sensitivity, specificity) > 1)) {
    stop("prevalence, sensitivity and specificity must be in [0, 1]")
  }

  # ---- [2. CORE MATH] ----
  p_pos <- prevalence * sensitivity + (1 - prevalence) * (1 - specificity)
  p_neg <- 1 - p_pos
  ppv <- if (p_pos > 0) (prevalence * sensitivity) / p_pos else NA_real_
  npv <- if (p_neg > 0) ((1 - prevalence) * specificity) / p_neg else NA_real_

  # ---- [3. OUTPUT] ----
  list(
    p_pos = p_pos, p_neg = p_neg,
    ppv_E_given_pos = ppv, npv_notE_given_neg = npv,
    false_pos_rate = 1 - specificity, false_neg_rate = 1 - sensitivity
  )
}


### CHAPTER 5A: DISCRETE RANDOM VARIABLES & NOTABLE MODELS

#' Discrete table
#'
#' Build sorted discrete probability distribution table (x, p, F).
#'
#' @param x Distinct numeric values.
#' @param p Probabilities >= 0 summing to 1.
#' @return Data.frame with columns x, p, F.
#' @examples
#' tbl <- pipsa_disc_table(0:2, c(0.25, 0.50, 0.25))
#' @export
pipsa_disc_table <- function(x, p) {
  # ---- [1. GUARDS] ----
  if (length(x) != length(p) || length(x) == 0 || anyNA(x) || anyNA(p) || any(p < 0)) {
    stop("x and p must be non-empty, equal length, without NA, and p >= 0")
  }
  if (anyDuplicated(x)) stop("x contains duplicate values; combine their probabilities first")
  if (abs(sum(p) - 1) > 1e-6) warning("probabilities do not add up to 1 (sum = ", sum(p), ")")

  # ---- [2. CORE MATH] ----
  ord <- order(x)
  x <- x[ord]
  p <- p[ord]
  data.frame(x = x, p = p, F = cumsum(p))
}

#' Discrete CDF
#'
#' Generate right-continuous step CDF F(q) = P(X <= q) from table.
#'
#' @param dat Data.frame with columns x and p.
#' @return Function F(q).
#' @examples
#' F_x <- pipsa_disc_cdf(tbl)
#' F_x(1)
#' @export
pipsa_disc_cdf <- function(dat) {
  # ---- [CORE MATH] ----
  dat <- dat[order(dat$x), ]
  xs <- dat$x
  cump <- c(0, cumsum(dat$p))
  force(xs)
  force(cump)
  function(q) cump[findInterval(q, xs) + 1]
}

#' Discrete interval probability
#'
#' Probability of ANY discrete interval: (a,b), [a,b), (a,b], [a,b].
#'
#' @section Theory & Exam Note:
#' For discrete F(x), P(a < X <= b) = F(b) - F(a), while
#' P(a <= X < b) = F(b-) - F(a-). Avoids off-by-one errors on step CDFs.
#'
#' @param obj Data.frame(x,p.
#' @param a Lower bound or first parameter.
#' @param b Upper bound or second parameter.
#' @param include_a Parameter `include_a` (see Details).
#' @param include_b Parameter `include_b` (see Details).
#' @param eps Small numerical tolerance for strict vs. non-strict inequality endpoints.
#' @return Numeric probability in [0, 1].
#' @examples
#' pipsa_disc_interval_prob(F_x, 0, 2, include_a = FALSE, include_b = TRUE)
#' @export
pipsa_disc_interval_prob <- function(obj, a = -Inf, b = Inf,
                                     include_a = TRUE, include_b = TRUE, eps = 1e-9) {
  # ---- [1. GUARDS] ----
  is_tbl <- is.data.frame(obj) && all(c("x", "p") %in% names(obj))
  if (!is_tbl && !is.function(obj)) stop("obj must be a data.frame(x, p) or a CDF function")

  # ---- [2. CORE MATH - EDIT HERE] ----
  if (a > b || (a == b && (!include_a || !include_b))) {
    return(0)
  }

  if (is_tbl) {
    ok_a <- if (include_a) obj$x >= a - eps else obj$x > a + eps
    ok_b <- if (include_b) obj$x <= b + eps else obj$x < b - eps
    return(sum(obj$p[ok_a & ok_b]))
  }

  upper <- if (is.infinite(b) && b > 0) 1 else if (include_b) obj(b) else obj(b - eps)
  lower <- if (is.infinite(a) && a < 0) 0 else if (include_a) obj(a - eps) else obj(a)
  max(0, upper - lower)
}

#' Discrete population statistics
#'
#' Full population stats for any discrete distribution table.
#'
#' @section Theory & Exam Note:
#' Median averages x_i and x_(i+1) when F(x_i) == 0.5 (UMA/pipsa5 convention).
#'
#' @param dat Data.frame with columns x and p.
#' @return 1-row data.frame (expectedval, variance, std_dev, cv, median, mode, q1, q3, iqr, skewness, kurtosis).
#' @examples
#' pipsa_disc_popstats(tbl)
#' @export
pipsa_disc_popstats <- function(dat) {
  # ---- [1. GUARDS] ----
  if (!is.data.frame(dat) || !all(c("x", "p") %in% names(dat))) {
    stop("dat must be a data.frame with columns 'x' and 'p'")
  }
  if (nrow(dat) == 0 || anyNA(dat$x) || anyNA(dat$p) || any(dat$p < 0)) {
    stop("dat must be non-empty, without NA, and with p >= 0")
  }
  if (abs(sum(dat$p) - 1) > 1e-6) {
    warning("probabilities in dat do not add up to 1 (sum = ", sum(dat$p), ")")
  }

  # ---- [2. CORE MATH - EDIT HERE] ----
  tol <- 1e-9
  dat <- dat[order(dat$x), ]
  n <- nrow(dat)
  cump <- cumsum(dat$p)

  mu <- sum(dat$x * dat$p)
  dev <- dat$x - mu
  v <- sum(dev^2 * dat$p)
  s <- sqrt(max(0, v))
  m3 <- sum(dev^3 * dat$p)
  m4 <- sum(dev^4 * dat$p)
  cv <- if (abs(mu) <= tol * max(1, max(abs(dat$x)))) NA_real_ else s / abs(mu)

  first_ge <- function(prob) which(cump >= prob - tol)[1]
  quant <- function(prob) {
    idx <- first_ge(prob)
    if (is.na(idx)) NA_real_ else dat$x[idx]
  }
  q1 <- quant(0.25)
  q3 <- quant(0.75)

  i_med <- first_ge(0.5)
  if (is.na(i_med)) {
    med <- NA_real_
  } else if (abs(cump[i_med] - 0.5) <= tol) {
    nxt <- which(dat$p > tol & seq_len(n) > i_med)[1]
    med <- if (is.na(nxt)) dat$x[i_med] else (dat$x[i_med] + dat$x[nxt]) / 2
  } else {
    med <- dat$x[i_med]
  }

  modes <- dat$x[dat$p >= max(dat$p) * (1 - tol)]

  # ---- [3. OUTPUT] ----
  data.frame(
    expectedval = mu, variance = v, std_dev = s, cv = cv,
    median = med, mode = paste(modes, collapse = ", "),
    q1 = q1, q3 = q3, iqr = q3 - q1,
    skewness = if (v > 0) m3 / s^3 else NA_real_,
    kurtosis = if (v > 0) m4 / s^4 - 3 else NA_real_,
    stringsAsFactors = FALSE
  )
}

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
#' Dependencies: none (optional: pipsa_disc_popstats if you want $metrics).
#'
#' @param type Parameter `type` (see Details).
#' @param ... Additional distribution parameters passed by name or position.
#' @param max_table_size Parameter `max_table_size` (see Details).
#' @return List($type, $d, $cdf, $prob_interval, $theoretical, $pmf, $metrics).
#' @examples
#' d <- pipsa_disc_dist("binomial", n = 10, p = 0.3)
#' d$cdf(3)
#' d <- pipsa_disc_dist("geometric", p = 0.25)
#' d$d(2)
#' d <- pipsa_disc_dist("uniform", 1, 6)
#' d$theoretical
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
    mu <- mean(xs)
    vr <- mean((xs - mu)^2)
    pmf <- if (k <= max_table_size) data.frame(x = xs, p = rep(1 / k, k)) else NULL
  } else if (type == "bernoulli") {
    d_fn <- function(x) ifelse(x == 1, p, ifelse(x == 0, 1 - p, 0))
    p_fn <- function(q) ifelse(q < 0, 0, ifelse(q < 1, 1 - p, 1))
    mu <- p
    vr <- p * (1 - p)
    pmf <- data.frame(x = 0:1, p = c(1 - p, p))
  } else if (type == "binomial") {
    d_fn <- function(x) dbinom(x, n, p)
    p_fn <- function(q) pbinom(q, n, p)
    mu <- n * p
    vr <- n * p * (1 - p)
    pmf <- if (n + 1 <= max_table_size) data.frame(x = 0:n, p = dbinom(0:n, n, p)) else NULL
  } else if (type == "geometric") {
    if (is.null(max_k)) max_k <- if (p == 1) 1 else floor(log(1e-14) / log1p(-p)) + 1
    d_fn <- function(x) ifelse(x >= 1 & x == round(x), dgeom(x - 1, p), 0)
    p_fn <- function(q) ifelse(q < 1, 0, pgeom(floor(q) - 1, p))
    mu <- 1 / p
    vr <- (1 - p) / p^2
    pmf <- if (max_k <= max_table_size) data.frame(x = 1:max_k, p = dgeom(0:(max_k - 1), p)) else NULL
  } else {
    if (is.null(max_k)) max_k <- qpois(1e-14, lambda, lower.tail = FALSE) + 1
    d_fn <- function(x) dpois(x, lambda)
    p_fn <- function(q) ppois(q, lambda)
    mu <- lambda
    vr <- lambda
    pmf <- if (max_k + 1 <= max_table_size) data.frame(x = 0:max_k, p = dpois(0:max_k, lambda)) else NULL
  }

  prob_int <- function(a = -Inf, b = Inf, include_a = TRUE, include_b = TRUE, eps = 1e-9) {
    if (a > b || (a == b && (!include_a || !include_b))) {
      return(0)
    }
    up <- if (is.infinite(b) && b > 0) 1 else if (include_b) p_fn(b) else p_fn(b - eps)
    lo <- if (is.infinite(a) && a < 0) 0 else if (include_a) p_fn(a - eps) else p_fn(a)
    max(0, up - lo)
  }

  # ===================== [3. OUTPUT] ============================================
  has_popstats <- exists("pipsa_disc_popstats", mode = "function")
  metrics <- if (!is.null(pmf) && has_popstats) pipsa_disc_popstats(pmf) else NULL

  list(
    type = type, d = d_fn, cdf = p_fn, prob_interval = prob_int,
    theoretical = list(expectedval = mu, variance = vr, std_dev = sqrt(vr)),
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
#' @param f Function.
#' @param a Lower bound or first parameter.
#' @param b Limits.
#' @param breaks Optional numeric cut points.
#' @return Numeric value of integral from a to b.
#' @examples
#' pipsa_cont_integrate(f, 0, 2, breaks = 1)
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
    total <- total + integrate(f_vec, pts[i], pts[i + 1], rel.tol = 1e-10)$value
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
#' @param pdf Density function.
#' @param lower Parameter `lower` (see Details).
#' @param upper Support bounds.
#' @param breaks Parameter `breaks` (see Details).
#' @return Function F(q).
#' @examples
#' F_x <- pipsa_cont_cdf(f, lower = 0, upper = 2)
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
#' @param F_cdf CDF function.
#' @param h Step.
#' @param lower Parameter `lower` (see Details).
#' @param upper Support bounds.
#' @return Function f(x).
#' @examples
#' f <- pipsa_cont_pdf_from_cdf(F_x, lower = 0, upper = 1)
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
#' @param cdf Function.
#' @param a Lower bound or first parameter.
#' @param b Upper bound or second parameter.
#' @return Numeric probability in [0, 1].
#' @examples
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
#' P(E | C) = P(E n C) / P(C), where E n C = [max(ev_a, cond_a), min(ev_b, cond_b)].
#' Dependencies: none (self-contained).
#'
#' @param cdf Parameter `cdf` (see Details).
#' @param ev_a Parameter `ev_a` (see Details).
#' @param ev_b Event interval.
#' @param cond_a Parameter `cond_a` (see Details).
#' @param cond_b Condition interval.
#' @return Numeric conditional probability.
#' @examples
#' pipsa_cont_cond_prob(F_x, -Inf, 1, 0.5, Inf) # P(X <= 1 | X >= 0.5)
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
#' @param cdf Function.
#' @param p Probability or quantile order in [0, 1].
#' @param lower Parameter `lower` (see Details).
#' @param upper Support bounds.
#' @return Numeric quantile x.
#' @examples
#' pipsa_cont_quantile(F_x, 0.50, 0, 2)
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
#' Complete stats for a continuous PDF f(x) on [lower, upper].
#'
#' @section Theory & Exam Note:
#' Checks that integral(pdf) == 1 and warns if not (catches missing k or mass
#' far from 0 on infinite bounds). Pass breaks near the mass if bounds are Inf.
#' Dependencies: pipsa_cont_integrate(), pipsa_cont_cdf(), pipsa_cont_quantile().
#'
#' @param pdf Function.
#' @param lower Parameter `lower` (see Details).
#' @param upper Parameter `upper` (see Details).
#' @param breaks Optional interior cut points.
#' @return 1-row data.frame (expectedval, variance, std_dev, median, q1, q3, iqr, mode, skewness, kurtosis).
#' @examples
#' pipsa_cont_popstats(f, lower = 0, upper = 2)
#' pipsa_cont_popstats(f_piecewise, lower = 0, upper = 5 / 3, breaks = 1)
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
#' @param g Unnormalized density.
#' @param lower Parameter `lower` (see Details).
#' @param upper Parameter `upper` (see Details).
#' @param breaks Parameter `breaks` (see Details).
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

#' Find upper from PDF
#'
#' Find upper limit a such that integral(f(x), lower, a) = 1.
#'
#' @section Theory & Exam Note:
#' Dependencies: pipsa_cont_integrate().
#'
#' @param f Density.
#' @param lower Fixed start.
#' @param search_upper Max search value.
#' @param breaks Parameter `breaks` (see Details).
#' @return Numeric upper limit a.
#' @examples
#' pipsa_find_upper_from_pdf(function(x) 1 / x, lower = 1, search_upper = 10) # e
#' @export
pipsa_find_upper_from_pdf <- function(f, lower, search_upper = 100, breaks = NULL) {
  # ---- [1. GUARDS] ----
  stopifnot(exists("pipsa_cont_integrate", mode = "function"))
  obj <- function(k) pipsa_cont_integrate(f, lower, k, breaks) - 1
  if (obj(search_upper) < 0) {
    stop("Integral up to search_upper = ", search_upper, " is still < 1; increase search_upper")
  }

  # ---- [2. CORE MATH] ----
  uniroot(obj, lower = lower + 1e-8, upper = search_upper, tol = 1e-10)$root
}

#' Find upper from CDF
#'
#' Find smallest k > lower with F_raw(k) = 1 (handles tangent roots!).
#'
#' @section Theory & Exam Note:
#' Tangent roots (e.g. F(x) = x(2-x) or x(6-x)/9) touch 1 without crossing.
#' Rounds tangent fallback to 7 decimals so exact roots survive trunc4 cleanly.
#'
#' @param F_raw Unclamped formula of F on the interval.
#' @param lower Parameter `lower` (see Details).
#' @param search_upper Parameter `search_upper` (see Details).
#' @param grid_n Parameter `grid_n` (see Details).
#' @return Numeric upper limit k.
#' @examples
#' pipsa_find_upper_from_cdf(function(x) x * (2 - x), lower = 0, search_upper = 5)
#' @export
pipsa_find_upper_from_cdf <- function(F_raw, lower, search_upper = 100, grid_n = 2000) {
  # ---- [CORE MATH] ----
  F_vec <- Vectorize(F_raw)
  xs <- seq(lower + 1e-8, search_upper, length.out = grid_n)
  ys <- F_vec(xs) - 1

  # Case A: First sign crossing
  idx <- which(ys[-length(ys)] * ys[-1] <= 0)
  if (length(idx) > 0) {
    i <- idx[1]
    return(uniroot(function(x) F_raw(x) - 1, c(xs[i], xs[i + 1]), tol = 1e-10)$root)
  }

  # Case B: Tangent root fallback
  i_min <- which.min(abs(ys))
  lo <- xs[max(1, i_min - 2)]
  hi <- xs[min(grid_n, i_min + 2)]
  opt <- optimize(function(x) (F_raw(x) - 1)^2, c(lo, hi), tol = 1e-12)

  # ---- [OUTPUT GUARD] ----
  if (opt$objective > 1e-6) stop("No root found where F_raw(k) = 1 inside (lower, search_upper]")
  round(opt$minimum, 7)
}

#' Find c for probability
#'
#' Find c such that P(a <= X <= c) = target_prob (no manual polyroot).
#'
#' @section Theory & Exam Note:
#' Dependencies: pipsa_cont_quantile().
#'
#' @param cdf Parameter `cdf` (see Details).
#' @param a Start.
#' @param target_prob Parameter `target_prob` (see Details).
#' @param lower Parameter `lower` (see Details).
#' @param upper Parameter `upper` (see Details).
#' @return Numeric threshold c.
#' @examples
#' pipsa_find_c_for_prob(F_x, a = 0.75, target_prob = 0.5, lower = 0, upper = 3)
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
#' @param mu Mean.
#' @param sigma > 0, SD.
#' @param a Lower bound or first parameter.
#' @param b Upper bound or second parameter.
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
#' Find sigma knowing mu and symmetric interval [a, b] holding central_prob.
#'
#' @param mu Parameter `mu` (see Details).
#' @param a Lower bound or first parameter.
#' @param b Symmetric around mu.
#' @param central_prob Parameter `central_prob` (see Details).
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
#' @param x1 Parameter `x1` (see Details).
#' @param p1 Parameter `p1` (see Details).
#' @param x2 Parameter `x2` (see Details).
#' @param p2 With x1 != x2 and p1, p2 in (0, 1.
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
#' @param mu Parameter `mu` (see Details).
#' @param sigma > 0.
#' @param n >= 1.
#' @param mode "sum" or "mean".
#' @param a Lower bound or first parameter.
#' @param b Upper bound or second parameter.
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
#' n > 30 & (np < 5 or nq < 5) -> Poisson; n > 30 & np >= 5 & nq >= 5 -> Normal + CC.
#'
#' @param n Sample size (positive integer).
#' @param p Probability or quantile order in [0, 1].
#' @param a Lower bound or first parameter.
#' @param b Upper bound or second parameter.
#' @param include_a Parameter `include_a` (see Details).
#' @param include_b Parameter `include_b` (see Details).
#' @return List($recommended, $approx, $exact, $normal_cc, $err_normal_cc, $poisson, $err_poisson).
#' @examples
#' pipsa_approx_binomial(200, 0.01, a = 5, b = Inf, include_a = FALSE)
#' pipsa_approx_binomial(200, 0.10, a = 5, b = Inf, include_a = FALSE)
#' @export
pipsa_approx_binomial <- function(n, p, a = 0, b = n, include_a = TRUE, include_b = TRUE) {
  # ---- [1. GUARDS] ----
  if (n < 1 || n != round(n)) stop("n must be a positive integer")
  if (p < 0 || p > 1) stop("p must be in [0, 1]")

  # ---- [2. CORE MATH - EDIT HERE] ----
  q <- 1 - p
  lo_int <- if (is.infinite(a)) 0 else if (include_a) ceiling(a) else floor(a) + 1
  hi_int <- if (is.infinite(b)) n else if (include_b) floor(b) else ceiling(b) - 1

  # Exact Binomial
  if (lo_int > hi_int) {
    exact <- 0
  } else {
    cdf_hi <- pbinom(hi_int, n, p)
    cdf_lo <- if (lo_int > 0) pbinom(lo_int - 1, n, p) else 0
    exact <- cdf_hi - cdf_lo
  }

  # Normal with continuity correction (+- 0.5)
  if (lo_int > hi_int) {
    norm_cc <- 0
  } else {
    cc_a <- if (is.infinite(a)) -Inf else lo_int - 0.5
    cc_b <- if (is.infinite(b)) Inf else hi_int + 0.5
    mu <- n * p
    sd_n <- sqrt(n * p * q)
    norm_cc <- if (sd_n > 0) pnorm(cc_b, mu, sd_n) - pnorm(cc_a, mu, sd_n) else exact
  }

  # Poisson approximation (n > 30 and np < 5 or nq < 5)
  pois_val <- NA_real_
  if (n > 30 && n * p < 5) {
    if (lo_int > hi_int) {
      pois_val <- 0
    } else {
      p_hi <- ppois(hi_int, n * p)
      p_lo <- if (lo_int > 0) ppois(lo_int - 1, n * p) else 0
      pois_val <- p_hi - p_lo
    }
  } else if (n > 30 && n * q < 5) {
    if (lo_int > hi_int) {
      pois_val <- 0
    } else {
      y_lo <- n - hi_int
      y_hi <- n - lo_int
      p_hi <- ppois(y_hi, n * q)
      p_lo <- if (y_lo > 0) ppois(y_lo - 1, n * q) else 0
      pois_val <- p_hi - p_lo
    }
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
#' @param lambda > 0.
#' @param a Lower bound or first parameter.
#' @param b Upper bound or second parameter.
#' @param include_a Parameter `include_a` (see Details).
#' @param include_b Parameter `include_b` (see Details).
#' @return List($recommended, $valid_normal, $approx, $exact, $normal_cc, $error).
#' @examples
#' pipsa_approx_poisson(400, a = 450, b = Inf, include_a = TRUE)
#' @export
pipsa_approx_poisson <- function(lambda, a = 0, b = Inf, include_a = TRUE, include_b = TRUE) {
  # ---- [1. GUARDS] ----
  if (lambda <= 0) stop("lambda must be > 0")

  # ---- [2. CORE MATH - EDIT HERE] ----
  lo_int <- if (is.infinite(a)) 0 else if (include_a) ceiling(a) else floor(a) + 1
  hi_int <- if (is.infinite(b)) Inf else if (include_b) floor(b) else ceiling(b) - 1

  if (lo_int > hi_int) {
    exact <- 0
    norm_cc <- 0
  } else {
    cdf_hi <- if (is.infinite(hi_int)) 1 else ppois(hi_int, lambda)
    cdf_lo <- if (lo_int > 0) ppois(lo_int - 1, lambda) else 0
    exact <- cdf_hi - cdf_lo
    cc_a <- if (is.infinite(a)) -Inf else lo_int - 0.5
    cc_b <- if (is.infinite(b)) Inf else hi_int + 0.5
    norm_cc <- pnorm(cc_b, lambda, sqrt(lambda)) - pnorm(cc_a, lambda, sqrt(lambda))
  }

  # ---- [3. OUTPUT] ----
  valid <- lambda > 10
  rec <- if (valid) "Normal (with continuity correction)" else "Exact Poisson (lambda <= 10)"
  list(
    recommended = rec, valid_normal = valid,
    approx = if (valid) norm_cc else exact,
    exact = exact, normal_cc = norm_cc, error = exact - norm_cc
  )
}
