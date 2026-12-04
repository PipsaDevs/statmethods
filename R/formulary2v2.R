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


# ==============================================================================
# [HEADER] UTILITIES (Always paste options(digits = 15) at top of exam script)
# ==============================================================================
options(digits = 15)

# ------------------------------------------------------------------------------
# [HEADER-TRUNC4]  pipsa_trunc4(x)
# WHEN TO USE: Cut any numeric result to 4 decimals for Moodle (never round).
# FORMULA & TRAP:
#   sign(x) * trunc(abs(x) * 1e4 + 1e-8) / 1e4
#   + 1e-8 fixes IEEE float undershoot like 0.29 * 1e4 = 2899.9999999999995.
# INPUTS:  x (numeric scalar or vector).
# OUTPUTS: Numeric value(s) truncated to 4 decimals.
# DEPENDENCIES: none.
# QUICK CALLS:
#   pipsa_trunc4(0.968061153)   # 0.968
# ------------------------------------------------------------------------------
pipsa_trunc4 <- function(x) {
  # ---- [CORE MATH] ----
  res <- sign(x) * trunc(abs(x) * 1e4 + 1e-8) / 1e4
  res + 0
}

# ------------------------------------------------------------------------------
# [HEADER-SHOW]  pipsa_show(x, label = "")
# WHEN TO USE: Print exact value AND Moodle 4-decimal truncated value at once.
# INPUTS:  x (numeric, vector, or list/data.frame), label (optional text).
# OUTPUTS: Prints summary to console and returns x invisibly.
# DEPENDENCIES: none (self-contained).
# QUICK CALLS:
#   pipsa_show(res$ci, "95% CI:")
#   pipsa_show(res)
# ------------------------------------------------------------------------------
pipsa_show <- function(x, label = "") {
  # ---- [OUTPUT] ----
  tr <- function(v) sign(v) * trunc(abs(v) * 1e4 + 1e-8) / 1e4 + 0
  if (nzchar(label)) cat(label, "\n", sep = "")

  if (is.list(x)) {
    for (nm in names(x)) {
      val <- x[[nm]]
      if (is.numeric(val) && length(val) > 0) {
        cat("  ", nm, ": exact = ", paste(val, collapse = ", "),
            " | Moodle = ", paste(sprintf("%.4f", tr(val)), collapse = ", "), "\n", sep = "")
      } else if (is.character(val) || is.logical(val)) {
        cat("  ", nm, ": ", paste(val, collapse = ", "), "\n", sep = "")
      }
    }
  } else if (is.numeric(x)) {
    nms <- names(x)
    if (!is.null(nms)) {
      for (i in seq_along(x)) {
        cat("  ", nms[i], ": exact = ", x[i],
            " | Moodle = ", sprintf("%.4f", tr(x[i])), "\n", sep = "")
      }
    } else {
      cat("exact = ", paste(x, collapse = ", "),
          " | Moodle = ", paste(sprintf("%.4f", tr(x)), collapse = ", "), "\n", sep = "")
    }
  } else {
    cat(paste(x, collapse = ", "), "\n")
  }
  invisible(x)
}

# ------------------------------------------------------------------------------
# [HEADER-PARSE]  pipsa_parse(text_string, dec = ".")
# WHEN TO USE: Convert pasted Moodle numbers into a clean numeric vector c(...).
# FORMULA & TRAP:
#   Replaces Unicode minus and non-breaking spaces.
#   If your copied text uses decimal commas ("12,5 13,2"), set dec = ",".
# INPUTS:  text_string (character), dec ("." default or ",").
# OUTPUTS: Numeric vector.
# DEPENDENCIES: none.
# QUICK CALLS:
#   x <- pipsa_parse("2.2, 2.66, 2.74")
#   x <- pipsa_parse("12,5 13,2", dec = ",")
# ------------------------------------------------------------------------------
pipsa_parse <- function(text_string, dec = ".") {
  # ---- [1. GUARDS & CLEANING] ----
  s <- gsub("\u2212", "-", text_string, fixed = TRUE)
  s <- gsub("\u00a0", " ", s, fixed = TRUE)
  if (dec == ",") {
    s <- gsub(",", ".", s, fixed = TRUE)
  } else if (grepl("[0-9],[0-9]", s)) {
    warning("Comma detected between digits; if it is a decimal separator, use dec = ','")
  }

  # ---- [2. CORE PARSE] ----
  s <- gsub("[;\t\r\n]+|,+", " ", s)
  s <- trimws(gsub(" +", " ", s))
  vals <- as.numeric(strsplit(s, " ", fixed = TRUE)[[1]])

  # ---- [3. OUTPUT GUARD] ----
  if (anyNA(vals)) warning("NA values produced during parsing; check input string")
  vals
}


# ==============================================================================
# [CAP4] CHAPTER 4: PROBABILITY, TOTAL PROBABILITY & BAYES
# ==============================================================================

# ------------------------------------------------------------------------------
# [CAP4-COMB]  pipsa_comb(n, k)
# WHEN TO USE: Unordered selections without repetition: C(n, k) = n! / (k!(n-k)!).
# INPUTS:  n (total items), k (chosen items).
# OUTPUTS: Exact count (numeric).
# DEPENDENCIES: none.
# QUICK CALLS:
#   pipsa_comb(49, 6)
# ------------------------------------------------------------------------------
pipsa_comb <- function(n, k) {
  # ---- [CORE MATH] ----
  choose(n, k)
}

# ------------------------------------------------------------------------------
# [CAP4-PERM]  pipsa_perm(n, k = n)
# WHEN TO USE: Ordered arrangements without repetition: V(n, k) = n! / (n - k)!.
# FORMULA & TRAP:
#   Uses prod((n - k + 1):n) instead of exp(lfactorial(...)) for exact integers.
# INPUTS:  n (non-negative integer), k (integer 0 <= k <= n; default n for n!).
# OUTPUTS: Exact integer count.
# DEPENDENCIES: none.
# QUICK CALLS:
#   pipsa_perm(20, 10)   # 670442572800
#   pipsa_perm(10)       # 3628800
# ------------------------------------------------------------------------------
pipsa_perm <- function(n, k = n) {
  # ---- [1. GUARDS] ----
  if (n < 0 || n != round(n) || k != round(k)) stop("n and k must be integers with n >= 0")

  # ---- [2. CORE MATH] ----
  if (k < 0 || k > n) return(0)
  if (k == 0) return(1)
  prod((n - k + 1):n)
}

# ------------------------------------------------------------------------------
# [CAP4-HYPERGEOM]  pipsa_hypergeom(N, K, n, k)
# WHEN TO USE: Sampling WITHOUT replacement (urns, lotteries, batch inspection).
# FORMULA & TRAP:
#   P(X = k) = C(K, k) * C(N - K, n - k) / C(N, n).
# INPUTS:  N (population size), K (total successes in pop), n (sample draws),
#          k (observed successes, scalar or vector).
# OUTPUTS: Probability P(X = k).
# DEPENDENCIES: none.
# QUICK CALLS:
#   pipsa_hypergeom(N = 20, K = 3, n = 4, k = 1)   # 0.4210526
# ------------------------------------------------------------------------------
pipsa_hypergeom <- function(N, K, n, k) {
  # ---- [1. GUARDS] ----
  if (N < 1 || K < 0 || K > N || n < 0 || n > N) stop("Invalid N, K, or n for hypergeometric")

  # ---- [2. CORE MATH] ----
  dhyper(k, K, N - K, n)
}

# ------------------------------------------------------------------------------
# [CAP4-EVENTS]  pipsa_events(pA, pB, pAB)
# WHEN TO USE: Union, conditionals and independence check for two events A, B.
# FORMULA & TRAP:
#   P(A U B) = P(A) + P(B) - P(A n B); independent iff P(A n B) = P(A) * P(B).
# INPUTS:  pA, pB, pAB (probabilities in [0, 1]).
# OUTPUTS: list($p_union, $pA_given_B, $pB_given_A, $p_only_A, $p_only_B,
#               $p_neither, $independent).
# DEPENDENCIES: none.
# QUICK CALLS:
#   pipsa_events(pA = 6/8, pB = 4/8, pAB = 3/8)
# ------------------------------------------------------------------------------
pipsa_events <- function(pA, pB, pAB) {
  # ---- [1. GUARDS] ----
  if (any(c(pA, pB, pAB) < 0) || any(c(pA, pB, pAB) > 1)) stop("All probabilities must be in [0, 1]")
  if (pAB > min(pA, pB) + 1e-12) stop("pAB cannot exceed min(pA, pB)")
  if (pA + pB - pAB > 1 + 1e-12) stop("Invalid probabilities: P(A U B) > 1")

  # ---- [2. CORE MATH] ----
  p_union     <- pA + pB - pAB
  pA_given_B  <- if (pB > 0) pAB / pB else NA_real_
  pB_given_A  <- if (pA > 0) pAB / pA else NA_real_
  independent <- abs(pAB - pA * pB) < 1e-9

  # ---- [3. OUTPUT] ----
  list(
    p_union = p_union, pA_given_B = pA_given_B, pB_given_A = pB_given_A,
    p_only_A = pA - pAB, p_only_B = pB - pAB, p_neither = 1 - p_union,
    independent = independent
  )
}

# ------------------------------------------------------------------------------
# [CAP4-TOTAL]  pipsa_total_prob(priors, conds)
# WHEN TO USE: Theorem of Total Probability P(B) = sum( P(A_i) * P(B | A_i) ).
# INPUTS:  priors = c(P(A1), ...), conds = c(P(B|A1), ...).
# OUTPUTS: Numeric scalar P(B).
# DEPENDENCIES: none.
# QUICK CALLS:
#   pipsa_total_prob(c(0.5, 0.3, 0.2), c(0.03, 0.05, 0.10))
# ------------------------------------------------------------------------------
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

# ------------------------------------------------------------------------------
# [CAP4-BAYES]  pipsa_bayes(priors, conds, names = NULL)
# WHEN TO USE: Full Bayes Theorem for BOTH B and complement not-B.
# FORMULA & TRAP:
#   P(A_i | B) = P(A_i) * P(B | A_i) / P(B).
#   Also computes P(A_i | not B) using 1 - P(B | A_i) and finds the winner.
# INPUTS:  priors = P(A_i), conds = P(B | A_i), names = optional labels.
# OUTPUTS: list($p_B, $p_not_B, $posterior_given_B, $posterior_given_not_B,
#               $most_likely_given_B, $most_likely_given_not_B).
# DEPENDENCIES: none.
# QUICK CALLS:
#   pipsa_bayes(c(1/6, 1/2, 1/3), c(0.18, 0.08, 0.09), c("Arg", "Bel", "Chi"))
# ------------------------------------------------------------------------------
pipsa_bayes <- function(priors, conds, names = NULL) {
  # ---- [1. GUARDS & INPUTS] ----
  if (length(priors) != length(conds)) stop("priors and conds must have equal length")
  if (any(priors < 0) || any(priors > 1) || any(conds < 0) || any(conds > 1)) {
    stop("All probabilities must be in [0, 1]")
  }
  if (abs(sum(priors) - 1) > 1e-6) warning("priors do not add up to 1")
  if (is.null(names)) names <- paste0("A", seq_along(priors))

  # ---- [2. CORE MATH - EDIT HERE] ----
  pB        <- sum(priors * conds)
  p_notB    <- 1 - pB
  post_B    <- if (pB > 0) (priors * conds) / pB else rep(NA_real_, length(priors))
  post_notB <- if (p_notB > 0) (priors * (1 - conds)) / p_notB else rep(NA_real_, length(priors))

  # ---- [3. OUTPUT] ----
  names(post_B)    <- names
  names(post_notB) <- names
  list(
    p_B = pB, p_not_B = p_notB,
    posterior_given_B = post_B,
    posterior_given_not_B = post_notB,
    most_likely_given_B = if (pB > 0) names[which.max(post_B)] else NA_character_,
    most_likely_given_not_B = if (p_notB > 0) names[which.max(post_notB)] else NA_character_
  )
}

# ------------------------------------------------------------------------------
# [CAP4-MISSING-COND]  pipsa_solve_missing_cond(known_priors, known_conds, missing_prior, total_p)
# WHEN TO USE: Solve unknown P(D | A_k) when overall P(D) is given (masks exercise).
# FORMULA & TRAP:
#   P(D | A_k) = ( P(D) - sum_{j != k} P(A_j) * P(D | A_j) ) / P(A_k).
# INPUTS:  known_priors, known_conds, missing_prior (> 0), total_p in [0, 1].
# OUTPUTS: Numeric scalar P(D | A_k).
# DEPENDENCIES: none.
# QUICK CALLS:
#   pipsa_solve_missing_cond(c(1/6, 1/2), c(0.18, 2/25), 1/3, 0.10)  # 0.09
# ------------------------------------------------------------------------------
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

# ------------------------------------------------------------------------------
# [CAP4-DIAGNOSTIC]  pipsa_diagnostic_test(prevalence, sensitivity, specificity)
# WHEN TO USE: Clinical/diagnostic tests (sensitivity = P(+|E), specificity = P(-|not E)).
# INPUTS:  prevalence = P(E), sensitivity = P(+|E), specificity = P(-|not E).
# OUTPUTS: list($p_pos, $p_neg, $ppv_E_given_pos, $npv_notE_given_neg,
#               $false_pos_rate, $false_neg_rate).
# DEPENDENCIES: none.
# QUICK CALLS:
#   pipsa_diagnostic_test(prevalence = 0.10, sensitivity = 0.95, specificity = 0.90)
# ------------------------------------------------------------------------------
pipsa_diagnostic_test <- function(prevalence, sensitivity, specificity) {
  # ---- [1. GUARDS] ----
  if (any(c(prevalence, sensitivity, specificity) < 0) ||
      any(c(prevalence, sensitivity, specificity) > 1)) {
    stop("prevalence, sensitivity and specificity must be in [0, 1]")
  }

  # ---- [2. CORE MATH] ----
  p_pos <- prevalence * sensitivity + (1 - prevalence) * (1 - specificity)
  p_neg <- 1 - p_pos
  ppv   <- if (p_pos > 0) (prevalence * sensitivity) / p_pos else NA_real_
  npv   <- if (p_neg > 0) ((1 - prevalence) * specificity) / p_neg else NA_real_

  # ---- [3. OUTPUT] ----
  list(
    p_pos = p_pos, p_neg = p_neg,
    ppv_E_given_pos = ppv, npv_notE_given_neg = npv,
    false_pos_rate = 1 - specificity, false_neg_rate = 1 - sensitivity
  )
}


# ==============================================================================
# [CAP5-D] CHAPTER 5A: DISCRETE RANDOM VARIABLES & NOTABLE MODELS
# ==============================================================================

# ------------------------------------------------------------------------------
# [CAP5-DISC-TABLE]  pipsa_disc_table(x, p)
# WHEN TO USE: Build sorted discrete probability distribution table (x, p, F).
# INPUTS:  x (distinct numeric values), p (probabilities >= 0 summing to 1).
# OUTPUTS: data.frame with columns x, p, F.
# DEPENDENCIES: none.
# QUICK CALLS:
#   tbl <- pipsa_disc_table(0:2, c(0.25, 0.50, 0.25))
# ------------------------------------------------------------------------------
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

# ------------------------------------------------------------------------------
# [CAP5-DISC-CDF]  pipsa_disc_cdf(dat)
# WHEN TO USE: Generate right-continuous step CDF F(q) = P(X <= q) from table.
# INPUTS:  dat (data.frame with columns x and p).
# OUTPUTS: Function F(q).
# DEPENDENCIES: none.
# QUICK CALLS:
#   F_x <- pipsa_disc_cdf(tbl); F_x(1)
# ------------------------------------------------------------------------------
pipsa_disc_cdf <- function(dat) {
  # ---- [CORE MATH] ----
  dat  <- dat[order(dat$x), ]
  xs   <- dat$x
  cump <- c(0, cumsum(dat$p))
  force(xs)
  force(cump)
  function(q) cump[findInterval(q, xs) + 1]
}

# ------------------------------------------------------------------------------
# [CAP5-DISC-INTERVAL]  pipsa_disc_interval_prob(obj, a, b, include_a, include_b)
# WHEN TO USE: Probability of ANY discrete interval: (a,b), [a,b), (a,b], [a,b].
# FORMULA & TRAP:
#   For discrete F(x), P(a < X <= b) = F(b) - F(a), while
#   P(a <= X < b) = F(b-) - F(a-). Avoids off-by-one errors on step CDFs.
# INPUTS:  obj (data.frame(x,p) OR CDF function F), a, b, include_a, include_b.
# OUTPUTS: Numeric probability in [0, 1].
# DEPENDENCIES: none.
# QUICK CALLS:
#   pipsa_disc_interval_prob(F_x, 0, 2, include_a = FALSE, include_b = TRUE)
# ------------------------------------------------------------------------------
pipsa_disc_interval_prob <- function(obj, a = -Inf, b = Inf,
                                     include_a = TRUE, include_b = TRUE, eps = 1e-9) {
  # ---- [1. GUARDS] ----
  is_tbl <- is.data.frame(obj) && all(c("x", "p") %in% names(obj))
  if (!is_tbl && !is.function(obj)) stop("obj must be a data.frame(x, p) or a CDF function")

  # ---- [2. CORE MATH - EDIT HERE] ----
  if (a > b || (a == b && (!include_a || !include_b))) return(0)

  if (is_tbl) {
    ok_a <- if (include_a) obj$x >= a - eps else obj$x > a + eps
    ok_b <- if (include_b) obj$x <= b + eps else obj$x < b - eps
    return(sum(obj$p[ok_a & ok_b]))
  }

  upper <- if (is.infinite(b) && b > 0) 1 else if (include_b) obj(b) else obj(b - eps)
  lower <- if (is.infinite(a) && a < 0) 0 else if (include_a) obj(a - eps) else obj(a)
  max(0, upper - lower)
}

# ------------------------------------------------------------------------------
# [CAP5-DISC-STATS]  pipsa_disc_popstats(dat)
# WHEN TO USE: Full population stats for any discrete distribution table.
# FORMULA & TRAP:
#   Median averages x_i and x_(i+1) when F(x_i) == 0.5 (UMA/pipsa5 convention).
# INPUTS:  dat (data.frame with columns x and p).
# OUTPUTS: 1-row data.frame (expectedval, variance, std_dev, cv, median, mode,
#          q1, q3, iqr, skewness, kurtosis).
# DEPENDENCIES: none.
# QUICK CALLS:
#   pipsa_disc_popstats(tbl)
# ------------------------------------------------------------------------------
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
  tol  <- 1e-9
  dat  <- dat[order(dat$x), ]
  n    <- nrow(dat)
  cump <- cumsum(dat$p)

  mu  <- sum(dat$x * dat$p)
  dev <- dat$x - mu
  v   <- sum(dev^2 * dat$p)
  s   <- sqrt(max(0, v))
  m3  <- sum(dev^3 * dat$p)
  m4  <- sum(dev^4 * dat$p)
  cv  <- if (abs(mu) <= tol * max(1, max(abs(dat$x)))) NA_real_ else s / abs(mu)

  first_ge <- function(prob) which(cump >= prob - tol)[1]
  quant    <- function(prob) { idx <- first_ge(prob); if (is.na(idx)) NA_real_ else dat$x[idx] }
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

# ------------------------------------------------------------------------------
# [CAP5-DISC-DIST]  pipsa_disc_dist(type, ..., max_table_size = 10000)
# WHEN TO USE: All-in-one notable discrete distributions (UMA conventions).
# FORMULA & TRAP:
#   - "uniform":   a, b (or explicit vector a)
#   - "bernoulli": p
#   - "binomial":  n, p
#   - "geometric": p, max_k (UMA support {1, 2, ...}, E = 1/p, Var = (1-p)/p^2)
#   - "poisson":   lambda, max_k
#   Safe for huge n / tiny p (skips table when support > max_table_size).
#   Tail cutoff is 1e-14 so $metrics has no truncation bias.
# INPUTS:  type and distribution parameters (positional or named in any order).
# OUTPUTS: list($type, $d, $cdf, $prob_interval, $theoretical, $pmf, $metrics).
# DEPENDENCIES: none (optional: pipsa_disc_popstats if you want $metrics).
# QUICK CALLS:
#   d <- pipsa_disc_dist("binomial", n = 10, p = 0.3); d$cdf(3)
#   d <- pipsa_disc_dist("geometric", p = 0.25); d$d(2)
#   d <- pipsa_disc_dist("uniform", 1, 6); d$theoretical
# ------------------------------------------------------------------------------
pipsa_disc_dist <- function(type, ..., max_table_size = 10000) {
  # ===================== [1. GUARDS & INPUTS - DO NOT EDIT] =====================
  type <- match.arg(type, c("uniform", "bernoulli", "binomial", "geometric", "poisson"))
  args <- list(...)
  nm   <- names(args)
  if (is.null(nm)) nm <- rep("", length(args))
  pos  <- args[nm == ""]
  pick <- function(name, required = TRUE, default = NULL) {
    if (!is.null(args[[name]])) return(args[[name]])
    if (length(pos) > 0) { val <- pos[[1]]; pos <<- pos[-1]; return(val) }
    if (required) stop("pipsa_disc_dist: missing required argument '", name, "'")
    default
  }

  if (type == "uniform") {
    a <- pick("a"); b <- pick("b", required = FALSE, default = NULL)
    if (is.null(b)) {
      if (anyDuplicated(a)) stop("uniform support vector 'a' must have unique values")
    } else if (a != round(a) || b != round(b) || a > b) {
      stop("uniform requires integers a <= b")
    }
  } else if (type == "bernoulli") {
    p <- pick("p")
    if (p < 0 || p > 1) stop("p must be in [0, 1]")
  } else if (type == "binomial") {
    n <- pick("n"); p <- pick("p")
    if (n < 1 || n != round(n)) stop("n must be a positive integer")
    if (p < 0 || p > 1) stop("p must be in [0, 1]")
  } else if (type == "geometric") {
    p <- pick("p"); max_k <- pick("max_k", required = FALSE, default = NULL)
    if (p <= 0 || p > 1) stop("p must be in (0, 1]")
  } else {
    lambda <- pick("lambda"); max_k <- pick("max_k", required = FALSE, default = NULL)
    if (lambda <= 0) stop("lambda must be > 0")
  }

  # ===================== [2. CORE MATH - EDIT HERE] =============================
  if (type == "uniform") {
    xs   <- if (is.null(b)) sort(a) else a:b
    k    <- length(xs)
    d_fn <- function(x) ifelse(x %in% xs, 1 / k, 0)
    p_fn <- function(q) sapply(q, function(v) mean(xs <= v))
    mu   <- mean(xs)
    vr   <- mean((xs - mu)^2)
    pmf  <- if (k <= max_table_size) data.frame(x = xs, p = rep(1 / k, k)) else NULL

  } else if (type == "bernoulli") {
    d_fn <- function(x) ifelse(x == 1, p, ifelse(x == 0, 1 - p, 0))
    p_fn <- function(q) ifelse(q < 0, 0, ifelse(q < 1, 1 - p, 1))
    mu   <- p
    vr   <- p * (1 - p)
    pmf  <- data.frame(x = 0:1, p = c(1 - p, p))

  } else if (type == "binomial") {
    d_fn <- function(x) dbinom(x, n, p)
    p_fn <- function(q) pbinom(q, n, p)
    mu   <- n * p
    vr   <- n * p * (1 - p)
    pmf  <- if (n + 1 <= max_table_size) data.frame(x = 0:n, p = dbinom(0:n, n, p)) else NULL

  } else if (type == "geometric") {
    if (is.null(max_k)) max_k <- if (p == 1) 1 else floor(log(1e-14) / log1p(-p)) + 1
    d_fn <- function(x) ifelse(x >= 1 & x == round(x), dgeom(x - 1, p), 0)
    p_fn <- function(q) ifelse(q < 1, 0, pgeom(floor(q) - 1, p))
    mu   <- 1 / p
    vr   <- (1 - p) / p^2
    pmf  <- if (max_k <= max_table_size) data.frame(x = 1:max_k, p = dgeom(0:(max_k - 1), p)) else NULL

  } else {
    if (is.null(max_k)) max_k <- qpois(1e-14, lambda, lower.tail = FALSE) + 1
    d_fn <- function(x) dpois(x, lambda)
    p_fn <- function(q) ppois(q, lambda)
    mu   <- lambda
    vr   <- lambda
    pmf  <- if (max_k + 1 <= max_table_size) data.frame(x = 0:max_k, p = dpois(0:max_k, lambda)) else NULL
  }

  prob_int <- function(a = -Inf, b = Inf, include_a = TRUE, include_b = TRUE, eps = 1e-9) {
    if (a > b || (a == b && (!include_a || !include_b))) return(0)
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


# ==============================================================================
# [CAP5-C] CHAPTER 5B: CONTINUOUS RANDOM VARIABLES (PIECEWISE & SOLVERS)
# ==============================================================================

# ------------------------------------------------------------------------------
# [CAP5-CONT-INT]  pipsa_cont_integrate(f, a, b, breaks = NULL)
# WHEN TO USE: Safe numerical integration for piecewise densities.
# FORMULA & TRAP:
#   Pass interior cut points in breaks (and points near the mass if bounds are
#   infinite, e.g. breaks = c(40, 60) for N(50, 3) on (-Inf, Inf)).
# INPUTS:  f (function), a, b (limits), breaks (optional numeric cut points).
# OUTPUTS: Numeric value of integral from a to b.
# DEPENDENCIES: none.
# QUICK CALLS:
#   pipsa_cont_integrate(f, 0, 2, breaks = 1)
# ------------------------------------------------------------------------------
pipsa_cont_integrate <- function(f, a, b, breaks = NULL) {
  # ---- [CORE MATH] ----
  if (a == b) return(0)
  sgn   <- if (a > b) -1 else 1
  lo    <- min(a, b)
  hi    <- max(a, b)
  f_vec <- Vectorize(f)
  pts   <- sort(unique(c(lo, breaks[breaks > lo & breaks < hi], hi)))

  total <- 0
  for (i in seq_len(length(pts) - 1)) {
    total <- total + integrate(f_vec, pts[i], pts[i + 1], rel.tol = 1e-10)$value
  }
  sgn * total
}

# ------------------------------------------------------------------------------
# [CAP5-CONT-CDF]  pipsa_cont_cdf(pdf, lower, upper, breaks = NULL)
# WHEN TO USE: Build continuous CDF F(x) = P(X <= x) from density f(x).
# INPUTS:  pdf (density function), lower, upper (support bounds), breaks.
# OUTPUTS: Function F(q).
# DEPENDENCIES: pipsa_cont_integrate().
# QUICK CALLS:
#   F_x <- pipsa_cont_cdf(f, lower = 0, upper = 2)
# ------------------------------------------------------------------------------
pipsa_cont_cdf <- function(pdf, lower, upper, breaks = NULL) {
  # ---- [1. GUARDS] ----
  stopifnot(exists("pipsa_cont_integrate", mode = "function"))
  force(pdf); force(lower); force(upper); force(breaks)

  # ---- [2. CORE MATH] ----
  function(q) {
    sapply(q, function(x) {
      if (x <= lower) return(0)
      if (x >= upper) return(1)
      pipsa_cont_integrate(pdf, lower, x, breaks = breaks)
    })
  }
}

# ------------------------------------------------------------------------------
# [CAP5-CONT-PDF-FROM-CDF]  pipsa_cont_pdf_from_cdf(F_cdf, h = 1e-6, lower = -Inf, upper = Inf)
# WHEN TO USE: Numerical density f(x) = F'(x) when the exam gives F(x).
# FORMULA & TRAP:
#   Uses one-sided differences near lower/upper bounds so boundary values are
#   accurate (not halved). Pass lower/upper whenever support is bounded!
# INPUTS:  F_cdf (CDF function), h (step), lower, upper (support bounds).
# OUTPUTS: Function f(x).
# DEPENDENCIES: none.
# QUICK CALLS:
#   f <- pipsa_cont_pdf_from_cdf(F_x, lower = 0, upper = 1)
# ------------------------------------------------------------------------------
pipsa_cont_pdf_from_cdf <- function(F_cdf, h = 1e-6, lower = -Inf, upper = Inf) {
  # ---- [1. GUARDS] ----
  force(F_cdf); force(h); force(lower); force(upper)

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

# ------------------------------------------------------------------------------
# [CAP5-CONT-PROB]  pipsa_cont_prob(cdf, a = -Inf, b = Inf)
# WHEN TO USE: Compute P(a <= X <= b) from continuous CDF F(x).
# INPUTS:  cdf (function), a <= b.
# OUTPUTS: Numeric probability in [0, 1].
# DEPENDENCIES: none.
# QUICK CALLS:
#   pipsa_cont_prob(F_x, 0.5, 1.5)
#   pipsa_cont_prob(F_x, 1.5, Inf)
# ------------------------------------------------------------------------------
pipsa_cont_prob <- function(cdf, a = -Inf, b = Inf) {
  # ---- [1. GUARDS] ----
  if (a > b) stop("Lower bound 'a' must be <= upper bound 'b'")

  # ---- [2. CORE MATH] ----
  if (a == b) return(0)
  vb <- if (is.infinite(b) && b > 0) 1 else cdf(b)
  va <- if (is.infinite(a) && a < 0) 0 else cdf(a)
  max(0, vb - va)
}

# ------------------------------------------------------------------------------
# [CAP5-CONT-COND]  pipsa_cont_cond_prob(cdf, ev_a, ev_b, cond_a, cond_b)
# WHEN TO USE: ANY continuous conditional prob P(ev_a <= X <= ev_b | cond_a <= X <= cond_b).
# FORMULA & TRAP:
#   P(E | C) = P(E n C) / P(C), where E n C = [max(ev_a, cond_a), min(ev_b, cond_b)].
# INPUTS:  cdf, ev_a, ev_b (event interval), cond_a, cond_b (condition interval).
# OUTPUTS: Numeric conditional probability.
# DEPENDENCIES: none (self-contained).
# QUICK CALLS:
#   pipsa_cont_cond_prob(F_x, -Inf, 1, 0.5, Inf)   # P(X <= 1 | X >= 0.5)
#   pipsa_cont_cond_prob(F_x, -Inf, Me, -Inf, mu)  # P(X <= Me | X <= mu)
# ------------------------------------------------------------------------------
pipsa_cont_cond_prob <- function(cdf, ev_a = -Inf, ev_b = Inf,
                                 cond_a = -Inf, cond_b = Inf) {
  # ---- [1. GUARDS] ----
  if (ev_a > ev_b) stop("ev_a must be <= ev_b")
  if (cond_a > cond_b) stop("cond_a must be <= cond_b")

  # ---- [2. CORE MATH] ----
  prob_span <- function(lo, hi) {
    if (lo >= hi) return(0)
    vb <- if (is.infinite(hi) && hi > 0) 1 else cdf(hi)
    va <- if (is.infinite(lo) && lo < 0) 0 else cdf(lo)
    max(0, vb - va)
  }

  p_cond  <- prob_span(cond_a, cond_b)
  if (p_cond <= 0) return(NA_real_)
  p_inter <- prob_span(max(ev_a, cond_a), min(ev_b, cond_b))
  p_inter / p_cond
}

# ------------------------------------------------------------------------------
# [CAP5-CONT-QUANTILE]  pipsa_cont_quantile(cdf, p, lower, upper)
# WHEN TO USE: Find quantile x with F(x) = p (median p = 0.5, Q1 = 0.25, P85 = 0.85).
# INPUTS:  cdf (function), p in (0, 1), lower, upper (support bounds).
# OUTPUTS: Numeric quantile x.
# DEPENDENCIES: none.
# QUICK CALLS:
#   pipsa_cont_quantile(F_x, 0.50, 0, 2)
# ------------------------------------------------------------------------------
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

# ------------------------------------------------------------------------------
# [CAP5-CONT-STATS]  pipsa_cont_popstats(pdf, lower, upper, breaks = NULL)
# WHEN TO USE: Complete stats for a continuous PDF f(x) on [lower, upper].
# FORMULA & TRAP:
#   Checks that integral(pdf) == 1 and warns if not (catches missing k or mass
#   far from 0 on infinite bounds). Pass breaks near the mass if bounds are Inf.
# INPUTS:  pdf (function), lower, upper, breaks (optional interior cut points).
# OUTPUTS: 1-row data.frame (expectedval, variance, std_dev, median, q1, q3,
#          iqr, mode, skewness, kurtosis).
# DEPENDENCIES: pipsa_cont_integrate(), pipsa_cont_cdf(), pipsa_cont_quantile().
# QUICK CALLS:
#   pipsa_cont_popstats(f, lower = 0, upper = 2)
#   pipsa_cont_popstats(f_piecewise, lower = 0, upper = 5/3, breaks = 1)
# ------------------------------------------------------------------------------
pipsa_cont_popstats <- function(pdf, lower, upper, breaks = NULL) {
  # ---- [1. GUARDS] ----
  stopifnot(exists("pipsa_cont_integrate", mode = "function"))
  stopifnot(exists("pipsa_cont_cdf", mode = "function"))
  stopifnot(exists("pipsa_cont_quantile", mode = "function"))

  f_vec <- Vectorize(pdf)
  tot <- pipsa_cont_integrate(f_vec, lower, upper, breaks)
  if (abs(tot - 1) > 1e-6) {
    warning("pdf integrates to ", tot,
            " (not 1): check constant k/limits; for infinite bounds pass breaks near the mass")
  }
  if (tot < 1e-6) {
    return(data.frame(
      expectedval = NA_real_, variance = NA_real_, std_dev = NA_real_,
      median = NA_real_, q1 = NA_real_, q3 = NA_real_, iqr = NA_real_,
      mode = NA_real_, skewness = NA_real_, kurtosis = NA_real_
    ))
  }

  # ---- [2. CORE MATH - EDIT HERE] ----
  mu  <- pipsa_cont_integrate(function(x) x * f_vec(x), lower, upper, breaks)
  ex2 <- pipsa_cont_integrate(function(x) x^2 * f_vec(x), lower, upper, breaks)
  v   <- ex2 - mu^2
  s   <- sqrt(max(0, v))
  m3  <- pipsa_cont_integrate(function(x) (x - mu)^3 * f_vec(x), lower, upper, breaks)
  m4  <- pipsa_cont_integrate(function(x) (x - mu)^4 * f_vec(x), lower, upper, breaks)

  F_cdf <- pipsa_cont_cdf(f_vec, lower, upper, breaks)
  q1    <- pipsa_cont_quantile(F_cdf, 0.25, lower, upper)
  med   <- pipsa_cont_quantile(F_cdf, 0.50, lower, upper)
  q3    <- pipsa_cont_quantile(F_cdf, 0.75, lower, upper)

  if (is.finite(lower) && is.finite(upper)) {
    grid     <- seq(lower, upper, length.out = 2001)
    vals     <- f_vec(grid)
    i_max    <- which.max(vals)
    lo_m     <- grid[max(1, i_max - 2)]
    hi_m     <- grid[min(length(grid), i_max + 2)]
    opt      <- optimize(f_vec, c(lo_m, hi_m), maximum = TRUE, tol = 1e-10)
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

# ------------------------------------------------------------------------------
# [CAP5-FIND-K-SCALE]  pipsa_find_k_scale(g, lower, upper, breaks = NULL)
# WHEN TO USE: Find constant k such that f(x) = k * g(x) integrates to 1.
# INPUTS:  g (unnormalized density), lower, upper, breaks.
# OUTPUTS: Numeric constant k.
# DEPENDENCIES: pipsa_cont_integrate().
# QUICK CALLS:
#   k <- pipsa_find_k_scale(function(x) x^2, 0, 2)   # 3/8 = 0.375
# ------------------------------------------------------------------------------
pipsa_find_k_scale <- function(g, lower, upper, breaks = NULL) {
  # ---- [1. GUARDS] ----
  stopifnot(exists("pipsa_cont_integrate", mode = "function"))

  # ---- [2. CORE MATH] ----
  area <- pipsa_cont_integrate(g, lower, upper, breaks)
  if (area <= 0) stop("Integral of g(x) is <= 0; cannot normalize")
  1 / area
}

# ------------------------------------------------------------------------------
# [CAP5-FIND-UPPER-PDF]  pipsa_find_upper_from_pdf(f, lower, search_upper = 100, breaks = NULL)
# WHEN TO USE: Find upper limit a such that integral(f(x), lower, a) = 1.
# INPUTS:  f (density), lower (fixed start), search_upper (max search value), breaks.
# OUTPUTS: Numeric upper limit a.
# DEPENDENCIES: pipsa_cont_integrate().
# QUICK CALLS:
#   pipsa_find_upper_from_pdf(function(x) 1 / x, lower = 1, search_upper = 10)  # e
# ------------------------------------------------------------------------------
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

# ------------------------------------------------------------------------------
# [CAP5-FIND-UPPER-CDF]  pipsa_find_upper_from_cdf(F_raw, lower, search_upper = 100, grid_n = 2000)
# WHEN TO USE: Find smallest k > lower with F_raw(k) = 1 (handles tangent roots!).
# FORMULA & TRAP:
#   Tangent roots (e.g. F(x) = x(2-x) or x(6-x)/9) touch 1 without crossing.
#   Rounds tangent fallback to 7 decimals so exact roots survive trunc4 cleanly.
# INPUTS:  F_raw (unclamped formula of F on the interval), lower, search_upper.
# OUTPUTS: Numeric upper limit k.
# DEPENDENCIES: none.
# QUICK CALLS:
#   pipsa_find_upper_from_cdf(function(x) x * (2 - x), lower = 0, search_upper = 5)
# ------------------------------------------------------------------------------
pipsa_find_upper_from_cdf <- function(F_raw, lower, search_upper = 100, grid_n = 2000) {
  # ---- [CORE MATH] ----
  F_vec <- Vectorize(F_raw)
  xs    <- seq(lower + 1e-8, search_upper, length.out = grid_n)
  ys    <- F_vec(xs) - 1

  # Case A: First sign crossing
  idx <- which(ys[-length(ys)] * ys[-1] <= 0)
  if (length(idx) > 0) {
    i <- idx[1]
    return(uniroot(function(x) F_raw(x) - 1, c(xs[i], xs[i + 1]), tol = 1e-10)$root)
  }

  # Case B: Tangent root fallback
  i_min <- which.min(abs(ys))
  lo    <- xs[max(1, i_min - 2)]
  hi    <- xs[min(grid_n, i_min + 2)]
  opt   <- optimize(function(x) (F_raw(x) - 1)^2, c(lo, hi), tol = 1e-12)

  # ---- [OUTPUT GUARD] ----
  if (opt$objective > 1e-6) stop("No root found where F_raw(k) = 1 inside (lower, search_upper]")
  round(opt$minimum, 7)
}

# ------------------------------------------------------------------------------
# [CAP5-FIND-C-PROB]  pipsa_find_c_for_prob(cdf, a, target_prob, lower, upper)
# WHEN TO USE: Find c such that P(a <= X <= c) = target_prob (no manual polyroot).
# INPUTS:  cdf, a (start), target_prob in (0, 1), lower, upper.
# OUTPUTS: Numeric threshold c.
# DEPENDENCIES: pipsa_cont_quantile().
# QUICK CALLS:
#   pipsa_find_c_for_prob(F_x, a = 0.75, target_prob = 0.5, lower = 0, upper = 3)
# ------------------------------------------------------------------------------
pipsa_find_c_for_prob <- function(cdf, a, target_prob, lower, upper) {
  # ---- [1. GUARDS] ----
  stopifnot(exists("pipsa_cont_quantile", mode = "function"))
  target_F <- cdf(a) + target_prob
  if (target_F < -1e-9 || target_F > 1 + 1e-9) stop("target_prob is unreachable starting from a")

  # ---- [2. CORE MATH] ----
  target_F <- min(1 - 1e-12, max(1e-12, target_F))
  pipsa_cont_quantile(cdf, target_F, max(lower, a), upper)
}


# ==============================================================================
# [CAP5-N] CHAPTER 5C: NORMAL, CLT & DISCRETE APPROXIMATIONS
# ==============================================================================

# ------------------------------------------------------------------------------
# [CAP5-NORMAL-PROB]  pipsa_normal_prob(mu, sigma, a = -Inf, b = Inf)
# WHEN TO USE: Compute P(a <= X <= b) for X ~ N(mu, sigma).
# INPUTS:  mu (mean), sigma (> 0, SD), a <= b.
# OUTPUTS: Numeric probability.
# DEPENDENCIES: none.
# QUICK CALLS:
#   pipsa_normal_prob(60, 10, a = 39, b = 80)
# ------------------------------------------------------------------------------
pipsa_normal_prob <- function(mu, sigma, a = -Inf, b = Inf) {
  # ---- [1. GUARDS] ----
  if (sigma <= 0) stop("sigma must be > 0")
  if (a > b) stop("Lower bound 'a' must be <= upper bound 'b'")

  # ---- [2. CORE MATH] ----
  pnorm(b, mu, sigma) - pnorm(a, mu, sigma)
}

# ------------------------------------------------------------------------------
# [CAP5-NORMAL-SIGMA]  pipsa_normal_find_sigma(mu, a, b, central_prob)
# WHEN TO USE: Find sigma knowing mu and symmetric interval [a, b] holding central_prob.
# INPUTS:  mu, a, b (symmetric around mu), central_prob in (0, 1).
# OUTPUTS: Numeric sigma (SD).
# DEPENDENCIES: none.
# QUICK CALLS:
#   pipsa_normal_find_sigma(mu = 110, a = 85, b = 135, central_prob = 0.99)
# ------------------------------------------------------------------------------
pipsa_normal_find_sigma <- function(mu, a, b, central_prob) {
  # ---- [1. GUARDS] ----
  if (central_prob <= 0 || central_prob >= 1) stop("central_prob must be in (0, 1)")
  if (a >= b) stop("a must be < b")
  if (abs((a + b) / 2 - mu) > 1e-6) stop("Interval [a, b] must be symmetric around mu")

  # ---- [2. CORE MATH] ----
  z <- qnorm((1 + central_prob) / 2)
  (b - mu) / z
}

# ------------------------------------------------------------------------------
# [CAP5-NORMAL-PARAMS]  pipsa_normal_find_params(x1, p1, x2, p2)
# WHEN TO USE: Deduce BOTH (mu, sigma) from any two percentiles P(X<=x1)=p1, P(X<=x2)=p2.
# FORMULA & TRAP:
#   z1 = (x1 - mu)/sigma, z2 = (x2 - mu)/sigma -> sigma = (x2 - x1)/(z2 - z1).
# INPUTS:  x1, p1, x2, p2 (with x1 != x2 and p1, p2 in (0, 1), p1 != p2).
# OUTPUTS: Named vector c(mu = ..., sigma = ...).
# DEPENDENCIES: none.
# QUICK CALLS:
#   pipsa_normal_find_params(x1 = 26.5667, p1 = 0.25, x2 = 41.094, p2 = 0.85)
# ------------------------------------------------------------------------------
pipsa_normal_find_params <- function(x1, p1, x2, p2) {
  # ---- [1. GUARDS] ----
  if (p1 <= 0 || p1 >= 1 || p2 <= 0 || p2 >= 1 || p1 == p2) {
    stop("p1 and p2 must be distinct probabilities in (0, 1)")
  }

  # ---- [2. CORE MATH] ----
  z1    <- qnorm(p1)
  z2    <- qnorm(p2)
  sigma <- (x2 - x1) / (z2 - z1)
  if (sigma <= 0) stop("Inconsistent percentiles: implied sigma <= 0")
  mu    <- x1 - z1 * sigma

  # ---- [3. OUTPUT] ----
  c(mu = mu, sigma = sigma)
}

# ------------------------------------------------------------------------------
# [CAP5-CLT]  pipsa_clt_prob(mu, sigma, n, mode = c("sum", "mean"), a = -Inf, b = Inf)
# WHEN TO USE: Central Limit Theorem for Sn = sum(X_i) or Xbar = mean(X_i).
# FORMULA & TRAP:
#   Sum:  Sn   ~ N(n * mu, sigma * sqrt(n)).
#   Mean: Xbar ~ N(mu, sigma / sqrt(n)).
# INPUTS:  mu, sigma (> 0), n (>= 1), mode ("sum" or "mean"), a <= b.
# OUTPUTS: list($mean, $sd, $prob).
# DEPENDENCIES: none.
# QUICK CALLS:
#   pipsa_clt_prob(1.2, sqrt(0.4), n = 10, mode = "sum", a = 10, b = Inf)
# ------------------------------------------------------------------------------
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

# ------------------------------------------------------------------------------
# [CAP5-APPROX-BINOM]  pipsa_approx_binomial(n, p, a = 0, b = n, include_a = TRUE, include_b = TRUE)
# WHEN TO USE: Compare Exact Binomial vs Poisson / Normal (+ continuity correction).
# FORMULA & TRAP:
#   n > 30 & (np < 5 or nq < 5) -> Poisson; n > 30 & np >= 5 & nq >= 5 -> Normal + CC.
# INPUTS:  n, p in [0,1], interval [a, b] with include_a/include_b.
# OUTPUTS: list($recommended, $approx, $exact, $normal_cc, $err_normal_cc,
#               $poisson, $err_poisson).
# DEPENDENCIES: none.
# QUICK CALLS:
#   pipsa_approx_binomial(200, 0.01, a = 5, b = Inf, include_a = FALSE)
#   pipsa_approx_binomial(200, 0.10, a = 5, b = Inf, include_a = FALSE)
# ------------------------------------------------------------------------------
pipsa_approx_binomial <- function(n, p, a = 0, b = n, include_a = TRUE, include_b = TRUE) {
  # ---- [1. GUARDS] ----
  if (n < 1 || n != round(n)) stop("n must be a positive integer")
  if (p < 0 || p > 1) stop("p must be in [0, 1]")

  # ---- [2. CORE MATH - EDIT HERE] ----
  q      <- 1 - p
  lo_int <- if (is.infinite(a)) 0 else if (include_a) ceiling(a) else floor(a) + 1
  hi_int <- if (is.infinite(b)) n else if (include_b) floor(b) else ceiling(b) - 1

  # Exact Binomial
  if (lo_int > hi_int) {
    exact <- 0
  } else {
    cdf_hi <- pbinom(hi_int, n, p)
    cdf_lo <- if (lo_int > 0) pbinom(lo_int - 1, n, p) else 0
    exact  <- cdf_hi - cdf_lo
  }

  # Normal with continuity correction (+- 0.5)
  if (lo_int > hi_int) {
    norm_cc <- 0
  } else {
    cc_a    <- if (is.infinite(a)) -Inf else lo_int - 0.5
    cc_b    <- if (is.infinite(b)) Inf  else hi_int + 0.5
    mu      <- n * p
    sd_n    <- sqrt(n * p * q)
    norm_cc <- if (sd_n > 0) pnorm(cc_b, mu, sd_n) - pnorm(cc_a, mu, sd_n) else exact
  }

  # Poisson approximation (n > 30 and np < 5 or nq < 5)
  pois_val <- NA_real_
  if (n > 30 && n * p < 5) {
    if (lo_int > hi_int) {
      pois_val <- 0
    } else {
      p_hi     <- ppois(hi_int, n * p)
      p_lo     <- if (lo_int > 0) ppois(lo_int - 1, n * p) else 0
      pois_val <- p_hi - p_lo
    }
  } else if (n > 30 && n * q < 5) {
    if (lo_int > hi_int) {
      pois_val <- 0
    } else {
      y_lo     <- n - hi_int
      y_hi     <- n - lo_int
      p_hi     <- ppois(y_hi, n * q)
      p_lo     <- if (y_lo > 0) ppois(y_lo - 1, n * q) else 0
      pois_val <- p_hi - p_lo
    }
  }

  # ---- [3. OUTPUT] ----
  if (n > 30 && n * p >= 5 && n * q >= 5) {
    rec <- "Normal (with continuity correction)"; approx_val <- norm_cc
  } else if (n > 30 && (n * p < 5 || n * q < 5)) {
    rec <- "Poisson"; approx_val <- pois_val
  } else {
    rec <- "Exact Binomial (n <= 30)"; approx_val <- exact
  }

  list(
    recommended = rec, approx = approx_val, exact = exact,
    normal_cc = norm_cc, err_normal_cc = exact - norm_cc,
    poisson = pois_val, err_poisson = if (is.na(pois_val)) NA_real_ else exact - pois_val
  )
}

# ------------------------------------------------------------------------------
# [CAP5-APPROX-POISSON]  pipsa_approx_poisson(lambda, a = 0, b = Inf, include_a = TRUE, include_b = TRUE)
# WHEN TO USE: Compare Exact Poisson vs Normal N(lambda, sqrt(lambda)) + CC.
# FORMULA & TRAP:
#   Valid when lambda > 10. Uses continuity correction +- 0.5 on integer bounds.
# INPUTS:  lambda (> 0), interval [a, b] with include_a/include_b.
# OUTPUTS: list($recommended, $valid_normal, $approx, $exact, $normal_cc, $error).
# DEPENDENCIES: none.
# QUICK CALLS:
#   pipsa_approx_poisson(400, a = 450, b = Inf, include_a = TRUE)
# ------------------------------------------------------------------------------
pipsa_approx_poisson <- function(lambda, a = 0, b = Inf, include_a = TRUE, include_b = TRUE) {
  # ---- [1. GUARDS] ----
  if (lambda <= 0) stop("lambda must be > 0")

  # ---- [2. CORE MATH - EDIT HERE] ----
  lo_int <- if (is.infinite(a)) 0 else if (include_a) ceiling(a) else floor(a) + 1
  hi_int <- if (is.infinite(b)) Inf else if (include_b) floor(b) else ceiling(b) - 1

  if (lo_int > hi_int) {
    exact   <- 0
    norm_cc <- 0
  } else {
    cdf_hi  <- if (is.infinite(hi_int)) 1 else ppois(hi_int, lambda)
    cdf_lo  <- if (lo_int > 0) ppois(lo_int - 1, lambda) else 0
    exact   <- cdf_hi - cdf_lo
    cc_a    <- if (is.infinite(a)) -Inf else lo_int - 0.5
    cc_b    <- if (is.infinite(b)) Inf  else hi_int + 0.5
    norm_cc <- pnorm(cc_b, lambda, sqrt(lambda)) - pnorm(cc_a, lambda, sqrt(lambda))
  }

  # ---- [3. OUTPUT] ----
  valid <- lambda > 10
  rec   <- if (valid) "Normal (with continuity correction)" else "Exact Poisson (lambda <= 10)"
  list(
    recommended = rec, valid_normal = valid,
    approx = if (valid) norm_cc else exact,
    exact = exact, normal_cc = norm_cc, error = exact - norm_cc
  )
}


# ==============================================================================
# [CAP6-S] CHAPTER 6A: POINT ESTIMATION, SAMPLING DISTRIBUTIONS & SAMPLE SIZE
# ==============================================================================

# ------------------------------------------------------------------------------
# [CAP6-POINT]  pipsa_point_estimators(x, ni = NULL, prop_cond = NULL)
# WHEN TO USE: Unbiased point estimators (mean, quasi-variance s^2, proportion).
# FORMULA & TRAP:
#   R's var(raw) ALREADY divides by n - 1 (quasi-variance). Do NOT rescale it!
# INPUTS:  x (raw vector or values), ni (integer counts), prop_cond (e.g. function(v) v >= 2).
# OUTPUTS: list($n, $mean, $quasivariance, $quasisd, $var_biased, $proportion).
# DEPENDENCIES: none.
# QUICK CALLS:
#   pipsa_point_estimators(0:5, ni = c(10,8,12,9,7,3), prop_cond = function(v) v >= 2)
# ------------------------------------------------------------------------------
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
  m     <- mean(raw)
  qv    <- var(raw)
  vb    <- qv * (n - 1) / n
  p_hat <- if (is.null(prop_cond)) NA_real_ else mean(prop_cond(raw))

  # ---- [3. OUTPUT] ----
  list(n = n, mean = m, quasivariance = qv, quasisd = sqrt(qv),
       var_biased = vb, proportion = p_hat)
}

# ------------------------------------------------------------------------------
# [CAP6-SAMP-MEAN]  pipsa_sampling_mean_prob(mu, n, a, b, sigma, s, s_biased, N)
# WHEN TO USE: Probability for sample mean Xbar: P(a <= Xbar <= b).
# FORMULA & TRAP:
#   sigma known or n > 30 -> Normal; sigma unknown & n <= 30 -> t(n - 1).
#   sigma = pop SD, s = sample quasi-SD (set s_biased = TRUE if s divides by n).
# INPUTS:  mu, n, a <= b, sigma OR s (or sigma_sq / s_sq), s_biased, N (finite pop).
# OUTPUTS: list($dist, $se, $prob).
# DEPENDENCIES: none.
# QUICK CALLS:
#   pipsa_sampling_mean_prob(mu = 6, n = 25, a = -Inf, b = 6.3, sigma = 2)
#   pipsa_sampling_mean_prob(mu = 0, n = 16, a = -8, b = 8, s = 10.85)
# ------------------------------------------------------------------------------
pipsa_sampling_mean_prob <- function(mu, n, a = -Inf, b = Inf,
                                     sigma = NULL, sigma_sq = NULL,
                                     s = NULL, s_sq = NULL,
                                     s_biased = FALSE, N = Inf) {
  # ---- [1. GUARDS & INPUTS] ----
  if (n < 1 || n != round(n)) stop("n must be a positive integer")
  if (a > b) stop("a must be <= b")
  if (is.finite(N) && n > N) stop("Sample size n cannot exceed finite population N")
  if (is.null(sigma) && !is.null(sigma_sq)) sigma <- sqrt(sigma_sq)
  if (is.null(s)     && !is.null(s_sq))     s     <- sqrt(s_sq)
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
    se   <- (sigma / sqrt(n)) * fpc
    prob <- pnorm(b, mu, se) - pnorm(a, mu, se)
    dist <- "Normal (known sigma)"
  } else if (n > 30) {
    se   <- (s / sqrt(n)) * fpc
    prob <- pnorm(b, mu, se) - pnorm(a, mu, se)
    dist <- "Normal (unknown sigma, n > 30)"
  } else {
    se   <- (s / sqrt(n)) * fpc
    pa   <- if (is.infinite(a)) 0 else pt((a - mu) / se, df = n - 1)
    pb   <- if (is.infinite(b)) 1 else pt((b - mu) / se, df = n - 1)
    prob <- pb - pa
    dist <- paste0("t(", n - 1, ")")
  }

  # ---- [3. OUTPUT] ----
  list(dist = dist, se = se, prob = prob)
}

# ------------------------------------------------------------------------------
# [CAP6-SAMP-VAR]  pipsa_sampling_var_prob(sigma_sq, n, s2_low, s2_high, sigma, s_biased)
# WHEN TO USE: Probability for sample variance S^2: P(s2_low <= S^2 <= s2_high).
# FORMULA & TRAP:
#   Quasi-variance S^2: (n - 1) * S^2 / sigma^2 ~ Chi-square(n - 1).
#   Biased variance S_n^2 (s_biased = TRUE): n * S_n^2 / sigma^2 ~ Chi-square(n - 1).
#   Pass sigma_sq (variance) OR sigma (SD). Alias sigma2 also accepted for variance.
# INPUTS:  sigma_sq (or sigma / sigma2), n (>= 2), s2_low <= s2_high, s_biased.
# OUTPUTS: list($df, $prob).
# DEPENDENCIES: none.
# QUICK CALLS:
#   pipsa_sampling_var_prob(sigma = 1200, n = 25, s2_low = 2500, s2_high = Inf)
# ------------------------------------------------------------------------------
pipsa_sampling_var_prob <- function(sigma_sq = NULL, n, s2_low = 0, s2_high = Inf,
                                    sigma = NULL, sigma2 = NULL, s_biased = FALSE) {
  # ---- [1. GUARDS & INPUTS] ----
  if (is.null(sigma_sq) && !is.null(sigma2)) sigma_sq <- sigma2
  if (is.null(sigma_sq) && !is.null(sigma))  sigma_sq <- sigma^2
  if (is.null(sigma_sq) || sigma_sq <= 0) stop("Provide positive sigma_sq (variance) or sigma (SD)")
  if (n < 2 || n != round(n)) stop("n must be an integer >= 2")
  if (s2_low > s2_high) stop("s2_low must be <= s2_high")

  # ---- [2. CORE MATH] ----
  df   <- n - 1
  mult <- if (s_biased) n else (n - 1)
  pa   <- if (s2_low <= 0) 0 else pchisq(mult * s2_low / sigma_sq, df)
  pb   <- if (is.infinite(s2_high)) 1 else pchisq(mult * s2_high / sigma_sq, df)

  # ---- [3. OUTPUT] ----
  list(df = df, prob = pb - pa)
}

# ------------------------------------------------------------------------------
# [CAP6-N-MEAN]  pipsa_sample_size_mean(E, alpha = 0.05, sigma, N = Inf, current_n = 0, conf = NULL)
# WHEN TO USE: Minimum sample size n for mean with max error E at confidence 1-alpha.
# FORMULA & TRAP:
#   n0 = (z_(alpha/2) * sigma / E)^2; finite pop: N * n0 / (N - 1 + n0). Always ceiling().
# INPUTS:  E (> 0), alpha (or conf = 0.95), sigma (> 0), N, current_n.
# OUTPUTS: list($n_exact, $n_required, $additional_needed).
# DEPENDENCIES: none.
# QUICK CALLS:
#   pipsa_sample_size_mean(E = 1.2, conf = 0.95, sigma = 10, current_n = 144)
# ------------------------------------------------------------------------------
pipsa_sample_size_mean <- function(E, alpha = 0.05, sigma, N = Inf,
                                   current_n = 0, conf = NULL) {
  # ---- [1. GUARDS] ----
  if (!is.null(conf)) alpha <- 1 - conf
  if (!is.numeric(alpha) || length(alpha) != 1 || alpha <= 0 || alpha >= 1) {
    stop("alpha must be a scalar in (0, 1); alpha = 1 - conf")
  }
  if (E <= 0 || sigma <= 0) stop("E and sigma must be > 0")

  # ---- [2. CORE MATH] ----
  z     <- qnorm(1 - alpha / 2)
  n0    <- (z * sigma / E)^2
  n_req <- if (is.finite(N)) ceiling((N * n0) / (N - 1 + n0)) else ceiling(n0)

  # ---- [3. OUTPUT] ----
  list(n_exact = n0, n_required = n_req, additional_needed = max(0, n_req - current_n))
}

# ------------------------------------------------------------------------------
# [CAP6-N-PROP]  pipsa_sample_size_prop(E, alpha = 0.05, p = 0.5, N = Inf, current_n = 0, conf = NULL)
# WHEN TO USE: Minimum sample size n for proportion with max error E (p = 0.5 worst case).
# INPUTS:  E (> 0), alpha (or conf = 0.95), p in (0, 1), N, current_n.
# OUTPUTS: list($n_exact, $n_required, $additional_needed).
# DEPENDENCIES: none.
# QUICK CALLS:
#   pipsa_sample_size_prop(E = 0.03, conf = 0.95)
# ------------------------------------------------------------------------------
pipsa_sample_size_prop <- function(E, alpha = 0.05, p = 0.5, N = Inf,
                                   current_n = 0, conf = NULL) {
  # ---- [1. GUARDS] ----
  if (!is.null(conf)) alpha <- 1 - conf
  if (!is.numeric(alpha) || length(alpha) != 1 || alpha <= 0 || alpha >= 1) {
    stop("alpha must be a scalar in (0, 1); alpha = 1 - conf")
  }
  if (E <= 0 || p <= 0 || p >= 1) stop("E must be > 0 and p in (0, 1)")

  # ---- [2. CORE MATH] ----
  z     <- qnorm(1 - alpha / 2)
  n0    <- (z^2 * p * (1 - p)) / E^2
  n_req <- if (is.finite(N)) ceiling((N * n0) / (N - 1 + n0)) else ceiling(n0)

  # ---- [3. OUTPUT] ----
  list(n_exact = n0, n_required = n_req, additional_needed = max(0, n_req - current_n))
}


# ==============================================================================
# [CAP6-CI] CHAPTER 6B: CONFIDENCE INTERVALS (ANNEX A COMPLETE)
# Naming rule: sigma* = pop SD, s* = sample SD, *_sq = VARIANCE.
# ==============================================================================

# ------------------------------------------------------------------------------
# [CAP6-CI-MEAN]  pipsa_ci_mean(...)
# WHEN TO USE: Confidence interval for ONE population mean (mu).
# FORMULA & TRAP:
#   sigma known or n > 30 -> xbar +- z_(alpha/2) * se
#   sigma unknown & n<=30 -> xbar +- t_(alpha/2, n-1) * se
#   Use s_biased = TRUE if exam gives biased s_n / s_n^2 (divides by n).
# INPUTS:  alpha (or conf), x (raw) + optional ni, OR (xbar, n, sigma/sigma_sq/s/s_sq), N.
# OUTPUTS: list($method, $estimate, $se, $crit, $margin, $ci).
# DEPENDENCIES: none.
# QUICK CALLS:
#   pipsa_ci_mean(conf = 0.95, x = datos)
#   pipsa_ci_mean(alpha = 0.05, xbar = 160, n = 144, sigma = 10)
# ------------------------------------------------------------------------------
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
    raw  <- if (!is.null(ni)) rep(x, ni) else x
    xbar <- mean(raw); s <- sd(raw); n <- length(raw)
  }
  if (is.null(sigma) && !is.null(sigma_sq)) sigma <- sqrt(sigma_sq)
  if (is.null(s)     && !is.null(s_sq))     s     <- sqrt(s_sq)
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
    se     <- (sigma / sqrt(n)) * fpc
    crit   <- qnorm(1 - alpha / 2)
    method <- "Normal (known sigma)"
  } else if (n > 30) {
    se     <- (s / sqrt(n)) * fpc
    crit   <- qnorm(1 - alpha / 2)
    method <- "Normal (unknown sigma, n > 30)"
  } else {
    se     <- (s / sqrt(n)) * fpc
    crit   <- qt(1 - alpha / 2, n - 1)
    method <- paste0("t(", n - 1, ")")
  }

  margin <- crit * se
  ci     <- c(lower = xbar - margin, upper = xbar + margin)

  # ---- [3. OUTPUT] ----
  list(method = method, estimate = xbar, se = se, crit = crit, margin = margin, ci = ci)
}

# ------------------------------------------------------------------------------
# [CAP6-CI-VAR]  pipsa_ci_variance(...)
# WHEN TO USE: Confidence interval for ONE population variance (sigma^2) and SD (sigma).
# FORMULA & TRAP:
#   [(n - 1)*s^2 / chi2_(1 - alpha/2, n-1) , (n - 1)*s^2 / chi2_(alpha/2, n-1)].
#   Accepts s (SD), s_sq (variance), or s2 (alias for variance).
# INPUTS:  alpha (or conf), x + optional ni, OR (s / s_sq / s2, n), s_biased.
# OUTPUTS: list($s_sq, $df, $ci, $ci_variance, $ci_sd).
# DEPENDENCIES: none.
# QUICK CALLS:
#   pipsa_ci_variance(conf = 0.95, x = datos)
#   pipsa_ci_variance(alpha = 0.05, s = 2.1, n = 15)
# ------------------------------------------------------------------------------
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
    raw  <- if (!is.null(ni)) rep(x, ni) else x
    s_sq <- var(raw); n <- length(raw)
  }
  if (is.null(s_sq) && !is.null(s2)) s_sq <- s2
  if (is.null(s_sq) && !is.null(s))  s_sq <- s^2
  if (is.null(n) || n < 2) stop("n must be >= 2")
  if (is.null(s_sq) || s_sq <= 0) stop("Provide positive s or s_sq (variance)")
  if (s_biased && is.null(x)) s_sq <- s_sq * n / (n - 1)

  # ---- [2. CORE MATH] ----
  df     <- n - 1
  num    <- df * s_sq
  ci_var <- c(
    lower = num / qchisq(1 - alpha / 2, df),
    upper = num / qchisq(alpha / 2, df)
  )

  # ---- [3. OUTPUT] ----
  list(s_sq = s_sq, df = df, ci = ci_var, ci_variance = ci_var, ci_sd = sqrt(ci_var))
}

# ------------------------------------------------------------------------------
# [CAP6-CI-PROP]  pipsa_ci_proportion(alpha = 0.05, n, p_hat = NULL, successes = NULL, conf = NULL)
# WHEN TO USE: Confidence interval for ONE population proportion p.
# FORMULA & TRAP:
#   p_hat +- z_(alpha/2) * sqrt(p_hat * (1 - p_hat) / n).
# INPUTS:  alpha (or conf), n, p_hat OR successes.
# OUTPUTS: list($p_hat, $se, $crit, $margin, $ci).
# DEPENDENCIES: none.
# QUICK CALLS:
#   pipsa_ci_proportion(alpha = 0.05, n = 500, p_hat = 0.43)
#   pipsa_ci_proportion(conf = 0.95, n = 150, successes = 27)
# ------------------------------------------------------------------------------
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
  se     <- sqrt(p_hat * (1 - p_hat) / n)
  crit   <- qnorm(1 - alpha / 2)
  margin <- crit * se
  ci     <- c(lower = p_hat - margin, upper = p_hat + margin)

  # ---- [3. OUTPUT] ----
  list(p_hat = p_hat, se = se, crit = crit, margin = margin, ci = ci)
}

# ------------------------------------------------------------------------------
# [CAP6-CI-POISSON]  pipsa_ci_poisson(alpha = 0.05, x = NULL, ni = NULL, lambda_hat = NULL, n = NULL, conf = NULL)
# WHEN TO USE: Confidence interval for Poisson parameter lambda (large n).
# FORMULA & TRAP:
#   lambda_hat +- z_(alpha/2) * sqrt(lambda_hat / n).
# INPUTS:  alpha (or conf), x + optional ni, OR (lambda_hat, n).
# OUTPUTS: list($lambda_hat, $se, $crit, $margin, $ci).
# DEPENDENCIES: none.
# QUICK CALLS:
#   pipsa_ci_poisson(conf = 0.95, lambda_hat = 3.2, n = 50)
# ------------------------------------------------------------------------------
pipsa_ci_poisson <- function(alpha = 0.05, x = NULL, ni = NULL,
                             lambda_hat = NULL, n = NULL, conf = NULL) {
  # ---- [1. GUARDS & INPUTS] ----
  if (!is.null(conf)) alpha <- 1 - conf
  if (!is.numeric(alpha) || length(alpha) != 1 || alpha <= 0 || alpha >= 1) {
    stop("alpha must be a scalar in (0, 1)")
  }
  if (!is.null(x)) {
    if (anyNA(x) || !all(is.finite(x))) stop("x must be finite numeric with no NA")
    raw        <- if (!is.null(ni)) rep(x, ni) else x
    lambda_hat <- mean(raw); n <- length(raw)
  }
  if (is.null(lambda_hat) || is.null(n) || n < 1 || lambda_hat < 0) {
    stop("Provide valid x or (lambda_hat >= 0, n >= 1)")
  }

  # ---- [2. CORE MATH] ----
  se     <- sqrt(lambda_hat / n)
  crit   <- qnorm(1 - alpha / 2)
  margin <- crit * se
  ci     <- c(lower = lambda_hat - margin, upper = lambda_hat + margin)

  # ---- [3. OUTPUT] ----
  list(lambda_hat = lambda_hat, se = se, crit = crit, margin = margin, ci = ci)
}

# ------------------------------------------------------------------------------
# [CAP6-CI-DIFF-MEANS]  pipsa_ci_diff_means(...)
# WHEN TO USE: CI for mu1 - mu2 (known sigmas, large n, pooled t, Welch UMA, or paired).
# FORMULA & TRAP:
#   Welch UMA df: f = (v1 + v2)^2 / (v1^2/(n1+1) + v2^2/(n2+1)) - 2 (NOT R's t.test!).
#   If equal_var = NULL on small samples, runs preliminary two-sided F test.
#   Naming: sigma1/sigma2 = pop SD, s1/s2 = sample SD, *_sq = VARIANCE.
# INPUTS:  alpha (or conf), x1/x2 + optional ni1/ni2, OR summaries, equal_var, paired.
# OUTPUTS: list($method, $diff, $se, $df, $crit, $margin, $ci, $equal_var, $f_ratio).
# DEPENDENCIES: none (100% self-contained, even for paired = TRUE).
# QUICK CALLS:
#   pipsa_ci_diff_means(alpha = 0.10, x1 = after, x2 = before, equal_var = FALSE)
#   pipsa_ci_diff_means(conf = 0.95, xbar1 = 100, xbar2 = 103, n1 = 50, n2 = 55,
#                       s1_sq = 98, s2_sq = 118.8, s_biased = TRUE)
# ------------------------------------------------------------------------------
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
      xbar1 <- mean(raw1); s1 <- sd(raw1); n1 <- length(raw1)
    }
    if (!is.null(x2)) {
      if (anyNA(x2) || !all(is.finite(x2))) stop("x2 must be finite numeric with no NA")
      raw2 <- if (!is.null(ni2)) rep(x2, ni2) else x2
      xbar2 <- mean(raw2); s2 <- sd(raw2); n2 <- length(raw2)
    }
    if (is.null(sigma1) && !is.null(sigma1_sq)) sigma1 <- sqrt(sigma1_sq)
    if (is.null(sigma2) && !is.null(sigma2_sq)) sigma2 <- sqrt(sigma2_sq)
    if (is.null(s1)     && !is.null(s1_sq))     s1     <- sqrt(s1_sq)
    if (is.null(s2)     && !is.null(s2_sq))     s2     <- sqrt(s2_sq)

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
  df      <- NA_real_

  if (paired) {
    # Case 0: Paired differences d = x1 - x2
    d      <- x1 - x2
    nd     <- length(d)
    diff_m <- mean(d)
    se     <- sd(d) / sqrt(nd)
    if (nd > 30) {
      crit   <- qnorm(1 - alpha / 2)
      method <- "Paired Normal (n > 30)"
    } else {
      df     <- nd - 1
      crit   <- qt(1 - alpha / 2, df)
      method <- paste0("Paired t(", df, ")")
    }
    equal_var <- NA

  } else if (!is.null(sigma1) && !is.null(sigma2)) {
    # Case 1: Known population sigmas
    diff_m <- xbar1 - xbar2
    se     <- sqrt(sigma1^2 / n1 + sigma2^2 / n2)
    crit   <- qnorm(1 - alpha / 2)
    method <- "Normal (known sigmas)"

  } else if (n1 + n2 > 30) {
    # Case 2: Unknown sigmas, large samples (n1 + n2 > 30)
    diff_m <- xbar1 - xbar2
    se     <- sqrt(s1^2 / n1 + s2^2 / n2)
    crit   <- qnorm(1 - alpha / 2)
    method <- "Normal (unknown sigmas, n1 + n2 > 30)"

  } else {
    # Case 3 & 4: Small samples (n1 + n2 <= 30) -> preliminary F if equal_var is NULL
    diff_m  <- xbar1 - xbar2
    f_ratio <- s1^2 / s2^2
    if (is.null(equal_var)) {
      equal_var <- f_ratio >= qf(alpha / 2, n1 - 1, n2 - 1) &&
        f_ratio <= qf(1 - alpha / 2, n1 - 1, n2 - 1)
    }
    if (equal_var) {
      sp     <- sqrt(((n1 - 1) * s1^2 + (n2 - 1) * s2^2) / (n1 + n2 - 2))
      se     <- sp * sqrt(1 / n1 + 1 / n2)
      df     <- n1 + n2 - 2
      crit   <- qt(1 - alpha / 2, df)
      method <- paste0("Pooled t(", df, "), sp = ", sprintf("%.4f", sp))
    } else {
      v1     <- s1^2 / n1
      v2     <- s2^2 / n2
      f_val  <- (v1 + v2)^2 / (v1^2 / (n1 + 1) + v2^2 / (n2 + 1)) - 2
      df     <- if (round_welch_df) max(1, round(f_val)) else f_val
      se     <- sqrt(v1 + v2)
      crit   <- qt(1 - alpha / 2, df)
      method <- paste0("Welch UMA t(f = ", sprintf("%.4f", df), ")")
    }
  }

  margin <- crit * se
  ci     <- c(lower = diff_m - margin, upper = diff_m + margin)

  # ===================== [3. OUTPUT] ============================================
  list(method = method, diff = diff_m, se = se, df = df, crit = crit,
       margin = margin, ci = ci, equal_var = equal_var, f_ratio = f_ratio)
}

# ------------------------------------------------------------------------------
# [CAP6-CI-RATIO-VAR]  pipsa_ci_ratio_variances(...)
# WHEN TO USE: CI for ratio of variances sigma1^2 / sigma2^2.
# FORMULA & TRAP:
#   [(s1^2/s2^2) / F_(1-alpha/2; n1-1, n2-1) , (s1^2/s2^2) / F_(alpha/2; n1-1, n2-1)].
# INPUTS:  alpha (or conf), x1/x2 OR (s1/s1_sq, s2/s2_sq, n1, n2), s_biased.
# OUTPUTS: list($ratio, $df, $ci).
# DEPENDENCIES: none.
# QUICK CALLS:
#   pipsa_ci_ratio_variances(conf = 0.95, x1 = grupoA, x2 = grupoB)
# ------------------------------------------------------------------------------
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
    s1_sq <- var(x1); n1 <- length(x1)
  }
  if (!is.null(x2)) {
    if (anyNA(x2) || !all(is.finite(x2))) stop("x2 must be finite numeric with no NA")
    s2_sq <- var(x2); n2 <- length(x2)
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
  ci    <- c(
    lower = ratio / qf(1 - alpha / 2, n1 - 1, n2 - 1),
    upper = ratio / qf(alpha / 2, n1 - 1, n2 - 1)
  )

  # ---- [3. OUTPUT] ----
  list(ratio = ratio, df = c(n1 - 1, n2 - 1), ci = ci)
}

# ------------------------------------------------------------------------------
# [CAP6-CI-DIFF-PROP]  pipsa_ci_diff_proportions(...)
# WHEN TO USE: CI for difference of two proportions p1 - p2.
# INPUTS:  alpha (or conf), n1, n2, (p1/succ1), (p2/succ2).
# OUTPUTS: list($diff, $se, $crit, $margin, $ci).
# DEPENDENCIES: none.
# QUICK CALLS:
#   pipsa_ci_diff_proportions(alpha = 0.03, n1 = 250, n2 = 260, succ1 = 40, succ2 = 58)
# ------------------------------------------------------------------------------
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
  se     <- sqrt(p1 * (1 - p1) / n1 + p2 * (1 - p2) / n2)
  crit   <- qnorm(1 - alpha / 2)
  margin <- crit * se
  ci     <- c(lower = diff_p - margin, upper = diff_p + margin)

  # ---- [3. OUTPUT] ----
  list(diff = diff_p, se = se, crit = crit, margin = margin, ci = ci)
}


# ==============================================================================
# [CAP6-HT] CHAPTER 6C: HYPOTHESIS TESTING (PARAMETRIC & CHI-SQUARE)
# ==============================================================================

# ------------------------------------------------------------------------------
# [CAP6-HT-PARAM]  pipsa_ht(type, alpha = 0.05, alt = "!=", null_value = NULL, ...)
# WHEN TO USE: ANY parametric hypothesis test in Annex B (+ CI + min alpha!).
# FORMULA & TRAP:
#   type: "mean", "variance", "proportion", "poisson",
#         "diff_means", "ratio_var", "diff_prop".
#   alt : "!=" ("two.sided"), "<" ("less"), ">" ("greater").
#   Naming: sigma* = pop SD, s* = sample SD, *_sq = VARIANCE.
#   1-sample aliases supported: x, ni, xbar, n, s, s_sq, sigma, sigma_sq,
#                               p_hat, successes, alternative, conf.
#   Prints exact AND Moodle 4-decimal truncated values (never rounded).
# OUTPUTS: list($test, $statistic, $df, $critical, $p_value, $min_alpha,
#               $reject, $decision, $ci, $one_sided_bound, $equal_var, $f_ratio).
# DEPENDENCIES: none (100% self-contained).
# QUICK CALLS:
#   pipsa_ht("mean", alpha = 0.05, alt = "!=", null_value = 2, x = datos)
#   pipsa_ht("proportion", alpha = 0.05, alt = ">", null_value = 0.5, n = 20, successes = 15, exact_binomial = TRUE)
#   pipsa_ht("diff_prop", alpha = 0.03, alt = "!=", n1 = 250, n2 = 260, succ1 = 40, succ2 = 58)
# ------------------------------------------------------------------------------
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

  # ===================== [1. GUARDS & INPUTS - DO NOT EDIT] =====================
  tr   <- function(v) sign(v) * trunc(abs(v) * 1e4 + 1e-8) / 1e4 + 0
  type <- match.arg(type, c("mean", "variance", "proportion", "poisson",
                            "diff_means", "ratio_var", "diff_prop"))
  if (!is.null(conf)) alpha <- 1 - conf
  if (!is.null(alternative)) alt <- alternative
  alt <- switch(alt,
                "!=" = "two.sided", "two.sided" = "two.sided",
                "<"  = "less",      "less"      = "less",
                ">"  = "greater",   "greater"   = "greater",
                stop("alt must be '!=', '<', '>', 'two.sided', 'less' or 'greater'"))

  # Map 1-sample aliases to *_1
  if (is.null(x1)        && !is.null(x))         x1        <- x
  if (is.null(ni1)       && !is.null(ni))        ni1       <- ni
  if (is.null(mean1)     && !is.null(xbar))      mean1     <- xbar
  if (is.null(n1)        && !is.null(n))         n1        <- n
  if (is.null(s1)        && !is.null(s))         s1        <- s
  if (is.null(s1_sq)     && !is.null(s_sq))      s1_sq     <- s_sq
  if (is.null(sigma1)    && !is.null(sigma))     sigma1    <- sigma
  if (is.null(sigma1_sq) && !is.null(sigma_sq))  sigma1_sq <- sigma_sq
  if (is.null(p1)        && !is.null(p_hat))     p1        <- p_hat
  if (is.null(succ1)     && !is.null(successes)) succ1     <- successes

  # Sync SD <-> Variance
  if (is.null(sigma1) && !is.null(sigma1_sq)) sigma1 <- sqrt(sigma1_sq)
  if (is.null(sigma2) && !is.null(sigma2_sq)) sigma2 <- sqrt(sigma2_sq)
  if (is.null(s1)     && !is.null(s1_sq))     s1     <- sqrt(s1_sq)
  if (is.null(s2)     && !is.null(s2_sq))     s2     <- sqrt(s2_sq)
  if (is.null(s1_sq)  && !is.null(s1))        s1_sq  <- s1^2
  if (is.null(s2_sq)  && !is.null(s2))        s2_sq  <- s2^2

  # Paired reduction: d = x1 - x2
  paired_tag <- ""
  if (paired) {
    if (is.null(x1) || is.null(x2) || length(x1) != length(x2)) {
      stop("paired = TRUE requires numeric x1 and x2 of equal length (for summaries use type = 'mean')")
    }
    if (anyNA(x1) || anyNA(x2) || !all(is.finite(x1)) || !all(is.finite(x2))) {
      stop("x1 and x2 must be finite numeric with no NA")
    }
    x1 <- x1 - x2; x2 <- NULL; type <- "mean"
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
      succ1 <- sum(x1); p1 <- mean(x1)
    } else {
      mean1 <- mean(x1); s1 <- sd(x1); s1_sq <- var(x1)
    }
  }
  if (!is.null(x2)) {
    if (anyNA(x2) || !all(is.finite(x2))) stop("x2 must be finite numeric with no NA")
    n2 <- length(x2)
    if (type == "diff_prop") {
      if (!all(x2 %in% c(0, 1))) stop("Raw x2 for proportion test must contain only 0 and 1")
      succ2 <- sum(x2); p2 <- mean(x2)
    } else {
      mean2 <- mean(x2); s2 <- sd(x2); s2_sq <- var(x2)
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
      s1 <- s1 * sqrt(n1 / (n1 - 1)); s1_sq <- s1^2
    }
    if (is.null(x2) && !is.null(s2)) {
      if (is.null(n2) || n2 < 2) stop("n2 must be >= 2 when s_biased = TRUE")
      s2 <- s2 * sqrt(n2 / (n2 - 1)); s2_sq <- s2^2
    }
  }

  # Global & per-type parameter guards
  if (!is.numeric(alpha) || length(alpha) != 1 || alpha <= 0 || alpha >= 1) {
    stop("alpha must be a scalar in (0, 1); alpha = 1 - conf")
  }
  if (is.null(null_value)) {
    null_value <- switch(type,
                         ratio_var = 1, diff_means = 0, diff_prop = 0,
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
    if (!is.null(sigma1)) { if (sigma1 <= 0) stop("sigma1 must be > 0") }
    else if (is.null(s1) || s1 <= 0 || n1 < 2) stop("Need positive s1/s1_sq and n1 >= 2")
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
        s1_sq <= 0 || s2_sq <= 0) stop("ratio_var needs n1, n2 >= 2 and positive variances")
  } else if (type == "diff_prop") {
    if (is.null(n2) || n2 < 1 || is.null(p1) || is.null(p2)) stop("Need n1, n2, p1, p2")
    if (p1 < 0 || p1 > 1 || p2 < 0 || p2 > 1) stop("p1 and p2 must be in [0, 1]")
    if (p1 * (1 - p1) / n1 + p2 * (1 - p2) / n2 <= 0) stop("Standard error is 0")
  }

  # ===================== [2. CORE MATH - EDIT HERE] =============================
  decide <- function(stat, qf_fn, pf_fn, symmetric = TRUE) {
    if (alt == "two.sided" && symmetric) {
      c_val <- qf_fn(1 - alpha / 2)
      pval  <- 2 * (1 - pf_fn(abs(stat)))
      rej   <- abs(stat) >= c_val
      reg   <- paste0("|stat| >= ", sprintf("%.4f", tr(c_val)))
    } else if (alt == "two.sided" && !symmetric) {
      c_lo  <- qf_fn(alpha / 2)
      c_hi  <- qf_fn(1 - alpha / 2)
      pval  <- min(1, 2 * min(pf_fn(stat), 1 - pf_fn(stat)))
      rej   <- stat <= c_lo || stat >= c_hi
      reg   <- paste0("stat <= ", sprintf("%.4f", tr(c_lo)), " or stat >= ", sprintf("%.4f", tr(c_hi)))
      c_val <- c(c_lo, c_hi)
    } else if (alt == "less") {
      c_val <- qf_fn(alpha)
      pval  <- pf_fn(stat)
      rej   <- stat <= c_val
      reg   <- paste0("stat <= ", sprintf("%.4f", tr(c_val)))
    } else {
      c_val <- qf_fn(1 - alpha)
      pval  <- 1 - pf_fn(stat)
      rej   <- stat >= c_val
      reg   <- paste0("stat >= ", sprintf("%.4f", tr(c_val)))
    }
    list(crit = c_val, pval = pval, reject = rej, region = reg)
  }

  sym_ci <- function(est, se, qf_fn) {
    two <- c(lower = est - qf_fn(1 - alpha / 2) * se, upper = est + qf_fn(1 - alpha / 2) * se)
    one <- if (alt == "less") c(lower = -Inf, upper = est + qf_fn(1 - alpha) * se)
    else if (alt == "greater") c(lower = est - qf_fn(1 - alpha) * se, upper = Inf)
    else two
    list(two = two, one = one)
  }

  skew_ci <- function(num, qf_fn) {
    two <- c(lower = num / qf_fn(1 - alpha / 2), upper = num / qf_fn(alpha / 2))
    one <- if (alt == "less") c(lower = 0, upper = num / qf_fn(alpha))
    else if (alt == "greater") c(lower = num / qf_fn(1 - alpha), upper = Inf)
    else two
    list(two = two, one = one)
  }

  df      <- NA_real_
  f_ratio <- NA_real_
  fpc     <- if (is.finite(N)) sqrt((N - n1) / (N - 1)) else 1

  if (type == "mean") {
    if (!is.null(sigma1)) {
      se     <- (sigma1 / sqrt(n1)) * fpc
      stat   <- (mean1 - null_value) / se
      ev     <- decide(stat, qnorm, pnorm, symmetric = TRUE)
      ci_obj <- sym_ci(mean1, se, qnorm)
      name   <- "Mean (z, known sigma)"
    } else if (n1 > 30) {
      se     <- (s1 / sqrt(n1)) * fpc
      stat   <- (mean1 - null_value) / se
      ev     <- decide(stat, qnorm, pnorm, symmetric = TRUE)
      ci_obj <- sym_ci(mean1, se, qnorm)
      name   <- "Mean (z, unknown sigma, n > 30)"
    } else {
      se     <- (s1 / sqrt(n1)) * fpc
      stat   <- (mean1 - null_value) / se
      df     <- n1 - 1
      qf_t   <- function(q) qt(q, df)
      pf_t   <- function(v) pt(v, df)
      ev     <- decide(stat, qf_t, pf_t, symmetric = TRUE)
      ci_obj <- sym_ci(mean1, se, qf_t)
      name   <- paste0("Mean (t, df = ", df, ")")
    }

  } else if (type == "variance") {
    df     <- n1 - 1
    stat   <- df * s1_sq / null_value
    qf_c   <- function(q) qchisq(q, df)
    pf_c   <- function(v) pchisq(v, df)
    ev     <- decide(stat, qf_c, pf_c, symmetric = FALSE)
    ci_obj <- skew_ci(df * s1_sq, qf_c)
    name   <- paste0("Variance (chi-square, df = ", df, ")")

  } else if (type == "proportion") {
    ci_obj <- sym_ci(p1, sqrt(p1 * (1 - p1) / n1), qnorm)
    if (exact_binomial) {
      k_obs <- if (!is.null(succ1)) succ1 else round(p1 * n1)
      stat  <- k_obs
      if (alt == "less") {
        pval <- pbinom(k_obs, n1, null_value)
        c_lo <- qbinom(alpha, n1, null_value)
        if (pbinom(c_lo, n1, null_value) > alpha) c_lo <- c_lo - 1
        crit <- c_lo; reg <- paste0("X <= ", c_lo)
      } else if (alt == "greater") {
        pval <- 1 - pbinom(k_obs - 1, n1, null_value)
        c_hi <- qbinom(1 - alpha, n1, null_value) + 1
        crit <- c_hi; reg <- paste0("X >= ", c_hi)
      } else {
        pval <- min(1, 2 * min(pbinom(k_obs, n1, null_value), 1 - pbinom(k_obs - 1, n1, null_value)))
        c_lo <- qbinom(alpha / 2, n1, null_value)
        if (pbinom(c_lo, n1, null_value) > alpha / 2) c_lo <- c_lo - 1
        c_hi <- qbinom(1 - alpha / 2, n1, null_value) + 1
        crit <- c(c_lo, c_hi); reg <- paste0("X <= ", c_lo, " or X >= ", c_hi)
      }
      ev   <- list(crit = crit, pval = pval, reject = pval <= alpha, region = reg)
      name <- paste0("Exact Binomial B(", n1, ", ", null_value, ")")
    } else {
      se   <- sqrt(p1 * (1 - p1) / n1)
      if (se == 0) se <- sqrt(null_value * (1 - null_value) / n1)
      stat <- (p1 - null_value) / se
      ev   <- decide(stat, qnorm, pnorm, symmetric = TRUE)
      name <- "Proportion (z, UMA denominator)"
    }

  } else if (type == "poisson") {
    se     <- sqrt(mean1 / n1)
    if (se == 0) se <- sqrt(null_value / n1)
    stat   <- (mean1 - null_value) / se
    ev     <- decide(stat, qnorm, pnorm, symmetric = TRUE)
    ci_obj <- sym_ci(mean1, sqrt(mean1 / n1), qnorm)
    name   <- "Poisson parameter lambda (z)"

  } else if (type == "diff_means") {
    est <- mean1 - mean2
    d   <- est - null_value
    if (!is.null(sigma1) && !is.null(sigma2)) {
      se     <- sqrt(sigma1^2 / n1 + sigma2^2 / n2)
      stat   <- d / se
      ev     <- decide(stat, qnorm, pnorm, symmetric = TRUE)
      ci_obj <- sym_ci(est, se, qnorm)
      name   <- "Diff of means (z, known sigmas)"
    } else if (n1 + n2 > 30) {
      se     <- sqrt(s1_sq / n1 + s2_sq / n2)
      stat   <- d / se
      ev     <- decide(stat, qnorm, pnorm, symmetric = TRUE)
      ci_obj <- sym_ci(est, se, qnorm)
      name   <- "Diff of means (z, n1 + n2 > 30)"
    } else {
      f_ratio <- s1_sq / s2_sq
      if (is.null(equal_var)) {
        equal_var <- f_ratio >= qf(alpha / 2, n1 - 1, n2 - 1) &&
          f_ratio <= qf(1 - alpha / 2, n1 - 1, n2 - 1)
      }
      if (equal_var) {
        sp     <- sqrt(((n1 - 1) * s1_sq + (n2 - 1) * s2_sq) / (n1 + n2 - 2))
        se     <- sp * sqrt(1 / n1 + 1 / n2)
        df     <- n1 + n2 - 2
        stat   <- d / se
        qf_t   <- function(q) qt(q, df)
        pf_t   <- function(v) pt(v, df)
        ev     <- decide(stat, qf_t, pf_t, symmetric = TRUE)
        ci_obj <- sym_ci(est, se, qf_t)
        name   <- paste0("Diff of means (pooled t, df = ", df, ", sp = ", sprintf("%.4f", tr(sp)), ")")
      } else {
        v1     <- s1_sq / n1
        v2     <- s2_sq / n2
        f_val  <- (v1 + v2)^2 / (v1^2 / (n1 + 1) + v2^2 / (n2 + 1)) - 2
        df     <- if (round_welch_df) max(1, round(f_val)) else f_val
        se     <- sqrt(v1 + v2)
        stat   <- d / se
        qf_t   <- function(q) qt(q, df)
        pf_t   <- function(v) pt(v, df)
        ev     <- decide(stat, qf_t, pf_t, symmetric = TRUE)
        ci_obj <- sym_ci(est, se, qf_t)
        name   <- paste0("Diff of means (Welch UMA t, f = ", sprintf("%.4f", tr(df)), ")")
      }
    }

  } else if (type == "ratio_var") {
    f_ratio <- s1_sq / s2_sq
    stat    <- f_ratio / null_value
    df      <- c(n1 - 1, n2 - 1)
    qf_f    <- function(q) qf(q, df[1], df[2])
    pf_f    <- function(v) pf(v, df[1], df[2])
    ev      <- decide(stat, qf_f, pf_f, symmetric = FALSE)
    ci_obj  <- skew_ci(f_ratio, qf_f)
    name    <- paste0("Ratio of variances (F, df = ", df[1], ", ", df[2], ")")

  } else if (type == "diff_prop") {
    se     <- sqrt(p1 * (1 - p1) / n1 + p2 * (1 - p2) / n2)
    stat   <- (p1 - p2 - null_value) / se
    ev     <- decide(stat, qnorm, pnorm, symmetric = TRUE)
    ci_obj <- sym_ci(p1 - p2, se, qnorm)
    name   <- "Diff of proportions (z, UMA unpooled SE)"
  }

  # ===================== [3. OUTPUT & MOODLE PRINT] =============================
  if (length(stat) != 1 || is.na(stat) || !is.finite(stat)) {
    stop("pipsa_ht: statistic is NA/NaN/Inf; check inputs (s, n, p, se)")
  }
  name     <- paste0(name, paired_tag)
  decision <- if (ev$reject) "REJECT H0 (accept Ha)" else "ACCEPT H0 (no evidence for Ha)"

  cat("Test:", name, "| alpha =", alpha, "| alt =", alt, "| H0 value =", null_value, "\n")
  cat("Exact  : stat =", stat, "| p-value (min alpha) =", ev$pval, "\n")
  cat("Moodle : stat =", sprintf("%.4f", tr(stat)),
      "| crit =", paste(sprintf("%.4f", tr(ev$crit)), collapse = ", "),
      "| p =", sprintf("%.4f", tr(ev$pval)), "\n")
  cat("Region :", ev$region, "| Decision:", decision, "\n")
  cat("CI (", 100 * (1 - alpha), "%): [",
      sprintf("%.4f", tr(ci_obj$two[1])), ", ",
      sprintf("%.4f", tr(ci_obj$two[2])), "] (Moodle trunc4)\n", sep = "")

  invisible(list(
    test = name, statistic = stat, df = df, critical = ev$crit,
    p_value = ev$pval, min_alpha = ev$pval, reject = ev$reject, decision = decision,
    ci = ci_obj$two, one_sided_bound = ci_obj$one,
    equal_var = equal_var, f_ratio = f_ratio
  ))
}

# ------------------------------------------------------------------------------
# [CAP6-CHISQ-IND]  pipsa_chisq_independence(tab, alpha = 0.05, conf = NULL)
# WHEN TO USE: Chi-square test of Independence or Homogeneity on contingency table.
# FORMULA & TRAP:
#   ALWAYS uses correct = FALSE (no Yates correction on 2x2 tables).
#   Expects integer COUNTS, not proportions. Warns if any e_ij < 5.
# INPUTS:  tab (matrix/table >= 2x2 of observed counts), alpha (or conf).
# OUTPUTS: list($statistic, $df, $critical, $p_value, $reject, $expected).
# DEPENDENCIES: none.
# QUICK CALLS:
#   tab <- matrix(c(50, 72, 62, 50), nrow = 2, byrow = TRUE)
#   pipsa_chisq_independence(tab, alpha = 0.05)
# ------------------------------------------------------------------------------
pipsa_chisq_independence <- function(tab, alpha = 0.05, conf = NULL) {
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
  cs   <- suppressWarnings(chisq.test(o, correct = FALSE))
  e    <- cs$expected
  stat <- unname(cs$statistic)
  df   <- unname(cs$parameter)
  crit <- qchisq(1 - alpha, df)
  pval <- cs$p.value
  rej  <- stat >= crit

  # ---- [3. OUTPUT & MOODLE PRINT] ----
  if (any(e < 5)) warning("Some expected frequencies e_ij < 5")
  cat("Chi-square Independence/Homogeneity (df =", df, ", alpha =", alpha, ")\n")
  cat("Exact  : chi2 =", stat, "| crit =", crit, "| p-value =", pval, "\n")
  cat("Moodle : chi2 =", sprintf("%.4f", tr(stat)),
      "| crit =", sprintf("%.4f", tr(crit)),
      "| p =", sprintf("%.4f", tr(pval)), "\n")
  cat("Decision:", if (rej) "REJECT H0 (dependent / not homogeneous)"
      else "ACCEPT H0 (independent / homogeneous)", "\n")

  invisible(list(statistic = stat, df = df, critical = crit, p_value = pval,
                 reject = rej, expected = e))
}

# ------------------------------------------------------------------------------
# [CAP6-CHISQ-GOF]  pipsa_chisq_gof(observed, alpha = 0.05, ...)
# WHEN TO USE: Chi-square Goodness-of-Fit test (Uniform, Poisson, Binomial, Normal,
#              or custom expected / probs).
# FORMULA & TRAP:
#   - Auto-merges adjacent classes while any e_i < 5 (default: smaller neighbor).
#   - Automatically counts estimated parameters m and uses df = k - m - 1.
#   - For Poisson/Binomial with values, first class absorbs P(X <= values[1])
#     and last class absorbs P(X >= values[k]).
# INPUTS:  observed, alpha (or conf), expected OR probs OR dist + values/breaks/params.
# OUTPUTS: list($statistic, $df, $m_estimated, $critical, $p_value, $reject, $table).
# DEPENDENCIES: none.
# QUICK CALLS:
#   pipsa_chisq_gof(c(200,220,150,68,25,10,4), dist = "poisson", values = 0:6)
#   pipsa_chisq_gof(c(2,30,80,145,250,245,140,75,28,5), dist = "normal", breaks = seq(0,100,10))
# ------------------------------------------------------------------------------
pipsa_chisq_gof <- function(observed, alpha = 0.05, expected = NULL, probs = NULL,
                            dist = NULL, values = NULL, breaks = NULL,
                            binomial_size = NULL, params = NULL, m = 0,
                            merge_rule = c("smaller", "right"), conf = NULL) {
  # ===================== [1. GUARDS & INPUTS - DO NOT EDIT] =====================
  tr         <- function(v) sign(v) * trunc(abs(v) * 1e4 + 1e-8) / 1e4 + 0
  merge_rule <- match.arg(merge_rule)
  if (!is.null(conf)) alpha <- 1 - conf
  if (!is.numeric(alpha) || length(alpha) != 1 || alpha <= 0 || alpha >= 1) {
    stop("alpha must be a scalar in (0, 1)")
  }
  o <- as.numeric(observed)
  if (length(o) < 2 || anyNA(o) || any(o < 0) || sum(o) <= 0) {
    stop("observed must have at least 2 non-negative finite frequencies")
  }
  n      <- sum(o)
  k      <- length(o)
  m_user <- m
  m_est  <- 0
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
    e <- expected; m_est <- m_user
  } else if (!is.null(probs)) {
    e <- n * probs; m_est <- m_user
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
    mids   <- (breaks[-1] + breaks[-(k + 1)]) / 2
    est_mu <- is.null(params) || is.na(params["mean"])
    mu     <- if (est_mu) sum(mids * o) / n else params[["mean"]]
    if (est_mu) m_est <- m_est + 1
    est_sd <- is.null(params) || is.na(params["sd"])
    sg     <- if (est_sd) sqrt(sum(o * (mids - mu)^2) / (n - 1)) else params[["sd"]]
    if (est_sd) m_est <- m_est + 1
    if (sg <= 0) stop("normal sd must be > 0")
    p      <- diff(c(0, pnorm(breaks[2:k], mu, sg), 1))
    labels <- paste0("[", breaks[-(k + 1)], ",", breaks[-1], ")")
    e      <- n * p
  }

  # Step B: Merge adjacent classes until all e_i >= 5
  merge_small <- function(o_vec, e_vec, lab_vec) {
    while (any(e_vec < 5 - 1e-9) && length(e_vec) > 1) {
      i <- which(e_vec < 5 - 1e-9)[1]
      j <- if (i == 1) 2
      else if (i == length(e_vec)) i - 1
      else if (merge_rule == "smaller") { if (e_vec[i - 1] <= e_vec[i + 1]) i - 1 else i + 1 }
      else i + 1
      lo <- min(i, j); hi <- max(i, j)
      o_vec[lo]   <- o_vec[lo] + o_vec[hi]
      e_vec[lo]   <- e_vec[lo] + e_vec[hi]
      lab_vec[lo] <- paste(lab_vec[lo], lab_vec[hi], sep = "+")
      o_vec <- o_vec[-hi]; e_vec <- e_vec[-hi]; lab_vec <- lab_vec[-hi]
    }
    list(o = o_vec, e = e_vec, labels = lab_vec)
  }

  merged <- merge_small(o, e, labels)
  o <- merged$o; e <- merged$e; labels <- merged$labels

  # Step C: Chi-square statistic, df = k - m - 1, critical value & p-value
  df <- length(o) - m_est - 1
  if (df < 1) stop("Not enough classes after merging (df = ", df, " < 1)")
  stat <- sum((o - e)^2 / e)
  crit <- qchisq(1 - alpha, df)
  pval <- 1 - pchisq(stat, df)
  rej  <- stat >= crit

  # ===================== [3. OUTPUT & MOODLE PRINT] =============================
  tbl <- rbind(observed = o, expected = e)
  colnames(tbl) <- labels

  cat("Chi-square GoF (k =", length(o), ", m =", m_est, ", df =", df, ", alpha =", alpha, ")\n")
  print(tr(tbl))
  cat("Exact  : chi2 =", stat, "| crit =", crit, "| p-value =", pval, "\n")
  cat("Moodle : chi2 =", sprintf("%.4f", tr(stat)),
      "| crit =", sprintf("%.4f", tr(crit)),
      "| p =", sprintf("%.4f", tr(pval)), "\n")
  cat("Decision:", if (rej) "REJECT H0 (does NOT follow distribution)"
      else "ACCEPT H0 (consistent with distribution)", "\n")

  invisible(list(statistic = stat, df = df, m_estimated = m_est,
                 critical = crit, p_value = pval, reject = rej, table = tbl))
}
