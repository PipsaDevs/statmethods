# Shared helpers (pipsa_print, plotting, model helpers) live in R/utils.R

#' Combinations (n choose k)
#'
#' Computes the number of combinations of x items
#' taken y at a time without repetition: choose(x, y).
#'
#' @section Theory & Exam Note:
#' Counts unordered selections without replacement, C(n, k) = n! / (k!(n - k)!).
#' Under Laplace classical probability (equiprobable finite space), sampling
#' without replacement gives P(X = k) = C(K, k) * C(N - K, n - k) / C(N, n).
#'
#' @param x Total number of items (n).
#' @param y Number of items to choose (k).
#' @return Number of possible combinations.
#' @examples
#' pipsa_combination(5, 2)
#' @export
pipsa_combination <- function(x, y) {
  choose(x, y)
}

#' Total probability (deprecated)
#'
#' Deprecated: use `pipsa_bayes(priors, conds)$p_B` instead, which also gives
#' the posteriors P(A_i | B).
#'
#' Computes the total probability P(B) from the priors P(A_i) of a partition
#' and the conditional probabilities P(B | A_i). Despite its name, it does not
#' compute a conditional probability (use \code{\link{pipsa_bayes}} for P(A_i | B)).
#'
#' @section Theory & Exam Note:
#' Computes the Theorem of Total Probability, P(B) = sum(P(A_i) * P(B | A_i)),
#' which is a weighted average over a complete system of events (partition) and
#' acts as the denominator of Bayes' Theorem: P(A_i | B) = P(A_i)P(B | A_i) /
#' P(B).
#' Do not confuse independent events (P(A n B) = P(A)P(B)) with incompatible
#' events (P(A n B) = 0).
#' Dependencies: pipsa_bayes().
#'
#' @param x An array of prior probabilities P(A_i) (they should add up to 1).
#' @param y An array of conditional probabilities P(B | A_i).
#' @return The total probability P(B), as a number between 0 and 1. It is also
#'   printed followed by "%", but the value is NOT a percentage.
#' @examples
#' pipsa_conditional_probability(c(0.2, 0.5, 0.3), c(0.01, 0.02, 0.03))
#' # Use instead:
#' pipsa_bayes(c(0.2, 0.5, 0.3), c(0.01, 0.02, 0.03))$p_B
#' @export
pipsa_conditional_probability <- function(x, y) {
  .Deprecated("pipsa_bayes", msg = paste(
    "pipsa_conditional_probability() is deprecated: it computes the total",
    "probability P(B).\nUse pipsa_bayes(priors, conds)$p_B instead."
  ))
  d <- pipsa_bayes(x, y)$p_B
  print(paste(d, "%"))
  d
}


### CHAPTER 4: PROBABILITY, TOTAL PROBABILITY & BAYES

#' Perm
#'
#' Ordered arrangements without repetition: V(n, k) = n! / (n - k)!.
#'
#' @section Theory & Exam Note:
#' Uses prod((n - k + 1):n) instead of exp(lfactorial(...)) for exact integers.
#'
#' @param n Total number of items, a non-negative integer.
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
#' @param N Population size (total number of items in the urn).
#' @param K Number of successes in the population.
#' @param n Number of draws without replacement.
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
#' @param pA Probability of event A, P(A), in \[0, 1\].
#' @param pB Probability of event B, P(B), in \[0, 1\].
#' @param pAB Probability of the intersection, P(A and B), in \[0, 1\].
#' @return List($p_union, $pA_given_B, $pB_given_A, $p_only_A, $p_only_B,
#'   $p_neither, $independent).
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

#' Bayes
#'
#' Full Bayes Theorem for BOTH B and complement not-B.
#'
#' @section Theory & Exam Note:
#' P(A_i | B) = P(A_i) * P(B | A_i) / P(B).
#' Also computes P(A_i | not B) using 1 - P(B | A_i) and finds the winner.
#'
#' @param priors Vector of prior probabilities P(A_i) of a partition (they
#'   should add up to 1).
#' @param conds Vector of conditional probabilities P(B | A_i), in the same
#'   order as `priors`.
#' @param names Optional character labels for the causes A_i, used to name the
#'   results.
#' @return List($p_B, $p_not_B, $posterior_given_B, $posterior_given_not_B,
#'   $most_likely_given_B, $most_likely_given_not_B).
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
#' @param known_priors Vector of the known prior probabilities P(A_i).
#' @param known_conds Vector of the known conditional probabilities P(D | A_i),
#'   in the same order as `known_priors`.
#' @param missing_prior Prior probability P(A_k) of the cause whose conditional
#'   probability is unknown, > 0.
#' @param total_p Total probability P(D) given in the exercise.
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
#' @param prevalence Prevalence of the disease, P(E).
#' @param sensitivity Sensitivity of the test, P(+ | E).
#' @param specificity Specificity of the test, P(- | not E).
#' @return List($p_pos, $p_neg, $ppv_E_given_pos, $npv_notE_given_neg,
#'   $false_pos_rate, $false_neg_rate).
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
