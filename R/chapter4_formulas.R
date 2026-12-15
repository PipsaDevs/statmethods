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
#'   $most_likely_given_B, $most_likely_given_not_B, $independent_of_B: for
#'   each cause, whether it is independent of B, i.e. P(B | A_i) = P(B)).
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
  indep_B <- abs(conds - pB) < 1e-9
  names(indep_B) <- names
  list(
    p_B = pB, p_not_B = p_notB,
    posterior_given_B = post_B,
    posterior_given_not_B = post_notB,
    most_likely_given_B = if (pB > 0) names[which.max(post_B)] else NA_character_,
    most_likely_given_not_B = if (p_notB > 0) names[which.max(post_notB)] else NA_character_,
    independent_of_B = indep_B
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

#' Counting formulas (variations, permutations, combinations)
#'
#' Computes any of the standard counting formulas: variations with/without
#' repetition, permutations with/without repetition (anagrams), and
#' combinations with/without repetition.
#'
#' @section Theory & Exam Note:
#' - Order matters, no repetition: V(n, k) = n! / (n - k)! (n! when k = n).
#' - Order matters, with repetition: VR(n, k) = n^k.
#' - Permutations with repetition (anagrams): n! / (r_1! * r_2! * ...).
#' - Order does not matter, no repetition: C(n, k) = choose(n, k).
#' - Order does not matter, with repetition: CR(n, k) = choose(n + k - 1, k).
#'
#' @param n Total number of items.
#' @param k Number of chosen items (default `n`).
#' @param order Logical; does order matter? (default `TRUE`).
#' @param repetition Logical; is repetition allowed? (default `FALSE`).
#' @param reps Optional integer vector of group sizes for permutations with
#'   repetition (anagrams), e.g. `c(2, 2, 1)` for a 5-letter word.
#' @return Numeric count.
#' @examples
#' pipsa_counting(10, 4, order = TRUE, repetition = TRUE) # 10000
#' pipsa_counting(10, 4, order = FALSE, repetition = TRUE) # 715
#' pipsa_counting(6, reps = c(3, 2, 1)) # 60
#' @export
pipsa_counting <- function(n, k = n, order = TRUE, repetition = FALSE, reps = NULL) {
  if (!is.null(reps)) {
    if (sum(reps) != n) stop("sum(reps) must equal n")
    # round(): exp(lfactorial) gives 1679.999999999999 for 9!/(3!3!3!), which
    # pipsa_trunc4() would cut to 1679.9999 instead of 1680
    return(round(exp(lfactorial(n) - sum(lfactorial(reps)))))
  }
  if (n < 0 || k < 0 || n != round(n) || k != round(k)) {
    stop("n and k must be non-negative integers")
  }
  if (order) {
    if (repetition) n^k else pipsa_perm(n, k)
  } else {
    if (repetition) choose(n + k - 1, k) else choose(n, k)
  }
}

#' Solve two events from any 3 given probabilities
#'
#' Solves all standard two-event probabilities (union, intersection, neither,
#' only A, only B, exactly one, conditionals, independence, incompatibility)
#' starting from any sufficient combination of 3 inputs (or 2 inputs plus
#' `indep = TRUE` / `incomp = TRUE`).
#'
#' @section Theory & Exam Note:
#' Works for classic set-algebra exercises (e.g. given `p_union`, `pAB`,
#' `p_only_A`), conditional exercises (`pA`, `pB`, `pA_given_B`), and two-stage
#' sequential trees (`pA`, `pB_given_A`, `pB_given_notA`).
#'
#' @param pA P(A), or `NA`.
#' @param pB P(B), or `NA`.
#' @param pAB P(A and B), or `NA`.
#' @param p_union P(A or B), or `NA`.
#' @param pA_given_B P(A | B), or `NA`.
#' @param pB_given_A P(B | A), or `NA`.
#' @param p_only_A P(A and not B) = P(A - B), or `NA`.
#' @param p_only_B P(B and not A) = P(B - A), or `NA`.
#' @param pB_given_notA P(B | not A), or `NA`.
#' @param indep Logical; `TRUE` if the statement says A and B are independent
#'   (an error if the other data contradict it).
#' @param incomp Logical; `TRUE` if A and B are incompatible (disjoint); an
#'   error if a non-zero `pAB` is also given.
#' @return List with all event probabilities and `independent`, `incompatible`.
#' @examples
#' pipsa_events_solve(pA = 0.6, pB = 0.5, pA_given_B = 0.7)
#' pipsa_events_solve(pA = 0.65, pB_given_A = 0.85, pB_given_notA = 0.40)
#' pipsa_events_solve(p_union = 0.8, pAB = 0.3, p_only_A = 0.2)
#' @export
pipsa_events_solve <- function(pA = NA, pB = NA, pAB = NA, p_union = NA,
                               pA_given_B = NA, pB_given_A = NA,
                               p_only_A = NA, p_only_B = NA,
                               pB_given_notA = NA,
                               indep = FALSE, incomp = FALSE) {
  ok <- function(v) !is.na(v)
  if (incomp) {
    if (ok(pAB) && abs(pAB) > 1e-9) {
      stop("Inconsistent data: incomp = TRUE needs P(A and B) = 0, got ", pAB,
        call. = FALSE
      )
    }
    pAB <- 0
  }

  for (it in 1:8) {
    if (!ok(pA) && ok(pAB) && ok(p_only_A)) pA <- pAB + p_only_A
    if (!ok(pB) && ok(pAB) && ok(p_only_B)) pB <- pAB + p_only_B
    if (!ok(pAB) && ok(pA) && ok(p_only_A)) pAB <- pA - p_only_A
    if (!ok(pAB) && ok(pB) && ok(p_only_B)) pAB <- pB - p_only_B
    if (!ok(pAB) && ok(pA) && ok(pB) && indep) pAB <- pA * pB
    if (!ok(pAB) && ok(pA) && ok(pB) && ok(p_union)) pAB <- pA + pB - p_union
    if (!ok(pAB) && ok(pB) && ok(pA_given_B)) pAB <- pA_given_B * pB
    if (!ok(pAB) && ok(pA) && ok(pB_given_A)) pAB <- pB_given_A * pA
    if (!ok(p_only_B) && ok(pA) && ok(pB_given_notA)) p_only_B <- (1 - pA) * pB_given_notA
    if (!ok(pB) && ok(pA) && ok(pB_given_A) && ok(pB_given_notA)) {
      pB <- pA * pB_given_A + (1 - pA) * pB_given_notA
    }
    if (!ok(pA) && ok(pAB) && ok(pB_given_A) && pB_given_A > 0) pA <- pAB / pB_given_A
    if (!ok(pB) && ok(pAB) && ok(pA_given_B) && pA_given_B > 0) pB <- pAB / pA_given_B
    if (!ok(pA) && ok(pB) && ok(p_union) && ok(pAB)) pA <- p_union - pB + pAB
    if (!ok(pB) && ok(pA) && ok(p_union) && ok(pAB)) pB <- p_union - pA + pAB
    if (!ok(pA) && ok(pB) && ok(p_union) && indep && pB < 1) pA <- (p_union - pB) / (1 - pB)
    if (!ok(pB) && ok(pA) && ok(p_union) && indep && pA < 1) pB <- (p_union - pA) / (1 - pA)
  }

  if (!ok(pA) || !ok(pB) || !ok(pAB)) {
    stop("Not enough information to determine P(A), P(B) and P(A and B)")
  }
  # Any extra data given must agree with the solution (catches typos)
  implied <- c(
    p_union = pA + pB - pAB, p_only_A = pA - pAB, p_only_B = pB - pAB,
    pA_given_B = if (pB > 0) pAB / pB else NA,
    pB_given_A = if (pA > 0) pAB / pA else NA,
    pB_given_notA = if (pA < 1) (pB - pAB) / (1 - pA) else NA
  )
  given <- c(
    p_union = p_union, p_only_A = p_only_A, p_only_B = p_only_B,
    pA_given_B = pA_given_B, pB_given_A = pB_given_A,
    pB_given_notA = pB_given_notA
  )
  off <- !is.na(given) & !is.na(implied) & abs(given - implied) > 1e-9
  if (any(off)) {
    stop("Inconsistent data: ", paste(names(given)[off], collapse = ", "),
      " does not match P(A) = ", pA, ", P(B) = ", pB, ", P(A and B) = ", pAB,
      call. = FALSE
    )
  }
  if (indep && abs(pAB - pA * pB) > 1e-9) {
    stop("Inconsistent data: indep = TRUE needs P(A and B) = P(A) * P(B) = ",
      pA * pB, ", got ", pAB,
      call. = FALSE
    )
  }
  base <- pipsa_events(pA, pB, pAB)
  p_notA <- 1 - pA
  p_notB <- 1 - pB
  list(
    pA = pA, pB = pB, pAB = pAB,
    p_union = base$p_union,
    p_neither = base$p_neither,
    p_only_A = base$p_only_A,
    p_only_B = base$p_only_B,
    p_exactly_one = base$p_only_A + base$p_only_B,
    pA_given_B = base$pA_given_B,
    pB_given_A = base$pB_given_A,
    pA_given_notB = if (p_notB > 0) base$p_only_A / p_notB else NA_real_,
    pB_given_notA = if (p_notA > 0) base$p_only_B / p_notA else NA_real_,
    p_notA_given_B = if (pB > 0) base$p_only_B / pB else NA_real_,
    p_notA = p_notA, p_notB = p_notB,
    independent = base$independent,
    incompatible = abs(pAB) < 1e-9
  )
}

#' Three events (inclusion-exclusion)
#'
#' Computes union, neither/none, only-one, exactly-two, at-least-two, and
#' conditional probabilities for three events A, B, C. Accepts probabilities
#' or raw counts together with `total`.
#'
#' @param pA P(A) (or count of A if `total` is provided).
#' @param pB P(B) (or count of B).
#' @param pC P(C) (or count of C).
#' @param pAB P(A and B) (optional if `indep = TRUE`).
#' @param pAC P(A and C) (optional if `indep = TRUE`).
#' @param pBC P(B and C) (optional if `indep = TRUE`).
#' @param pABC P(A and B and C) (optional if `indep = TRUE`).
#' @param total Optional total number of cases if inputs are counts.
#' @param indep Logical; `TRUE` if A, B, C are mutually independent.
#' @return List with union, none, region probabilities, and counts (if `total` given).
#' @examples
#' pipsa_events3(61, 64, 75, 23, 36, 48, 15, total = 120)
#' pipsa_events3(0.4, 0.3, 0.2, indep = TRUE)
#' @export
pipsa_events3 <- function(pA, pB, pC, pAB = NA, pAC = NA, pBC = NA, pABC = NA,
                          total = NULL, indep = FALSE) {
  if (!is.null(total)) {
    pA <- pA / total; pB <- pB / total; pC <- pC / total
    if (!is.na(pAB)) pAB <- pAB / total
    if (!is.na(pAC)) pAC <- pAC / total
    if (!is.na(pBC)) pBC <- pBC / total
    if (!is.na(pABC)) pABC <- pABC / total
  }
  if (indep) {
    pAB <- pA * pB; pAC <- pA * pC; pBC <- pB * pC; pABC <- pA * pB * pC
  }
  if (any(is.na(c(pAB, pAC, pBC, pABC)))) {
    stop("Provide pAB, pAC, pBC, pABC (or set indep = TRUE)")
  }
  p_union <- pA + pB + pC - pAB - pAC - pBC + pABC
  p_none <- 1 - p_union
  p_only_A <- pA - pAB - pAC + pABC
  p_only_B <- pB - pAB - pBC + pABC
  p_only_C <- pC - pAC - pBC + pABC
  p_exactly_one <- p_only_A + p_only_B + p_only_C
  p_exactly_two <- (pAB - pABC) + (pAC - pABC) + (pBC - pABC)
  list(
    p_union = p_union, p_none = p_none,
    count_none = if (!is.null(total)) p_none * total else NA_real_,
    p_only_A = p_only_A, p_only_B = p_only_B, p_only_C = p_only_C,
    p_exactly_one = p_exactly_one,
    p_exactly_two = p_exactly_two,
    p_at_least_two = p_exactly_two + pABC,
    p_all_three = pABC,
    pA_given_B = if (pB > 0) pAB / pB else NA_real_,
    pB_given_A = if (pA > 0) pAB / pA else NA_real_,
    pC_given_AB = if (pAB > 0) pABC / pAB else NA_real_
  )
}

#' Bayes with binomial / repeated-trial evidence
#'
#' Total probability and Bayes' Theorem when `n` independent trials are observed
#' from the SAME unknown source (each source `i` has success/defect rate
#' `rates[i]`), and the observed event is `k_min <= X <= k_max` successes.
#'
#' @section Theory & Exam Note:
#' Covers classic exam exercises: "at least 1 claim in 6 months" (`k_min = 1,
#' k_max = 6`), "none defective in a lot of 4" (`k_min = 0, k_max = 0`),
#' "2 defective out of 5 from the same supplier" (`k_min = 2, k_max = 2`).
#'
#' @param priors Vector of prior probabilities P(A_i) (normalized if needed).
#' @param rates Vector of per-trial probabilities p_i for each source A_i.
#' @param n Number of independent trials from the same source.
#' @param k_min Minimum number of successes in the evidence (default `1`).
#' @param k_max Maximum number of successes in the evidence (default `n`).
#' @param names Optional character labels for the sources.
#' @return List from `pipsa_bayes()` plus `$p_evidence_given_source`.
#' @examples
#' # Insurance: 40%/60% clients, 2%/1% monthly claim, 6 months, >= 1 claim
#' pipsa_bayes_binomial(c(0.4, 0.6), c(0.02, 0.01), n = 6, k_min = 1, k_max = 6,
#'                      names = c("Comprehensive", "ThirdParty"))
#' @export
pipsa_bayes_binomial <- function(priors, rates, n, k_min = 1, k_max = n, names = NULL) {
  if (length(priors) != length(rates)) stop("priors and rates must have equal length")
  if (n < 1 || n != round(n)) stop("n must be a positive integer")
  if (k_min < 0 || k_max > n || k_min > k_max) stop("Invalid k_min / k_max")
  priors <- priors / sum(priors)
  conds <- vapply(rates, function(r) sum(dbinom(k_min:k_max, n, r)), numeric(1))
  res <- pipsa_bayes(priors, conds, names = names)
  names(conds) <- names(res$posterior_given_B)
  res$p_evidence_given_source <- conds
  res
}

#' System reliability (series, parallel, k-of-n)
#'
#' Computes reliability of independent components in series (all work),
#' parallel (at least one works), and exact k-of-n probabilities (supports
#' both equal and unequal component probabilities).
#'
#' @param p Numeric vector of component working probabilities in \[0, 1\].
#' @param k Optional integer threshold for P(exactly k), P(at least k), P(at most k).
#' @return List with `p_series`, `p_parallel`, `p_none_works`, `p_at_least_one_fails`,
#'   `dist` (full distribution of working components 0..n), and if `k` is given,
#'   `p_exactly_k`, `p_at_least_k`, `p_at_most_k`.
#' @examples
#' pipsa_system_reliability(c(0.9, 0.85, 0.8), k = 2)
#' @export
pipsa_system_reliability <- function(p, k = NULL) {
  if (any(p < 0) || any(p > 1)) stop("All probabilities in p must be in [0, 1]")
  n <- length(p)
  dist <- 1
  for (pk in p) dist <- c(dist * (1 - pk), 0) + c(0, dist * pk)
  names(dist) <- as.character(0:n)
  out <- list(
    p_series = prod(p),
    p_parallel = 1 - prod(1 - p),
    p_none_works = prod(1 - p),
    p_at_least_one_fails = 1 - prod(p),
    expected_working = sum(p),
    dist = dist
  )
  if (!is.null(k)) {
    if (k < 0 || k > n || k != round(k)) stop("k must be an integer in 0..length(p)")
    out$p_exactly_k <- unname(dist[k + 1])
    out$p_at_least_k <- sum(dist[(k + 1):(n + 1)])
    out$p_at_most_k <- sum(dist[1:(k + 1)])
  }
  out
}

#' Minimum number of trials for a target probability
#'
#' Finds the smallest integer `n` such that `P(X >= k) >= target` where
#' `X ~ Binomial(n, p)`.
#'
#' @param p Single-trial success probability in (0, 1).
#' @param target Required minimum probability in (0, 1).
#' @param k Minimum number of successes required (default `1`).
#' @return List with `n_min`, `p_achieved`, `p_previous`.
#' @examples
#' pipsa_min_trials(p = 0.03, target = 0.95) # 99
#' pipsa_min_trials(p = 1 / 36, target = 0.5) # 25
#' pipsa_min_trials(p = 0.2, target = 0.90, k = 1) # 11
#' @export
pipsa_min_trials <- function(p, target, k = 1) {
  if (p <= 0 || p >= 1) stop("p must be in (0, 1)")
  if (target <= 0 || target >= 1) stop("target must be in (0, 1)")
  if (k < 1 || k != round(k)) stop("k must be an integer >= 1")
  if (k == 1) {
    n_min <- ceiling(log(1 - target) / log(1 - p))
    if (1 - (1 - p)^n_min < target) n_min <- n_min + 1
  } else {
    n_min <- k
    while (1 - pbinom(k - 1, n_min, p) < target) n_min <- n_min + 1
  }
  p_ach <- 1 - pbinom(k - 1, n_min, p)
  p_prev <- if (n_min > k) 1 - pbinom(k - 1, n_min - 1, p) else 0
  list(n_min = n_min, p_achieved = p_ach, p_previous = p_prev)
}

#' Probabilities from a two-way contingency table
#'
#' Computes joint, marginal, union, and conditional probabilities from a
#' 2-way matrix of counts (or probabilities).
#'
#' @param tab Numeric matrix of non-negative counts or probabilities.
#' @param row Optional row index (default `1`) for specific cell probabilities.
#' @param col Optional column index (default `1`) for specific cell probabilities.
#' @return List with `joint`, `row_marginals`, `col_marginals`, `p_row`, `p_col`,
#'   `p_row_and_col`, `p_row_or_col`, `p_col_given_row`, `p_row_given_col`.
#' @examples
#' tab <- matrix(c(30, 20, 10, 40), nrow = 2, byrow = TRUE)
#' pipsa_table_prob(tab, row = 1, col = 2)
#' @export
pipsa_table_prob <- function(tab, row = 1, col = 1) {
  if (!is.matrix(tab) || any(tab < 0)) stop("tab must be a non-negative matrix")
  P <- tab / sum(tab)
  r_m <- rowSums(P)
  c_m <- colSums(P)
  p_r <- r_m[row]
  p_c <- c_m[col]
  p_rc <- P[row, col]
  list(
    joint = P, row_marginals = r_m, col_marginals = c_m,
    p_row = unname(p_r), p_col = unname(p_c),
    p_row_and_col = unname(p_rc),
    p_row_or_col = unname(p_r + p_c - p_rc),
    p_col_given_row = unname(p_rc / p_r),
    p_row_given_col = unname(p_rc / p_c)
  )
}

#' Two consecutive draws from an urn
#'
#' Computes all branch, marginal, and conditional probabilities for two
#' consecutive draws from an urn containing `fav` favourable and `other`
#' non-favourable items, with or without replacement.
#'
#' @param fav Number of favourable items (e.g. red/white balls).
#' @param other Number of other items.
#' @param replace Logical; `TRUE` for with replacement, `FALSE` without (default).
#' @return List with `possible_cases` (ordered pairs of draws: N^2 with
#'   replacement, N (N - 1) without, the Laplace denominator of the branches),
#'   `p_FF`, `p_FO`, `p_OF`, `p_OO`, `p_same`, `p_diff`, `p_first_fav`,
#'   `p_second_fav`, `p_at_least_one_fav`, `p_first_fav_given_second_fav`,
#'   `p_second_fav_given_first_fav`, `p_second_fav_given_first_other`,
#'   `p_both_fav_given_at_least_one`.
#' @examples
#' pipsa_urn_draws(fav = 7, other = 5, replace = FALSE)
#' @export
pipsa_urn_draws <- function(fav, other, replace = FALSE) {
  N <- fav + other
  if (N < 2 && !replace) stop("Need at least 2 items without replacement")
  d <- if (replace) N else N - 1
  p_FF <- (fav / N) * ((if (replace) fav else fav - 1) / d)
  p_FO <- (fav / N) * (other / d)
  p_OF <- (other / N) * (fav / d)
  p_OO <- (other / N) * ((if (replace) other else other - 1) / d)
  p_second <- p_FF + p_OF
  p_at_least_one <- 1 - p_OO
  list(
    # Ordered pairs, like the branches FF, FO, OF, OO
    possible_cases = N * d,
    p_FF = p_FF, p_FO = p_FO, p_OF = p_OF, p_OO = p_OO,
    p_same = p_FF + p_OO, p_diff = p_FO + p_OF,
    p_first_fav = fav / N, p_second_fav = p_second,
    p_at_least_one_fav = p_at_least_one,
    p_first_fav_given_second_fav = p_FF / p_second,
    p_second_fav_given_first_fav = p_FF / (fav / N),
    p_second_fav_given_first_other = p_OF / (other / N),
    p_both_fav_given_at_least_one = p_FF / p_at_least_one
  )
}

#' Urn transfer (1 ball moved from urn A to urn B, then draw from B)
#'
#' Computes the total probability of drawing a favourable ball from urn B after
#' transferring one random ball from urn A into urn B, plus Bayes posteriors.
#'
#' @param a_fav Favourable balls in urn A.
#' @param a_other Other balls in urn A.
#' @param b_fav Favourable balls in urn B.
#' @param b_other Other balls in urn B.
#' @return List from `pipsa_bayes()` with source names `"Fav_transferred"` and
#'   `"Other_transferred"`.
#' @examples
#' # Urn A: 5 white, 10 red -> transfer 1 to Urn B: 6 white, 8 red
#' pipsa_urn_transfer(a_fav = 5, a_other = 10, b_fav = 6, b_other = 8)
#' @export
pipsa_urn_transfer <- function(a_fav, a_other, b_fav, b_other) {
  nA <- a_fav + a_other
  nB <- b_fav + b_other
  priors <- c(a_fav / nA, a_other / nA)
  conds <- c((b_fav + 1) / (nB + 1), b_fav / (nB + 1))
  pipsa_bayes(priors, conds, names = c("Fav_transferred", "Other_transferred"))
}
