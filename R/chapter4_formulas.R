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

#' Conditional Probability
#'
#' Computes the conditional probability between two arrays of numbers.
#'
#' @section Theory & Exam Note:
#' Computes the Theorem of Total Probability, P(B) = sum(P(A_i) * P(B | A_i)),
#' which is a weighted average over a complete system of events (partition) and
#' acts as the denominator of Bayes' Theorem: P(A_i | B) = P(A_i)P(B | A_i) / P(B).
#' Do not confuse independent events (P(A n B) = P(A)P(B)) with incompatible
#' events (P(A n B) = 0).
#'
#' @param x An array of prior probabilities P(A_i).
#' @param y An array of conditional probabilities P(B | A_i).
#' @return The total probability in decimal format.
#' @examples
#' pipsa_conditional_probability(c(0.1, 0.2, 0.3), c(0.01, 0.02, 0.03))
#' @export
pipsa_conditional_probability <- function(x, y) {
  # both x and y will be an array of probabilities, c(a, b, c, ...)
  d <- 0
  for (i in seq_along(x)) {
    d <- d + x[i] * y[i]
  }
  print(paste(d, "%"))
  d
}
