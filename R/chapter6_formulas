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
