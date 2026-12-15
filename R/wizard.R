# ==============================================================================
# EXAM WIZARD (chapters 4 to 6)
# You tell it the kind of exercise and the data the statement gives you; it
# tells you WHICH function to use, WHY (the course rule behind the choice) and
# prints the call ready to paste. It never runs anything, so this file needs no
# other file: paste it on its own if you want the wizard in the exam.
#
# Start with pipsa_wizard() to see every exercise type and what it needs.
# The rules here copy the ones the chapter functions apply (z or t, pooled or
# Welch, approximations...). If one of those changes, change it here too.
# ==============================================================================

### WIZARD HELPERS (used by pipsa_wizard(); paste them too)

#' Arguments of the functions the wizard recommends
#'
#' Formal arguments of each chapter 4-6 function the wizard can suggest, so
#' that the printed call only passes arguments the function accepts. Kept by
#' hand because the wizard must work without the chapter files loaded.
#'
#' @noRd
.pipsa_wiz_args <- list(
  pipsa_perm = c("n", "k"),
  pipsa_combination = c("x", "y"),
  pipsa_hypergeom = c("N", "K", "n", "k"),
  pipsa_events = c("pA", "pB", "pAB"),
  pipsa_bayes = c("priors", "conds", "names"),
  pipsa_solve_missing_cond = c(
    "known_priors", "known_conds", "missing_prior", "total_p"
  ),
  pipsa_diagnostic_test = c("prevalence", "sensitivity", "specificity"),
  pipsa_disc_dist = c("type", "max_table_size"),
  pipsa_gen_prob_dist = c("x", "p", "cumulative"),
  pipsa_discrete_popstats = "dat",
  pipsa_discrete_interval_prob = c(
    "F", "a", "b", "include_a", "include_b", "eps"
  ),
  pipsa_approx_binomial = c("n", "p", "a", "b", "include_a", "include_b"),
  pipsa_approx_poisson = c("lambda", "a", "b", "include_a", "include_b"),
  pipsa_cont_integrate = c("f", "a", "b", "breaks"),
  pipsa_cont_cdf = c("pdf", "lower", "upper", "breaks"),
  pipsa_cont_pdf_from_cdf = c("F_cdf", "h", "lower", "upper"),
  pipsa_cont_prob = c("cdf", "a", "b"),
  pipsa_cont_cond_prob = c("cdf", "ev_a", "ev_b", "cond_a", "cond_b"),
  pipsa_cont_quantile = c("cdf", "p", "lower", "upper"),
  pipsa_cont_popstats = c("pdf", "lower", "upper", "breaks"),
  pipsa_find_k_scale = c("g", "lower", "upper", "breaks"),
  pipsa_find_c_for_prob = c("cdf", "a", "target_prob", "lower", "upper"),
  pipsa_continuous_find_k_cdf = c("F_expr", "lower", "upper_search", "grid_n"),
  pipsa_continuous_find_k_pdf = c("f", "lower", "upper_search", "breaks"),
  pipsa_normal_prob = c("mu", "sigma", "a", "b"),
  pipsa_normal_find_sigma = c("mu", "a", "b", "central_prob"),
  pipsa_normal_find_params = c("x1", "p1", "x2", "p2"),
  pipsa_clt_prob = c("mu", "sigma", "n", "mode", "a", "b"),
  pipsa_point_estimators = c("x", "ni", "prop_cond"),
  pipsa_sampling_mean_prob = c(
    "mu", "n", "a", "b", "sigma", "sigma_sq", "s", "s_sq", "s_biased", "N"
  ),
  pipsa_sampling_var_prob = c(
    "sigma_sq", "n", "s2_low", "s2_high", "sigma", "sigma2", "s_biased"
  ),
  pipsa_sample_size_mean = c("E", "alpha", "sigma", "N", "current_n", "conf"),
  pipsa_sample_size_prop = c("E", "alpha", "p", "N", "current_n", "conf"),
  pipsa_ci_mean = c(
    "alpha", "x", "ni", "xbar", "n", "sigma", "sigma_sq", "s", "s_sq",
    "s_biased", "N", "conf"
  ),
  pipsa_ci_variance = c(
    "alpha", "x", "ni", "s", "s_sq", "s2", "n", "s_biased", "conf"
  ),
  pipsa_ci_proportion = c("alpha", "n", "p_hat", "successes", "conf"),
  pipsa_ci_poisson = c("alpha", "x", "ni", "lambda_hat", "n", "conf"),
  pipsa_ci_diff_means = c(
    "alpha", "x1", "x2", "ni1", "ni2", "xbar1", "xbar2", "n1", "n2",
    "sigma1", "sigma2", "sigma1_sq", "sigma2_sq", "s1", "s2", "s1_sq",
    "s2_sq", "s_biased", "equal_var", "paired", "round_welch_df", "conf",
    "mean1", "mean2"
  ),
  pipsa_ci_ratio_variances = c(
    "alpha", "x1", "x2", "s1", "s2", "s1_sq", "s2_sq", "n1", "n2",
    "s_biased", "conf"
  ),
  pipsa_ci_diff_proportions = c(
    "alpha", "n1", "n2", "p1", "p2", "succ1", "succ2", "conf"
  ),
  pipsa_ht = c(
    "type", "alpha", "alt", "null_value", "x", "ni", "xbar", "n", "s",
    "s_sq", "sigma", "sigma_sq", "p_hat", "successes", "alternative", "conf",
    "x1", "x2", "ni1", "ni2", "mean1", "mean2", "n1", "n2", "sigma1",
    "sigma2", "sigma1_sq", "sigma2_sq", "s1", "s2", "s1_sq", "s2_sq", "p1",
    "p2", "succ1", "succ2", "s_biased", "equal_var", "paired",
    "exact_binomial", "N", "round_welch_df", "xbar1", "xbar2"
  ),
  pipsa_chisq_independence = c("tab", "alpha", "conf"),
  # Added with the exam guide (PR #28)
  pipsa_counting = c("n", "k", "order", "repetition", "reps"),
  pipsa_events_solve = c(
    "pA", "pB", "pAB", "p_union", "pA_given_B", "pB_given_A", "p_only_A",
    "p_only_B", "pB_given_notA", "indep", "incomp"
  ),
  pipsa_events3 = c(
    "pA", "pB", "pC", "pAB", "pAC", "pBC", "pABC", "total", "indep"
  ),
  pipsa_bayes_binomial = c("priors", "rates", "n", "k_min", "k_max", "names"),
  pipsa_urn_draws = c("fav", "other", "replace"),
  pipsa_urn_transfer = c("a_fav", "a_other", "b_fav", "b_other"),
  pipsa_system_reliability = c("p", "k"),
  pipsa_min_trials = c("p", "target", "k"),
  pipsa_table_prob = c("tab", "row", "col"),
  pipsa_negbinom = c("r", "p", "n"),
  pipsa_discrete_find_k = c("x", "const", "coef"),
  pipsa_cont_find_2k = c(
    "g1", "g2", "lower", "upper", "cond_type", "cond_val", "c1", "d1", "c2",
    "d2", "breaks"
  ),
  pipsa_cont_uniform = c("a", "b", "lo", "hi", "q"),
  pipsa_cont_exponential = c("rate", "mean", "lo", "hi", "q"),
  pipsa_normal_cutoff = c("mu", "sigma", "bottom", "top", "value", "N"),
  pipsa_linear_rv = c(
    "a", "b", "mean_x", "var_x", "coef", "means", "vars", "normal_a",
    "normal_b"
  ),
  pipsa_compare_estimators = c("T1", "T2", "T3", "T4"),
  pipsa_sampling_prop_prob = c("p", "n", "a", "b"),
  pipsa_ht_power = c(
    "type", "null_value", "alt_value", "n", "alpha", "alt", "sigma", "k_crit"
  ),
  pipsa_chisq_gof = c(
    "observed", "alpha", "expected", "probs", "dist", "values", "breaks",
    "binomial_size", "params", "m", "merge_rule", "conf"
  )
)

#' Exercise types the wizard knows
#'
#' For each type: chapter, one-line description, the data to give, the
#' functions it can recommend and the extra data names it understands (besides
#' the arguments of those functions).
#'
#' @noRd
.pipsa_wiz_types <- list(
  counting = list(
    ch = 4, desc = "Counting: variations, permutations, combinations",
    give = paste(
      "n, k, order = TRUE/FALSE, repetition = TRUE/FALSE |",
      "n, reps = c(n1, n2, ...) (some elements equal)"
    ),
    fns = c("pipsa_perm", "pipsa_combination", "pipsa_counting"),
    extra = c("order", "repetition")
  ),
  hypergeometric = list(
    ch = 4, desc = "Draws without replacement from a finite population",
    give = "N, K (successes in the population), n (draws), k",
    fns = "pipsa_hypergeom", extra = character()
  ),
  events = list(
    ch = 4, desc = "Two events: union, conditionals, independence",
    give = paste(
      "pA, pB, pAB | any 3 of pA, pB, pAB, p_union, pA_given_B, pB_given_A,",
      "pB_given_notA, p_only_A, p_only_B (indep or incomp = TRUE count as one)"
    ),
    fns = c("pipsa_events", "pipsa_events_solve"), extra = character()
  ),
  events3 = list(
    ch = 4, desc = "Three events A, B, C (inclusion-exclusion)",
    give = "pA, pB, pC, pAB, pAC, pBC, pABC (or indep = TRUE); counts + total",
    fns = "pipsa_events3", extra = character()
  ),
  bayes = list(
    ch = 4, desc = "Total probability and Bayes (also diagnostic tests)",
    give = paste(
      "priors, conds | prevalence, sensitivity, specificity |",
      "known_priors, known_conds, missing_prior, total_p |",
      "priors, rates, n, k_min, k_max (n trials from one source)"
    ),
    fns = c(
      "pipsa_bayes", "pipsa_diagnostic_test", "pipsa_solve_missing_cond",
      "pipsa_bayes_binomial"
    ),
    extra = character()
  ),
  urn = list(
    ch = 4, desc = "Urns: two draws in a row, or a ball moved to another urn",
    give = "fav, other, replace = TRUE/FALSE | a_fav, a_other, b_fav, b_other",
    fns = c("pipsa_urn_draws", "pipsa_urn_transfer"), extra = character()
  ),
  reliability = list(
    ch = 4, desc = "Independent components (series, parallel, k of n), fewest trials",
    give = "p = c(...) of each component, k | p, target, k (fewest trials)",
    fns = c("pipsa_system_reliability", "pipsa_min_trials"),
    extra = character()
  ),
  table = list(
    ch = 4, desc = "Two-way table: joint, marginal and conditional probabilities",
    give = "tab (a matrix of counts or probabilities), row, col",
    fns = "pipsa_table_prob", extra = character()
  ),
  discrete = list(
    ch = 5, desc = "Discrete model: binomial, Poisson, geometric, ...",
    give = paste(
      "n, p | lambda | p + model | a, b (uniform) | x, p (table) |",
      "r, p, n (negative binomial) | x, const, coef (table with a k);",
      "a, b for P(a <= X <= b); ask = \"prob\", \"approx\" or \"find_k\""
    ),
    fns = c(
      "pipsa_disc_dist", "pipsa_gen_prob_dist", "pipsa_discrete_popstats",
      "pipsa_discrete_interval_prob", "pipsa_approx_binomial",
      "pipsa_approx_poisson", "pipsa_negbinom", "pipsa_discrete_find_k"
    ),
    extra = c("model", "lambda", "max_k")
  ),
  continuous = list(
    ch = 5, desc = "Continuous variable given by f(x) or F(x)",
    give = paste(
      "pdf or cdf (R functions), lower, upper; ask = \"prob\",",
      "\"cond_prob\", \"quantile\", \"stats\", \"find_k\", \"find_c\",",
      "\"cdf\", \"pdf\", \"support\" or \"find_2k\" (g1, g2, cond_type,",
      "cond_val)"
    ),
    fns = c(
      "pipsa_cont_integrate", "pipsa_cont_cdf", "pipsa_cont_pdf_from_cdf",
      "pipsa_cont_prob", "pipsa_cont_cond_prob", "pipsa_cont_quantile",
      "pipsa_cont_popstats", "pipsa_find_k_scale", "pipsa_find_c_for_prob",
      "pipsa_continuous_find_k_cdf", "pipsa_continuous_find_k_pdf",
      "pipsa_cont_find_2k"
    ),
    extra = character()
  ),
  cont_model = list(
    ch = 5, desc = "Continuous uniform U(a, b) or exponential",
    give = "a, b | rate or mean; lo, hi for P(lo <= X <= hi); q for a quantile",
    fns = c("pipsa_cont_uniform", "pipsa_cont_exponential"),
    extra = character()
  ),
  normal = list(
    ch = 5, desc = "Normal distribution: probabilities, quantiles, parameters",
    give = paste(
      "mu, sigma (or sigma_sq), a, b | p for a quantile |",
      "mu, a, b, central_prob | x1, p1, x2, p2 |",
      "mu, sigma, bottom, top (cut-offs), value, N"
    ),
    fns = c(
      "pipsa_normal_prob", "pipsa_normal_find_sigma",
      "pipsa_normal_find_params", "pipsa_normal_cutoff"
    ),
    extra = c("sigma_sq", "p")
  ),
  linear = list(
    ch = 5, desc = "Y = aX + b, or a combination of independent variables",
    give = paste(
      "a, b, mean_x, var_x | coef, means, vars (+ b);",
      "normal_a, normal_b for a probability if they are Normal"
    ),
    fns = "pipsa_linear_rv", extra = character()
  ),
  clt = list(
    ch = 5, desc = "Central Limit Theorem: sum or mean of n variables",
    give = "mu, sigma (or sigma_sq) of each X_i, n, mode = \"sum\"/\"mean\", a, b",
    fns = "pipsa_clt_prob", extra = "sigma_sq"
  ),
  estimate = list(
    ch = 6, desc = "Point estimators from a sample",
    give = "x (ni) | T1 = c(weights), T2 = ... (compare estimators)",
    fns = c("pipsa_point_estimators", "pipsa_compare_estimators"),
    extra = character()
  ),
  sampling = list(
    ch = 6, desc = "Probability about the sample mean or sample variance",
    give = paste(
      "mu, n, sigma or s, a, b | sigma_sq, n, s2_low, s2_high |",
      "p, n, a, b (sample proportion)"
    ),
    fns = c(
      "pipsa_sampling_mean_prob", "pipsa_sampling_var_prob",
      "pipsa_sampling_prop_prob"
    ),
    extra = character()
  ),
  sample_size = list(
    ch = 6, desc = "Sample size for a given error E",
    give = "E, conf (or alpha), sigma (mean) or p (proportion), N",
    fns = c("pipsa_sample_size_mean", "pipsa_sample_size_prop"),
    extra = "sigma_sq"
  ),
  ci = list(
    ch = 6, desc = "Confidence interval (one or two samples)",
    give = paste(
      "conf or alpha + the sample data (x | xbar, n, s/sigma | p_hat or",
      "successes, n | x1, x2 | ...); ask = parameter if unclear"
    ),
    fns = c(
      "pipsa_ci_mean", "pipsa_ci_variance", "pipsa_ci_proportion",
      "pipsa_ci_poisson", "pipsa_ci_diff_means", "pipsa_ci_ratio_variances",
      "pipsa_ci_diff_proportions"
    ),
    extra = "lambda_hat"
  ),
  ht = list(
    ch = 6, desc = "Hypothesis test (one or two samples)",
    give = "as ci, plus null_value and alt = \"!=\", \"<\" or \">\"",
    fns = "pipsa_ht", extra = "lambda_hat"
  ),
  power = list(
    ch = 6, desc = "Errors and power of a test (type I, type II, 1 - beta)",
    give = paste(
      "null_value, alt_value, n, alpha, alt; sigma (mean) |",
      "ask = \"proportion\" | ask = \"binom\" (+ k_crit)"
    ),
    fns = "pipsa_ht_power", extra = character()
  ),
  chisq = list(
    ch = 6, desc = "Chi-square tests: independence or goodness of fit",
    give = "tab (table) | observed + probs, expected or dist",
    fns = c("pipsa_chisq_independence", "pipsa_chisq_gof"),
    extra = character()
  )
)

### STEP-BY-STEP MODE TABLES
# pipsa_wizard() with no data, in an interactive session, starts from what the
# student knows: chapter -> what the statement asks (or "I don't know", and
# then from the data it gives) -> the data -> the course-rule questions.
# These three tables are copied in templates/wizard.js (GOALS, CATALOG,
# RULES) for the docs page: change one, change the other.

#' The data a statement can give, in plain words, per chapter
#'
#' Names are the ones the deciders understand. Used for every prompt (so the
#' student never needs to know an argument name) and for the "I don't know
#' what it asks" checklist.
#'
#' @noRd
.pipsa_wiz_catalog <- list(
  "4" = c(
    n = "How many elements there are (in draws: how many are drawn)",
    k = "How many are chosen (in draws: how many successes you want)",
    N = "Population size: N items in total",
    K = "Successes in the population: K of the N items",
    pA = "P(A)",
    pB = "P(B)",
    pAB = "P(A and B): the probability of both",
    priors = "P(A_1), P(A_2), ... of each cause, as c(...)",
    conds = "P(D | A_1), P(D | A_2), ... for each cause, as c(...)",
    names = "Names of the causes, as c(\"...\") (optional)",
    prevalence = "Prevalence: share of the population with the condition, P(E)",
    sensitivity = "Sensitivity: P(positive | ill)",
    specificity = "Specificity: P(negative | healthy)",
    known_priors = "P(A_j) of the causes whose P(D | A_j) you know, as c(...)",
    known_conds = "Those known P(D | A_j), as c(...)",
    missing_prior = "P(A_k) of the cause whose P(D | A_k) is unknown",
    total_p = "The total probability P(D)",
    p_union = "P(A or B): at least one of the two",
    pA_given_B = "P(A | B)",
    pB_given_A = "P(B | A) (two-stage tree: P(2nd | 1st))",
    pB_given_notA = "P(B | not A) (two-stage tree: P(2nd | not 1st))",
    p_only_A = "P(only A) = P(A and not B)",
    p_only_B = "P(only B) = P(B and not A)",
    pC = "P(C)",
    pAC = "P(A and C)",
    pBC = "P(B and C)",
    pABC = "P(A and B and C)",
    total = "Total number of cases, when the data are counts (e.g. 120 people)",
    rates = "Probability p_i of each source A_i in ONE trial, as c(...)",
    k_min = "Fewest successes seen (\"at least 1\" -> 1)",
    k_max = "Most successes seen (blank: all n)",
    fav = "Favourable balls in the urn (e.g. red)",
    other = "Other balls in the urn",
    a_fav = "Favourable balls in urn A (the one a ball is moved FROM)",
    a_other = "Other balls in urn A",
    b_fav = "Favourable balls in urn B (the one you draw from)",
    b_other = "Other balls in urn B",
    p = "Probability that each component works, as c(...)",
    target = "Probability to reach (\"at least 0.99\" -> 0.99)",
    tab = "Two-way table of counts or probabilities (a matrix)",
    row = "Row of the cell asked about (a number)",
    col = "Column of the cell asked about (a number)",
    reps = "How many times each repeated element appears, as c(n1, n2, ...)"
  ),
  "5" = c(
    n = "Number of trials n (or of variables added / averaged, CLT)",
    p = "A probability p: of success, of each value of a table as c(...), or of a quantile (0.5 = median)",
    lambda = "Mean number of events lambda (Poisson rate)",
    x = "Values of a table, as c(...) (their probabilities go in p)",
    a = "Left end a of the interval (uniform model: smallest value)",
    b = "Right end b of the interval (uniform model: largest value)",
    pdf = "Density f(x), an R function (define it first: f <- function(x) ...)",
    cdf = "Distribution function F(x), an R function",
    g = "f(x) WITHOUT its unknown constant k, an R function",
    lower = "Lower end of the support of X",
    upper = "Upper end of the support of X",
    breaks = "Points where f(x) changes formula, as c(...)",
    target_prob = "The probability P(a <= X <= c) must reach",
    ev_a = "Event A goes from",
    ev_b = "Event A goes to",
    cond_a = "Condition B goes from",
    cond_b = "Condition B goes to",
    mu = "Mean mu (of X, or of each X_i)",
    sigma = "Standard deviation sigma",
    sigma_sq = "Variance sigma^2",
    central_prob = "Probability of an interval centred at mu (to find sigma)",
    x1 = "A value x1 whose P(X <= x1) you know",
    p1 = "P(X <= x1)",
    x2 = "Another value x2 whose P(X <= x2) you know",
    p2 = "P(X <= x2)",
    r = "Number of successes r wanted (negative binomial)",
    const = "Constant part of each P(X = x), as c(...) (P = const + coef * k)",
    coef = "Coefficients, as c(...): of k in each P(X = x), or c_i of a combination",
    mean_x = "Mean E[X]",
    var_x = "Variance Var(X) (SD given? square it)",
    means = "Means E[X_i] of each variable, as c(...)",
    vars = "Variances Var(X_i) of each variable, as c(...)",
    normal_a = "Left end of P(normal_a <= Y <= normal_b), if the variables are Normal",
    normal_b = "Right end of P(normal_a <= Y <= normal_b)",
    g1 = "The part multiplied by k1, an R function",
    g2 = "The part multiplied by k2, an R function",
    cond_val = "Value of the second condition (the mean, probability or ratio given)",
    c1 = "The condition goes from c1 (\"ratio\": f(c1) on top)",
    d1 = "The condition goes to d1 (\"ratio\": f(d1) below)",
    c2 = "Conditioning interval from c2 (conditional probability)",
    d2 = "Conditioning interval to d2",
    rate = "Rate lambda of the exponential (events per unit of time)",
    mean = "Mean waiting time 1 / lambda (exponential)",
    lo = "Left end of P(lo <= X <= hi)",
    hi = "Right end of P(lo <= X <= hi)",
    q = "Probability of the quantile asked (0.5 = median, 0.25 = Q1)",
    bottom = "Share left out at the bottom (\"the lowest 10%\" -> 0.10)",
    top = "Share left out at the top (\"the best 5%\" -> 0.05)",
    value = "A value inside the band, for a probability among the admitted",
    N = "How many individuals in total (to get expected counts)"
  ),
  "6" = c(
    x = "Raw sample data: the list of values, as c(...) or a variable",
    xbar = "Sample mean xbar",
    n = "Sample size n",
    s = "Sample quasi-SD s (divides by n - 1)",
    s_sq = "Sample quasi-variance s^2 (divides by n - 1)",
    sigma = "Population SD sigma, KNOWN (\"population\", \"known\", \"historical\")",
    sigma_sq = "Population variance sigma^2, KNOWN",
    p_hat = "Sample proportion p_hat",
    successes = "Number of successes in the sample",
    lambda_hat = "Mean count of a Poisson sample (lambda_hat)",
    mu = "Population mean mu (a probability about xbar)",
    a = "Left end a of the interval for xbar",
    b = "Right end b of the interval for xbar",
    s2_low = "Left end of the interval for S^2",
    s2_high = "Right end of the interval for S^2",
    E = "Margin of error E (half the width of the interval; 3% -> 0.03)",
    p = "Previous estimate of the proportion p (sample size)",
    N = "Population size N (finite population)",
    current_n = "Sample size you already have",
    conf = "Confidence level (e.g. 0.95)",
    alpha = "Significance level alpha (e.g. 0.05)",
    null_value = "Value under H0 (for a variance: sigma0^2)",
    x1 = "Raw data of sample 1",
    x2 = "Raw data of sample 2",
    xbar1 = "Mean of sample 1",
    xbar2 = "Mean of sample 2",
    n1 = "Size of sample 1",
    n2 = "Size of sample 2",
    s1 = "Quasi-SD of sample 1",
    s2 = "Quasi-SD of sample 2",
    s1_sq = "Quasi-variance of sample 1",
    s2_sq = "Quasi-variance of sample 2",
    sigma1 = "KNOWN population SD 1",
    sigma2 = "KNOWN population SD 2",
    sigma1_sq = "KNOWN population variance 1",
    sigma2_sq = "KNOWN population variance 2",
    p1 = "Proportion in sample 1",
    p2 = "Proportion in sample 2",
    succ1 = "Successes in sample 1",
    succ2 = "Successes in sample 2",
    tab = "Contingency table of counts (a matrix)",
    observed = "Observed count of each class, as c(...)",
    probs = "Probability of each class under H0, as c(...)",
    expected = "Expected count of each class under H0, as c(...)",
    dist = "Distribution to fit, in quotes: \"poisson\", \"binomial\", \"normal\" or \"uniform\"",
    T1 = "Weights of estimator T1 = w1 X1 + w2 X2 + ..., as c(w1, w2, ...)",
    T2 = "Weights of estimator T2, as c(...)",
    T3 = "Weights of estimator T3, as c(...)",
    alt_value = "True value under H1 (mu1 or p1), for the power or type II error",
    k_crit = "Critical count k: reject H0 when X >= k (or X <= k)"
  )
)

#' Questions about a course rule, answered by picking an option
#'
#' `opts`: R value (as text) = plain label. `when`: only asked if that data
#' was given. `dont_know`: label of option 0 (leaves the value unset, so the
#' function's default rule applies).
#'
#' @noRd
.pipsa_wiz_rules <- list(
  order = list(
    q = "Does the order of the chosen elements matter?",
    opts = c(
      "TRUE" = "Yes: ABC and BAC count as different",
      "FALSE" = "No: only which elements are chosen"
    )
  ),
  repetition = list(
    q = "Can the same element be chosen more than once?",
    opts = c("TRUE" = "Yes (with repetition)", "FALSE" = "No")
  ),
  include_a = list(
    q = "Is a itself included?", when = "a",
    opts = c(
      "TRUE" = "Yes: X >= a (at least a)", "FALSE" = "No: X > a (more than a)"
    )
  ),
  include_b = list(
    q = "Is b itself included?", when = "b",
    opts = c(
      "TRUE" = "Yes: X <= b (at most b)", "FALSE" = "No: X < b (less than b)"
    )
  ),
  equal_var = list(
    q = "Does the statement say the two population variances are equal?",
    opts = c("TRUE" = "Yes, equal", "FALSE" = "No, different"),
    dont_know = "It doesn't say (a preliminary F test decides)"
  ),
  alt = list(
    q = "What does H1 (the alternative hypothesis) say?",
    opts = c(
      "\"!=\"" = "Different from the value (two-sided)",
      "\"<\"" = "Less than the value",
      "\">\"" = "Greater than the value"
    ),
    dont_know = "It doesn't say (two-sided)"
  ),
  indep = list(
    q = "Does the statement say the events are independent?",
    opts = c("TRUE" = "Yes, independent", "FALSE" = "No")
  ),
  incomp = list(
    q = "Does it say A and B are incompatible (they can't happen together)?",
    opts = c("TRUE" = "Yes, incompatible: P(A and B) = 0", "FALSE" = "No")
  ),
  replace = list(
    q = "Is the first ball put back before the second draw?",
    opts = c(
      "TRUE" = "Yes: with replacement", "FALSE" = "No: without replacement"
    ),
    dont_know = "It doesn't say (without replacement)"
  ),
  cond_type = list(
    q = "Besides total area 1, what does the statement give?",
    opts = c(
      "\"mean\"" = "The mean E[X]",
      "\"prob\"" = "A probability P(c1 <= X <= d1)",
      "\"cond_prob\"" = "A conditional probability P(c1 <= X <= d1 | c2 <= X <= d2)",
      "\"ratio\"" = "A ratio f(c1) / f(d1)"
    )
  )
)

#' Data given as the two ends of an interval: the statement may give both,
#' so a field "a|b" asks for each one instead of "which of these"
#' @noRd
.pipsa_wiz_ends <- c(
  "a", "b", "s2_low", "s2_high", "k_min", "k_max", "lo", "hi", "normal_a",
  "normal_b", "bottom", "top"
)

#' One thing a statement can ask
#'
#' @param ch Chapter.
#' @param type Exercise type (a name of `.pipsa_wiz_types`).
#' @param label What is asked, in plain words.
#' @param ask Value of `ask` for the decider, if any.
#' @param set Data fixed by the goal (e.g. `model = "binomial"`).
#' @param fields Data to ask for, in order; `"a|b"` means "a or b".
#' @param opt Other data the goal accepts (not asked; no penalty when ticked).
#'   `"a+b+c"` means "any of these" (the student ticks the ones given).
#' @param rules Names of `.pipsa_wiz_rules` to ask after the data.
#' @param labels Labels that replace the catalog's for this goal only (when a
#'   name means something else here, e.g. `a` in Y = aX + b).
#' @noRd
.pipsa_wiz_goal <- function(ch, type, label, ask = NULL, set = list(),
                            fields = character(), opt = character(),
                            rules = character(), labels = character()) {
  list(
    ch = ch, type = type, label = label, ask = ask, set = set,
    fields = fields, opt = opt, rules = rules, labels = labels
  )
}

#' The parameters of a confidence interval or a test, for the goals
#' @noRd
.pipsa_wiz_params <- list(
  mean = list(
    lab = "the population mean mu",
    fields = c("x|xbar", "n", "s|s_sq|sigma|sigma_sq"),
    opt = c("ni", "N", "s_biased")
  ),
  variance = list(
    lab = "the population variance sigma^2 (or its SD)",
    fields = c("x|s|s_sq", "n"), opt = c("ni", "s2", "s_biased")
  ),
  proportion = list(
    lab = "a proportion p", fields = c("n", "p_hat|successes")
  ),
  poisson = list(
    lab = "a Poisson mean lambda", fields = c("x|lambda_hat", "n"), opt = "ni"
  ),
  diff_means = list(
    lab = "the difference of means mu1 - mu2 (two independent samples)",
    fields = c(
      "x1|xbar1", "n1", "s1|s1_sq|sigma1|sigma1_sq",
      "x2|xbar2", "n2", "s2|s2_sq|sigma2|sigma2_sq"
    ),
    opt = c("ni1", "ni2", "s_biased", "round_welch_df", "mean1", "mean2"),
    rules = "equal_var"
  ),
  paired = list(
    ask = "diff_means", set = list(paired = TRUE),
    lab = "the mean difference of PAIRED data (same individuals measured twice)",
    fields = c("x1", "x2")
  ),
  ratio_var = list(
    lab = "the ratio of variances sigma1^2 / sigma2^2",
    fields = c("x1|s1|s1_sq", "n1", "x2|s2|s2_sq", "n2"),
    opt = c("ni1", "ni2", "s_biased")
  ),
  diff_prop = list(
    lab = "the difference of proportions p1 - p2",
    fields = c("n1", "p1|succ1", "n2", "p2|succ2")
  )
)

#' Everything a statement of chapters 4 to 6 can ask (see .pipsa_wiz_goal)
#' @noRd
.pipsa_wiz_goals <- local({
  g <- .pipsa_wiz_goal
  inference <- function(test) {
    lapply(names(.pipsa_wiz_params), function(nm) {
      pr <- .pipsa_wiz_params[[nm]]
      g(
        6, if (test) "ht" else "ci",
        paste(
          if (test) "Hypothesis test about" else "Confidence interval for",
          pr$lab
        ),
        ask = if (is.null(pr$ask)) nm else pr$ask,
        set = if (is.null(pr$set)) list() else pr$set,
        fields = c(
          pr$fields,
          if (test) c("null_value", "alpha|conf") else "conf|alpha"
        ),
        opt = c(pr$opt, if (test) "exact_binomial"),
        rules = c(pr$rules, if (test) "alt")
      )
    })
  }
  bounds <- c("a", "b")
  incl <- c("include_a", "include_b")
  cont <- function(ask, label, fields, opt = "breaks") {
    g(5, "continuous", paste0("X given by f(x) or F(x): ", label),
      ask = ask, fields = fields, opt = opt
    )
  }
  disc <- function(...) g(5, "discrete", ...)
  power <- function(ask, label, fields) {
    g(6, "power", paste("Power / type II error of a test:", label),
      ask = ask, fields = c("null_value", "alt_value", "n", fields, "alpha"),
      rules = "alt",
      labels = c(null_value = "Value under H0 (mu0 or p0)")
    )
  }
  fx <- c("pdf|cdf", "lower", "upper")
  c(
    list(
      # Chapter 4
      g(4, "counting", "How many ways: arrangements, orderings or groups",
        fields = c("n", "k"), rules = c("order", "repetition")
      ),
      g(4, "counting",
        "Orderings of ALL n elements when some are equal (anagrams: MISSISSIPPI)",
        fields = c("n", "reps")
      ),
      g(4, "hypergeometric",
        "A probability drawing WITHOUT replacement (e.g. 3 defective out of 20)",
        fields = c("N", "K", "n", "k")
      ),
      g(4, "urn", "Two draws in a row from an urn (with or without replacement)",
        fields = c("fav", "other"), rules = "replace"
      ),
      g(4, "urn", "A ball is moved from urn A to urn B, then one is drawn from B",
        fields = c("a_fav", "a_other", "b_fav", "b_other")
      ),
      g(4, "events", "Two events: P(A or B), P(A | B), are they independent?",
        fields = c("pA", "pB", "pAB")
      ),
      g(4, "events",
        "Two events from other data: P(A or B), P(B | A), a two-stage tree...",
        fields = c(
          "pA",
          "pB+pAB+p_union+pA_given_B+pB_given_A+pB_given_notA+p_only_A+p_only_B"
        ),
        rules = c("indep", "incomp")
      ),
      g(4, "events3", "Three events A, B, C: union, none, exactly one...",
        fields = c("pA", "pB", "pC", "pAB", "pAC", "pBC", "pABC"),
        opt = "total", rules = "indep",
        labels = c(
          pA = "P(A), or how many are in A (then give total)",
          pB = "P(B), or how many are in B",
          pC = "P(C), or how many are in C"
        )
      ),
      g(4, "table",
        "A two-way table: joint, marginal and conditional probabilities",
        fields = c("tab", "row", "col")
      ),
      g(4, "bayes", "Several causes A_i: total P(D), or P(A_i | D) (Bayes)",
        fields = c("priors", "conds"), opt = "names"
      ),
      g(4, "bayes", "Diagnostic test: P(ill | positive), predictive values",
        fields = c("prevalence", "sensitivity", "specificity")
      ),
      g(4, "bayes", "P(D) is known and one P(D | A_k) is missing",
        fields = c("known_priors", "known_conds", "missing_prior", "total_p")
      ),
      g(4, "bayes",
        "Several sources, n trials from ONE of them: P(source | what was seen)",
        fields = c("priors", "rates", "n", "k_min|k_max"), opt = "names",
        labels = c(n = "Number of trials n (all from the same source)")
      ),
      g(4, "reliability",
        "Independent components: P(the system works) in series, parallel, k of n",
        fields = c("p", "k"),
        labels = c(k = "k, for \"exactly / at least / at most k work\" (optional)")
      ),
      g(4, "reliability",
        "The fewest trials (or components) to reach a target probability",
        fields = c("p", "target", "k"),
        labels = c(
          p = "Probability of success in ONE trial",
          k = "Successes needed: at least k (blank: 1)"
        )
      ),
      # Chapter 5
      disc("Binomial: number of successes in n independent trials",
        set = list(model = "binomial"), fields = c("n", "p", bounds),
        opt = incl, rules = incl
      ),
      disc("Poisson: number of events in an interval of time or space",
        set = list(model = "poisson"), fields = c("lambda", bounds),
        opt = c(incl, "max_k"), rules = incl
      ),
      disc("Geometric: number of trials until the first success",
        set = list(model = "geometric"), fields = c("p", bounds),
        opt = c(incl, "max_k"), rules = incl
      ),
      disc("Bernoulli: one single trial, success or failure",
        set = list(model = "bernoulli"), fields = "p"
      ),
      disc("Discrete uniform: every value from a to b equally likely",
        set = list(model = "uniform"), fields = bounds
      ),
      disc("Negative binomial (Pascal): the trial of the r-th success",
        set = list(model = "negbinom"), fields = c("r", "p", "n"),
        labels = c(
          p = "Probability of success in ONE trial",
          n = "Trial number n asked about: P(N = n), P(N <= n)"
        )
      ),
      disc("X given by a table of values and their probabilities",
        set = list(model = "table"), fields = c("x", "p", bounds),
        opt = incl, rules = incl
      ),
      disc("X given by a table with an unknown constant k (find k first)",
        ask = "find_k", fields = c("x", "const", "coef"),
        labels = c(coef = "Coefficient of k in each P(X = x), as c(...)")
      ),
      disc("Approximate a binomial probability (n large)",
        ask = "approx", set = list(model = "binomial"),
        fields = c("n", "p", bounds), opt = incl, rules = incl
      ),
      disc("Approximate a Poisson probability (lambda large)",
        ask = "approx", set = list(model = "poisson"),
        fields = c("lambda", bounds), opt = incl, rules = incl
      ),
      cont("prob", "P(a <= X <= b)", c(fx, bounds)),
      cont("cond_prob", "a conditional probability P(A | B)",
        c(fx, "ev_a", "ev_b", "cond_a", "cond_b")
      ),
      cont("quantile", "a quantile (median, quartile, percentile)", c(fx, "p")),
      cont("stats", "mean, variance, median, mode...", fx),
      cont("find_k", "the constant k that makes f(x) a density",
        c("g", "lower", "upper")
      ),
      cont("find_2k", "two constants k1, k2 in f(x) = k1 g1(x) + k2 g2(x)",
        c("g1", "g2", "lower", "upper", "cond_type", "cond_val"),
        opt = c("c1", "d1", "c2", "d2", "breaks")
      ),
      cont("find_c", "the c with P(a <= X <= c) equal to a given probability",
        c(fx, "a", "target_prob")
      ),
      cont("cdf", "F(x) from f(x)", c("pdf", "lower", "upper")),
      cont("pdf", "f(x) from F(x)", c("cdf", "lower", "upper"), opt = character()),
      cont("support", "an unknown end k of the support", c("pdf|cdf", "lower")),
      g(5, "cont_model", "Continuous uniform U(a, b): any value in [a, b] equally likely",
        ask = "uniform", fields = c("a", "b", "lo|hi", "q"),
        labels = c(a = "Smallest value a", b = "Largest value b")
      ),
      g(5, "cont_model", "Exponential: waiting time until an event (rate or mean)",
        ask = "exponential", fields = c("rate|mean", "lo|hi", "q")
      ),
      g(5, "normal", "Normal: P(a <= X <= b)",
        fields = c("mu", "sigma|sigma_sq", bounds)
      ),
      g(5, "normal", "Normal: the value x with a given probability (quantile)",
        fields = c("mu", "sigma|sigma_sq", "p")
      ),
      g(5, "normal", "Normal: find sigma from the probability of an interval around mu",
        fields = c("mu", bounds, "central_prob")
      ),
      g(5, "normal", "Normal: find mu and sigma from two known probabilities",
        fields = c("x1", "p1", "x2", "p2")
      ),
      g(5, "normal",
        "Normal: cut-offs leaving out the bottom / top share (admitted band)",
        ask = "cutoff", fields = c("mu", "sigma|sigma_sq", "bottom|top"),
        opt = c("value", "N")
      ),
      g(5, "linear", "Y = aX + b: mean and variance (and a probability if X is Normal)",
        fields = c("a", "b", "mean_x", "var_x", "normal_a|normal_b"),
        labels = c(a = "a in Y = aX + b", b = "b in Y = aX + b")
      ),
      g(5, "linear", "A combination c1 X1 + c2 X2 + ... (+ b) of independent variables",
        fields = c("coef", "means", "vars", "b", "normal_a|normal_b"),
        labels = c(
          coef = "Coefficients c_i, as c(...)",
          b = "Constant b added (blank: 0)"
        )
      ),
      g(5, "clt", "SUM of n independent variables (Central Limit Theorem)",
        set = list(mode = "sum"), fields = c("mu", "sigma|sigma_sq", "n", bounds)
      ),
      g(5, "clt", "MEAN of n independent variables (Central Limit Theorem)",
        set = list(mode = "mean"), fields = c("mu", "sigma|sigma_sq", "n", bounds)
      ),
      # Chapter 6
      g(6, "estimate", "Point estimates from a sample (mean, quasi-variance, proportion)",
        fields = "x", opt = c("ni", "prop_cond")
      ),
      g(6, "estimate", "Compare estimators T = w1 X1 + ... (unbiased? more efficient?)",
        ask = "compare", fields = c("T1", "T2", "T3")
      ),
      g(6, "sampling", "Probability that the sample mean xbar is between two values",
        ask = "mean", fields = c("mu", "n", "sigma|sigma_sq|s|s_sq", bounds),
        opt = c("N", "s_biased")
      ),
      g(6, "sampling", "Probability that the sample variance S^2 is between two values",
        ask = "variance", fields = c("sigma_sq|sigma", "n", "s2_low", "s2_high"),
        opt = "s_biased"
      ),
      g(6, "sampling", "Probability that the sample proportion p_hat is between two values",
        ask = "proportion", fields = c("p", "n", bounds),
        labels = c(
          p = "Population proportion p",
          a = "Left end a of the interval for p_hat",
          b = "Right end b of the interval for p_hat"
        )
      ),
      g(6, "sample_size", "Sample size to estimate a MEAN with a given error E",
        ask = "mean", fields = c("E", "sigma|sigma_sq", "conf|alpha"),
        opt = c("N", "current_n")
      ),
      g(6, "sample_size", "Sample size to estimate a PROPORTION with a given error E",
        ask = "proportion", fields = c("E", "p", "conf|alpha"),
        opt = c("N", "current_n")
      )
    ),
    inference(FALSE),
    inference(TRUE),
    list(
      power("mean", "a mean (sigma known)", "sigma"),
      power("proportion", "a proportion (Normal approximation)", character()),
      power("binom", "exact binomial, reject H0 when X >= k (or <= k)", "k_crit"),
      g(6, "chisq", "Chi-square: are two variables independent? (contingency table)",
        ask = "independence", fields = c("tab", "alpha|conf")
      ),
      g(6, "chisq", "Chi-square: do the data fit a distribution? (goodness of fit)",
        ask = "gof", fields = c("observed", "probs|expected|dist", "alpha|conf"),
        opt = c("values", "breaks", "params", "m", "binomial_size", "merge_rule")
      )
    )
  )
})

#' One recommendation of the wizard
#'
#' @param title What the exercise is, as the wizard understood it.
#' @param fn Name of the main function to use, or `NULL` if there is none
#'   (base R formula, or not enough data to choose).
#' @param call Character vector with the line(s) to paste.
#' @param why Character vector: the rule that led to the choice.
#' @param also Character vector: related functions or warnings.
#' @param need Character vector: data still missing.
#' @return A list with those fields.
#' @noRd
.pipsa_wiz_rec <- function(title, fn = NULL, call = character(),
                           why = character(), also = character(),
                           need = character()) {
  list(
    title = title, fn = fn, call = call, why = why, also = also,
    need = unique(need)
  )
}

#' TRUE if at least one of the names has a value in the data
#' @noRd
.pipsa_wiz_has <- function(d, nms) {
  any(vapply(nms, function(nm) !is.null(d[[nm]]), logical(1)))
}

#' Names of the data that are missing (each element of `nms` is one need;
#' "a|b" means "a or b")
#' @noRd
.pipsa_wiz_missing <- function(d, nms) {
  out <- character()
  for (nm in nms) {
    alts <- strsplit(nm, "|", fixed = TRUE)[[1]]
    if (.pipsa_wiz_has(d, alts)) next
    out <- c(out, if (length(alts) == 1) {
      alts
    } else {
      paste0(alts[1], " (or ", paste(alts[-1], collapse = " or "), ")")
    })
  }
  out
}

#' A number, short, for the explanations
#' @noRd
.pipsa_wiz_num <- function(v) format(signif(v, 6))

#' Sample size from raw data (x, ni) or from n; NA if unknown
#' @noRd
.pipsa_wiz_size <- function(d, x, ni, n) {
  if (!is.null(d[[ni]])) return(sum(d[[ni]]))
  if (!is.null(d[[x]])) return(length(d[[x]]))
  if (!is.null(d[[n]]) && is.numeric(d[[n]])) return(d[[n]])
  NA_real_
}

#' Check `ask` (or another choice, named in `what`) against its choices
#' (prefixes allowed)
#' @noRd
.pipsa_wiz_ask <- function(ask, choices, what = "ask") {
  hit <- pmatch(ask, choices)
  if (length(ask) != 1 || is.na(hit)) {
    stop(
      what, " must be one of: ", paste0("\"", choices, "\"", collapse = ", "),
      call. = FALSE
    )
  }
  choices[hit]
}

#' Build the call "fn(arg = <expr>, ...)"
#'
#' @param fn Function name.
#' @param map Named character vector `target argument = name in the data`.
#'   An unnamed element is used for both.
#' @param d The data (values).
#' @param f Function giving the expression of a name in the data as text.
#' @param req Names in the data that the call needs: shown as `?` if missing.
#' @param lead Text placed first (e.g. a positional type, or `cdf = F_x`).
#' @param extra Text placed last (e.g. `paired = TRUE`).
#' @return The call as one string.
#' @noRd
.pipsa_wiz_mk <- function(fn, map, d, f, req = character(),
                          lead = character(), extra = character()) {
  if (is.null(names(map))) names(map) <- map
  names(map)[names(map) == ""] <- map[names(map) == ""]
  parts <- lead
  for (to in names(map)) {
    src <- map[[to]]
    if (!is.null(d[[src]])) {
      parts <- c(parts, paste(to, "=", f(src)))
    } else if (src %in% req) {
      parts <- c(parts, paste(to, "= ?"))
    }
  }
  paste0(fn, "(", paste(c(parts, extra), collapse = ", "), ")")
}

#' The arguments of `fn` as an identity map (for .pipsa_wiz_mk)
#' @noRd
.pipsa_wiz_id <- function(fn, drop = character()) {
  setdiff(.pipsa_wiz_args[[fn]], drop)
}

### ONE DECIDER PER EXERCISE TYPE
# Each one gets the data `d` (values), `ask` and `f` (name -> expression text)
# and returns .pipsa_wiz_rec(). Chapter 4 first.

#' @noRd
.pipsa_wiz_counting <- function(d, ask, f) {
  title <- "Counting (chapter 4)"
  why <- character()
  rep_given <- !is.null(d[["repetition"]])
  rep <- isTRUE(d[["repetition"]])
  if (!rep_given) {
    why <- "repetition not given: assuming elements can't repeat (repetition = TRUE if they can)"
  }
  also <- paste(
    "All n elements with repeated groups (n1 equal, n2 equal, ...):",
    "pipsa_counting(n, reps = c(n1, n2, ...))"
  )
  if (!is.null(d[["reps"]])) {
    reps <- d[["reps"]]
    why <- "All n elements in a row, some equal -> PR = n! / (n1! n2! ...)"
    if (is.numeric(reps) && is.numeric(d[["n"]]) && sum(reps) != d[["n"]]) {
      why <- c(why, paste0(
        "WARNING: reps adds up to ", sum(reps), ", not n = ", d[["n"]],
        " (count the elements that appear once as 1)"
      ))
    }
    return(.pipsa_wiz_rec(
      title,
      fn = "pipsa_counting",
      call = .pipsa_wiz_mk("pipsa_counting", c("n", "reps"), d, f, req = "n"),
      why = why, need = .pipsa_wiz_missing(d, "n")
    ))
  }
  order <- d[["order"]]
  if (is.null(order)) {
    return(.pipsa_wiz_rec(
      title,
      why = c(
        "Does the order of the k chosen elements matter?",
        "order = TRUE -> variations / permutations, order = FALSE -> combinations",
        why
      ),
      also = also, need = c("order", .pipsa_wiz_missing(d, c("n", "k")))
    ))
  }
  if (order && !rep) {
    return(.pipsa_wiz_rec(
      title,
      fn = "pipsa_perm",
      call = .pipsa_wiz_mk("pipsa_perm", c("n", "k"), d, f, req = "n"),
      why = c(
        "Order matters, no repetition -> variations V(n, k) = n! / (n - k)!",
        "(k = n, or k not given: permutations n!)", why
      ),
      also = also, need = .pipsa_wiz_missing(d, "n")
    ))
  }
  need <- .pipsa_wiz_missing(d, c("n", "k"))
  n_txt <- if (is.null(d[["n"]])) "?" else f("n")
  k_txt <- if (is.null(d[["k"]])) "?" else f("k")
  if (order) {
    return(.pipsa_wiz_rec(
      title,
      call = paste0(n_txt, "^", k_txt),
      why = c("Order matters, with repetition -> VR(n, k) = n^k", why),
      also = also, need = need
    ))
  }
  if (!rep) {
    return(.pipsa_wiz_rec(
      title,
      fn = "pipsa_combination",
      call = paste0("pipsa_combination(", n_txt, ", ", k_txt, ")"),
      why = c(
        "Order doesn't matter, no repetition -> C(n, k) = n! / (k! (n - k)!)",
        why
      ),
      also = also, need = need
    ))
  }
  .pipsa_wiz_rec(
    title,
    call = paste0("choose(", n_txt, " + ", k_txt, " - 1, ", k_txt, ")"),
    why = c(
      "Order doesn't matter, with repetition -> CR(n, k) = C(n + k - 1, k)",
      why
    ),
    also = also, need = need
  )
}

#' @noRd
.pipsa_wiz_hypergeometric <- function(d, ask, f) {
  req <- c("N", "K", "n", "k")
  .pipsa_wiz_rec(
    "Draws without replacement (chapter 4)",
    fn = "pipsa_hypergeom",
    call = .pipsa_wiz_mk("pipsa_hypergeom", req, d, f, req = req),
    why = c(
      "n draws WITHOUT replacement from N items, K of them successes",
      "-> X ~ H(N, K, n): P(X = k) = C(K, k) C(N - K, n - k) / C(N, n)"
    ),
    also = paste(
      "WITH replacement: X ~ B(n, K / N), see",
      "pipsa_wizard(\"discrete\", n = ..., p = K / N)"
    ),
    need = .pipsa_wiz_missing(d, req)
  )
}

#' @noRd
.pipsa_wiz_events <- function(d, ask, f) {
  other <- c(
    "p_union", "pA_given_B", "pB_given_A", "pB_given_notA", "p_only_A",
    "p_only_B", "indep", "incomp"
  )
  if (.pipsa_wiz_has(d, other)) {
    probs <- c("pA", "pB", "pAB", other[1:6])
    given <- sum(names(d) %in% probs) + isTRUE(d[["indep"]]) +
      isTRUE(d[["incomp"]])
    return(.pipsa_wiz_rec(
      "Two events (chapter 4)",
      fn = "pipsa_events_solve",
      call = .pipsa_wiz_mk(
        "pipsa_events_solve", .pipsa_wiz_id("pipsa_events_solve"), d, f
      ),
      why = c(
        "Any 3 facts about A and B (or 2 + independent / incompatible) fix",
        "P(A), P(B) and P(A and B); everything else follows from them:",
        "P(A and B) = P(B | A) P(A); a two-stage tree: P(B) = P(B | A) P(A) + P(B | not A) P(not A)"
      ),
      also = "It stops if some data contradict the rest (a typo in the statement?)",
      need = if (given < 3) {
        paste0("pAB (or ", paste(other[1:6], collapse = " or "), ")")
      }
    ))
  }
  req <- c("pA", "pB", "pAB")
  also <- character()
  if (!.pipsa_wiz_has(d, "pAB")) {
    also <- c(
      "P(A and B) not given? Independent events: pAB = pA * pB;",
      "incompatible (disjoint) events: pAB = 0"
    )
  }
  .pipsa_wiz_rec(
    "Two events (chapter 4)",
    fn = "pipsa_events",
    call = .pipsa_wiz_mk("pipsa_events", req, d, f, req = req),
    why = c(
      "P(A or B) = P(A) + P(B) - P(A and B); P(A | B) = P(A and B) / P(B)",
      "A and B independent <=> P(A and B) = P(A) P(B)"
    ),
    also = also, need = .pipsa_wiz_missing(d, req)
  )
}

#' @noRd
.pipsa_wiz_bayes <- function(d, ask, f) {
  title <- "Total probability and Bayes (chapter 4)"
  if (.pipsa_wiz_has(d, c("prevalence", "sensitivity", "specificity"))) {
    req <- c("prevalence", "sensitivity", "specificity")
    return(.pipsa_wiz_rec(
      title,
      fn = "pipsa_diagnostic_test",
      call = .pipsa_wiz_mk("pipsa_diagnostic_test", req, d, f, req = req),
      why = c(
        "Diagnostic test: prevalence = P(E), sensitivity = P(+ | E),",
        "specificity = P(- | not E) -> P(+) by total probability,",
        "PPV = P(E | +) and NPV = P(not E | -) by Bayes"
      ),
      also = "Given the false positive rate instead? specificity = 1 - that rate",
      need = .pipsa_wiz_missing(d, req)
    ))
  }
  if (.pipsa_wiz_has(
    d, c("total_p", "known_priors", "known_conds", "missing_prior")
  )) {
    req <- .pipsa_wiz_args$pipsa_solve_missing_cond
    return(.pipsa_wiz_rec(
      title,
      fn = "pipsa_solve_missing_cond",
      call = .pipsa_wiz_mk("pipsa_solve_missing_cond", req, d, f, req = req),
      why = c(
        "P(D) is given and one P(D | A_k) is unknown:",
        "P(D | A_k) = (P(D) - sum_{j != k} P(A_j) P(D | A_j)) / P(A_k)"
      ),
      need = .pipsa_wiz_missing(d, req)
    ))
  }
  if (.pipsa_wiz_has(d, c("rates", "k_min", "k_max"))) {
    req <- c("priors", "rates", "n")
    return(.pipsa_wiz_rec(
      title,
      fn = "pipsa_bayes_binomial",
      call = .pipsa_wiz_mk(
        "pipsa_bayes_binomial", .pipsa_wiz_id("pipsa_bayes_binomial"), d, f,
        req = req
      ),
      why = c(
        "n trials all from the SAME unknown source A_i, success p_i in each:",
        "P(seen | A_i) = P(k_min <= X <= k_max) with X ~ B(n, p_i),",
        "then total probability and Bayes as usual"
      ),
      also = "\"At least 1 in n\": k_min = 1 (k_max = n by default)",
      need = .pipsa_wiz_missing(d, req)
    ))
  }
  why <- c(
    "Causes A_i with priors P(A_i) and P(D | A_i):",
    "P(D) = sum P(A_i) P(D | A_i) (total probability),",
    "P(A_i | D) = P(A_i) P(D | A_i) / P(D) (Bayes)"
  )
  priors <- d[["priors"]]
  if (is.numeric(priors) && abs(sum(priors) - 1) > 1e-9) {
    why <- c(why, paste0(
      "WARNING: the priors add up to ", .pipsa_wiz_num(sum(priors)),
      ", not 1. Is one missing? It would be ",
      .pipsa_wiz_num(1 - sum(priors))
    ))
  }
  .pipsa_wiz_rec(
    title,
    fn = "pipsa_bayes",
    call = .pipsa_wiz_mk(
      "pipsa_bayes", c("priors", "conds", "names"), d, f,
      req = c("priors", "conds")
    ),
    why = why,
    also = c(
      "P(D) known but one P(D | A_k) unknown: pipsa_wizard(\"bayes\",",
      "  known_priors = ..., known_conds = ..., missing_prior = ..., total_p = ...)"
    ),
    need = .pipsa_wiz_missing(d, c("priors", "conds"))
  )
}

#' @noRd
.pipsa_wiz_events3 <- function(d, ask, f) {
  indep <- isTRUE(d[["indep"]])
  inter <- c("pAB", "pAC", "pBC", "pABC")
  req <- c("pA", "pB", "pC", if (!indep) inter)
  why <- "P(A or B or C) = P(A) + P(B) + P(C) - P(AB) - P(AC) - P(BC) + P(ABC)"
  if (indep) {
    why <- c(why, "Independent: P(AB) = P(A) P(B), ..., P(ABC) = P(A) P(B) P(C)")
  }
  if (!is.null(d[["total"]])) {
    why <- c(why, "Counts out of total: each count is divided by total first")
  }
  .pipsa_wiz_rec(
    "Three events (chapter 4)",
    fn = "pipsa_events3",
    call = .pipsa_wiz_mk(
      "pipsa_events3", .pipsa_wiz_id("pipsa_events3"), d, f, req = req
    ),
    why = why,
    also = "None of them: 1 - P(A or B or C) (times total for a count)",
    need = .pipsa_wiz_missing(d, req)
  )
}

#' @noRd
.pipsa_wiz_urn <- function(d, ask, f) {
  title <- "Urns (chapter 4)"
  if (.pipsa_wiz_has(d, c("a_fav", "a_other", "b_fav", "b_other"))) {
    req <- .pipsa_wiz_args$pipsa_urn_transfer
    return(.pipsa_wiz_rec(
      title,
      fn = "pipsa_urn_transfer",
      call = .pipsa_wiz_mk("pipsa_urn_transfer", req, d, f, req = req),
      why = c(
        "The ball moved from A is the unknown cause: favourable or not.",
        "P(fav from B) by total probability; P(moved was fav | fav from B) by Bayes"
      ),
      need = .pipsa_wiz_missing(d, req)
    ))
  }
  why <- "Two draws: P(1st and 2nd) = P(1st) P(2nd | 1st) (a two-stage tree)"
  if (is.null(d[["replace"]])) {
    why <- c(why, "replace not given: assuming WITHOUT replacement (replace = TRUE if it is put back)")
  }
  req <- c("fav", "other")
  .pipsa_wiz_rec(
    title,
    fn = "pipsa_urn_draws",
    call = .pipsa_wiz_mk(
      "pipsa_urn_draws", c("fav", "other", "replace"), d, f, req = req
    ),
    why = why,
    also = "More than two draws without replacement? pipsa_wizard(\"hypergeometric\", ...)",
    need = .pipsa_wiz_missing(d, req)
  )
}

#' @noRd
.pipsa_wiz_reliability <- function(d, ask, f) {
  title <- "Independent components and trials (chapter 4)"
  if (!is.null(d[["target"]])) {
    req <- c("p", "target")
    return(.pipsa_wiz_rec(
      title,
      fn = "pipsa_min_trials",
      call = .pipsa_wiz_mk("pipsa_min_trials", c(req, "k"), d, f, req = req),
      why = c(
        "Smallest n with P(X >= k) >= target, X ~ B(n, p);",
        "k = 1: 1 - (1 - p)^n >= target"
      ),
      need = .pipsa_wiz_missing(d, req)
    ))
  }
  .pipsa_wiz_rec(
    title,
    fn = "pipsa_system_reliability",
    call = .pipsa_wiz_mk("pipsa_system_reliability", c("p", "k"), d, f, req = "p"),
    why = c(
      "Independent components: series (all work) = prod(p_i),",
      "parallel (at least one works) = 1 - prod(1 - p_i)"
    ),
    also = c(
      "k of n: give k for P(exactly / at least / at most k work)",
      "Mixed system? Reduce it block by block (a parallel block is one component)"
    ),
    need = .pipsa_wiz_missing(d, "p")
  )
}

#' @noRd
.pipsa_wiz_table <- function(d, ask, f) {
  .pipsa_wiz_rec(
    "Two-way table (chapter 4)",
    fn = "pipsa_table_prob",
    call = .pipsa_wiz_mk("pipsa_table_prob", c("tab", "row", "col"), d, f, req = "tab"),
    why = c(
      "Joint = cell / total; marginals = row and column totals / total;",
      "P(row | col) = cell / column total; independent <=> joint = product of marginals"
    ),
    also = "Testing independence on a sample? pipsa_wizard(\"chisq\", tab = ...)",
    need = .pipsa_wiz_missing(d, "tab")
  )
}

# Chapter 5

#' @noRd
.pipsa_wiz_discrete <- function(d, ask, f) {
  has <- function(...) .pipsa_wiz_has(d, c(...))
  ask <- if (!is.null(ask)) {
    .pipsa_wiz_ask(ask, c("prob", "approx", "find_k"))
  } else if (has("const", "coef")) {
    "find_k"
  } else {
    "prob"
  }
  if (ask == "find_k") {
    p <- d[["const"]]
    return(.pipsa_wiz_rec(
      "Discrete table with an unknown constant k (chapter 5)",
      fn = "pipsa_discrete_find_k",
      call = .pipsa_wiz_mk(
        "pipsa_discrete_find_k", .pipsa_wiz_id("pipsa_discrete_find_k"), d,
        f, req = c("x", "const")
      ),
      why = c(
        "P(X = x_i) = const_i + coef_i k and the probabilities add up to 1:",
        "sum(const) + k sum(coef) = 1 -> k, then the table as usual"
      ),
      also = c(
        "P(X = x) = k * x? const = 0 for every value, coef = x",
        "Check that every P(X = x_i) is between 0 and 1 with that k"
      ),
      need = .pipsa_wiz_missing(d, c("x", "const"))
    ))
  }
  models <- c(
    "uniform", "bernoulli", "binomial", "geometric", "poisson", "negbinom"
  )
  model <- d[["model"]]
  if (!is.null(model)) {
    model <- .pipsa_wiz_ask(model, c(models, "table"), what = "model")
  } else if (has("r")) {
    model <- "negbinom"
  } else if (has("x") && has("p")) {
    model <- "table"
  } else if (has("n") && has("p")) {
    model <- "binomial"
  } else if (has("lambda")) {
    model <- "poisson"
  } else if (has("a")) {
    model <- "uniform"
  }
  if (is.null(model)) {
    return(.pipsa_wiz_rec(
      "Discrete model (chapter 5)",
      why = c(
        "Can't tell the model from the data. Give its parameters (n and p",
        "-> binomial, lambda -> poisson) or say model = \"bernoulli\" (one",
        "trial), \"geometric\" (trials until the 1st success) or \"uniform\""
      ),
      need = "model"
    ))
  }
  title <- paste0("Discrete model: ", model, " (chapter 5)")

  if (ask == "approx") {
    if (model == "binomial") {
      n <- d[["n"]]
      p <- d[["p"]]
      why <- "Course rule: n > 30 & np >= 5 & nq >= 5 -> Normal N(np, sqrt(npq)) + continuity correction; n > 30 & (np < 5 or nq < 5) -> Poisson"
      if (is.numeric(n) && is.numeric(p)) {
        np <- n * p
        nq <- n * (1 - p)
        now <- if (n <= 30) {
          "no approximation (n <= 30): exact Binomial"
        } else if (np >= 5 && nq >= 5) {
          "Normal with continuity correction"
        } else if (np < 5) {
          "Poisson(np)"
        } else {
          "Poisson(nq) counting failures"
        }
        why <- c(why, paste0(
          "Here n = ", n, ", np = ", .pipsa_wiz_num(np), ", nq = ",
          .pipsa_wiz_num(nq), " -> ", now
        ))
      }
      map <- .pipsa_wiz_id("pipsa_approx_binomial")
      return(.pipsa_wiz_rec(
        title,
        fn = "pipsa_approx_binomial",
        call = .pipsa_wiz_mk(
          "pipsa_approx_binomial", map, d, f, req = c("n", "p")
        ),
        why = why,
        also = "It also gives the exact value and the error of each approximation",
        need = .pipsa_wiz_missing(d, c("n", "p", "a|b"))
      ))
    }
    if (model == "poisson") {
      lambda <- d[["lambda"]]
      why <- "Course rule: lambda > 10 -> Normal N(lambda, sqrt(lambda)) + continuity correction"
      if (is.numeric(lambda) && lambda <= 10) {
        why <- c(why, paste0(
          "Here lambda = ", .pipsa_wiz_num(lambda),
          " <= 10: no approximation, use the exact Poisson ",
          "(the function gives it too)"
        ))
      }
      map <- .pipsa_wiz_id("pipsa_approx_poisson")
      return(.pipsa_wiz_rec(
        title,
        fn = "pipsa_approx_poisson",
        call = .pipsa_wiz_mk(
          "pipsa_approx_poisson", map, d, f, req = "lambda"
        ),
        why = why,
        need = .pipsa_wiz_missing(d, c("lambda", "a|b"))
      ))
    }
    stop(
      "The course only approximates the binomial and the Poisson; ",
      "use ask = \"prob\" for the ", model, call. = FALSE
    )
  }

  if (model == "table") {
    call <- c(
      paste0(
        "dat <- pipsa_gen_prob_dist(x = ", f("x"), ", p = ", f("p"),
        ", cumulative = TRUE)"
      ),
      "pipsa_discrete_popstats(dat)"
    )
    if (has("a", "b")) {
      call <- c(call, .pipsa_wiz_mk(
        "pipsa_discrete_interval_prob",
        c("a", "b", "include_a", "include_b"), d, f,
        lead = "pipsa_discrete_dist_fn_gen(dat)"
      ))
    }
    why <- "Table of values x_i and probabilities p_i: E[X] = sum x_i p_i, Var = E[X^2] - E[X]^2"
    p <- d[["p"]]
    if (is.numeric(p) && abs(sum(p) - 1) > 1e-9) {
      why <- c(why, paste0(
        "WARNING: the p_i add up to ", .pipsa_wiz_num(sum(p)),
        ", not 1 (an unknown constant? solve sum p_i = 1 first)"
      ))
    }
    return(.pipsa_wiz_rec(
      title,
      fn = "pipsa_discrete_popstats", call = call, why = why
    ))
  }

  if (model == "negbinom") {
    req <- c("r", "p", "n")
    return(.pipsa_wiz_rec(
      title,
      fn = "pipsa_negbinom",
      call = .pipsa_wiz_mk("pipsa_negbinom", req, d, f, req = req),
      why = c(
        "N = trial on which the r-th success happens:",
        "P(N = n) = C(n - 1, r - 1) p^r (1 - p)^(n - r), E[N] = r / p"
      ),
      also = "r = 1 is the geometric (trial of the 1st success)",
      need = .pipsa_wiz_missing(d, req)
    ))
  }
  params <- switch(model,
    uniform = c("a", "b"),
    bernoulli = "p",
    binomial = c("n", "p"),
    geometric = c("p", "max_k"),
    poisson = c("lambda", "max_k")
  )
  req <- switch(model,
    uniform = "a",
    bernoulli = ,
    geometric = "p",
    binomial = c("n", "p"),
    poisson = "lambda"
  )
  why <- switch(model,
    uniform = "Every value from a to b equally likely: E = (a + b) / 2",
    bernoulli = "One trial, success with probability p: E = p, Var = pq",
    binomial = "Number of successes in n independent trials with the same p: X ~ B(n, p), E = np, Var = npq",
    geometric = "Trials until the 1st success (UMA support 1, 2, ...): E = 1 / p, Var = (1 - p) / p^2",
    poisson = "Events in an interval of time/space at rate lambda: X ~ P(lambda), E = Var = lambda"
  )
  call <- paste0("dd <- ", .pipsa_wiz_mk(
    "pipsa_disc_dist", params, d, f,
    req = req, lead = paste0("\"", model, "\"")
  ))
  if (model != "uniform" && has("a", "b")) {
    call <- c(call, .pipsa_wiz_mk(
      "dd$prob_interval", c("a", "b", "include_a", "include_b"), d, f
    ))
  }
  also <- "dd$d(k) = P(X = k), dd$cdf(x) = P(X <= x), dd$prob_interval(a, b), dd$theoretical = E and Var"
  if (model == "poisson") {
    also <- c(also, "Rate given for another unit? Rescale lambda (3 per hour -> 6 in 2 hours)")
  }
  big <- (model == "binomial" && is.numeric(d[["n"]]) && d[["n"]] > 30) ||
    (model == "poisson" && is.numeric(d[["lambda"]]) && d[["lambda"]] > 10)
  if (big) {
    also <- c(also, "Asked to approximate? Same data with ask = \"approx\"")
  }
  .pipsa_wiz_rec(
    title,
    fn = "pipsa_disc_dist", call = call, why = why, also = also,
    need = .pipsa_wiz_missing(d, req)
  )
}

#' @noRd
.pipsa_wiz_continuous <- function(d, ask, f) {
  has <- function(...) .pipsa_wiz_has(d, c(...))
  asks <- c(
    "prob", "cond_prob", "quantile", "stats", "find_k", "find_c", "cdf",
    "pdf", "support", "find_2k"
  )
  if (is.null(ask)) {
    ask <- if (has("g1", "g2")) {
      "find_2k"
    } else if (has("g")) {
      "find_k"
    } else if (has("target_prob")) {
      "find_c"
    } else if (has("cond_a", "cond_b")) {
      "cond_prob"
    } else if (has("p")) {
      "quantile"
    } else if (has("a", "b")) {
      "prob"
    }
  } else {
    ask <- .pipsa_wiz_ask(ask, asks)
  }
  title <- "Continuous variable (chapter 5)"
  if (is.null(ask)) {
    return(.pipsa_wiz_rec(
      title,
      why = c(
        "Say what the statement asks: ask = \"prob\", \"cond_prob\",",
        "\"quantile\", \"stats\" (mean, variance, median...), \"find_k\"",
        "(constant of f), \"find_c\" (c with P(a <= X <= c) = target),",
        "\"cdf\" (F from f), \"pdf\" (f from F) or \"support\" (unknown",
        "end of the support)"
      ),
      need = "ask"
    ))
  }
  title <- paste0("Continuous variable: ", ask, " (chapter 5)")
  bounds <- c("lower", "upper")
  if (ask == "find_2k") {
    req <- c("g1", "g2", "lower", "upper", "cond_type", "cond_val")
    ct <- d[["cond_type"]]
    ends <- if (is.character(ct) && ct %in% c("prob", "ratio")) {
      c("c1", "d1")
    } else if (identical(ct, "cond_prob")) {
      c("c1", "d1", "c2", "d2")
    }
    return(.pipsa_wiz_rec(
      title,
      fn = "pipsa_cont_find_2k",
      call = .pipsa_wiz_mk(
        "pipsa_cont_find_2k", .pipsa_wiz_id("pipsa_cont_find_2k"), d, f,
        req = req
      ),
      why = c(
        "f(x) = k1 g1(x) + k2 g2(x): total area 1 plus the condition of the",
        "statement give two linear equations in k1 and k2"
      ),
      also = c(
        "cond_type: \"mean\" (E[X] = cond_val), \"prob\" (P(c1 <= X <= d1)),",
        "  \"cond_prob\" (P(c1..d1 | c2..d2)) or \"ratio\" (f(c1) / f(d1))",
        "Then sol$pdf is f(x): use it as pdf = for the other questions"
      ),
      need = .pipsa_wiz_missing(d, c(req, ends))
    ))
  }

  # F(x) is needed: given, or built from f(x) first
  with_cdf <- function() {
    if (has("cdf")) {
      return(list(
        pre = character(), lead = paste("cdf =", f("cdf")),
        why = character(), need = character()
      ))
    }
    if (has("pdf")) {
      return(list(
        pre = paste0("F_x <- ", .pipsa_wiz_mk(
          "pipsa_cont_cdf", c("pdf", "lower", "upper", "breaks"), d, f,
          req = c("lower", "upper")
        )),
        lead = "cdf = F_x",
        why = "Only f(x) given: build F(x) first with pipsa_cont_cdf()",
        need = .pipsa_wiz_missing(d, bounds)
      ))
    }
    list(
      pre = character(), lead = "cdf = ?", why = character(),
      need = "cdf (or pdf)"
    )
  }

  if (ask == "prob") {
    if (!has("cdf")) {
      lo <- if (has("a")) "a" else "lower"
      hi <- if (has("b")) "b" else "upper"
      return(.pipsa_wiz_rec(
        title,
        fn = "pipsa_cont_integrate",
        call = .pipsa_wiz_mk(
          "pipsa_cont_integrate",
          c(f = "pdf", a = lo, b = hi, breaks = "breaks"), d, f,
          req = c("pdf", lo, hi)
        ),
        why = c(
          "P(a <= X <= b) = integral of f(x) from a to b",
          "(continuous X: < and <= give the same probability)"
        ),
        also = "P(X > a): b = upper end of the support (or Inf)",
        need = .pipsa_wiz_missing(d, c("pdf", "a|lower", "b|upper"))
      ))
    }
    return(.pipsa_wiz_rec(
      title,
      fn = "pipsa_cont_prob",
      call = .pipsa_wiz_mk("pipsa_cont_prob", c("cdf", "a", "b"), d, f),
      why = "P(a <= X <= b) = F(b) - F(a)",
      need = .pipsa_wiz_missing(d, "a|b")
    ))
  }
  if (ask %in% c("cond_prob", "quantile", "find_c")) {
    cdf <- with_cdf()
    spec <- switch(ask,
      cond_prob = list(
        fn = "pipsa_cont_cond_prob",
        args = c("ev_a", "ev_b", "cond_a", "cond_b"),
        req = character(),
        why = c(
          "P(A | B) = P(A and B) / P(B): event A = [ev_a, ev_b],",
          "condition B = [cond_a, cond_b]"
        )
      ),
      quantile = list(
        fn = "pipsa_cont_quantile", args = c("p", bounds),
        req = c("p", bounds),
        why = "Solves F(x) = p (median p = 0.5, Q1 0.25, Q3 0.75, P85 0.85)"
      ),
      find_c = list(
        fn = "pipsa_find_c_for_prob",
        args = c("a", "target_prob", bounds),
        req = c("a", "target_prob", bounds),
        why = "Solves P(a <= X <= c) = target_prob, i.e. F(c) = F(a) + target_prob"
      )
    )
    return(.pipsa_wiz_rec(
      title,
      fn = spec$fn,
      call = c(cdf$pre, .pipsa_wiz_mk(
        spec$fn, spec$args, d, f,
        req = spec$req, lead = cdf$lead
      )),
      why = c(spec$why, cdf$why),
      need = c(cdf$need, .pipsa_wiz_missing(d, spec$req))
    ))
  }
  if (ask == "stats") {
    pre <- character()
    pdf_arg <- "pdf"
    why <- c(
      "E[X] = integral of x f(x), Var = E[X^2] - E[X]^2,",
      "plus median, quartiles, mode, skewness and kurtosis"
    )
    lead <- character()
    if (!has("pdf") && has("cdf")) {
      pre <- paste0("f_x <- ", .pipsa_wiz_mk(
        "pipsa_cont_pdf_from_cdf", c(F_cdf = "cdf", "lower", "upper"), d, f
      ))
      lead <- "pdf = f_x"
      pdf_arg <- character()
      why <- c(why, "Only F(x) given: get f(x) = F'(x) first")
    }
    return(.pipsa_wiz_rec(
      title,
      fn = "pipsa_cont_popstats",
      call = c(pre, .pipsa_wiz_mk(
        "pipsa_cont_popstats", c(pdf_arg, bounds, "breaks"), d, f,
        req = c(pdf_arg, bounds), lead = lead
      )),
      why = why,
      need = .pipsa_wiz_missing(d, c("pdf|cdf", bounds))
    ))
  }
  if (ask == "find_k") {
    g <- if (has("g")) "g" else "pdf"
    return(.pipsa_wiz_rec(
      title,
      fn = "pipsa_find_k_scale",
      call = .pipsa_wiz_mk(
        "pipsa_find_k_scale", c(g = g, "lower", "upper", "breaks"), d, f,
        req = c(g, bounds)
      ),
      why = c(
        "f(x) = k g(x) must integrate to 1 -> k = 1 / integral of g(x)",
        "(give g = f(x) WITHOUT the constant k)"
      ),
      also = "Is k an END of the support instead of a constant? ask = \"support\"",
      need = .pipsa_wiz_missing(d, c("g|pdf", bounds))
    ))
  }
  if (ask == "cdf") {
    return(.pipsa_wiz_rec(
      title,
      fn = "pipsa_cont_cdf",
      call = .pipsa_wiz_mk(
        "pipsa_cont_cdf", c("pdf", bounds, "breaks"), d, f,
        req = c("pdf", bounds)
      ),
      why = "F(x) = integral of f(t) from lower to x (0 below lower, 1 above upper)",
      need = .pipsa_wiz_missing(d, c("pdf", bounds))
    ))
  }
  if (ask == "pdf") {
    return(.pipsa_wiz_rec(
      title,
      fn = "pipsa_cont_pdf_from_cdf",
      call = .pipsa_wiz_mk(
        "pipsa_cont_pdf_from_cdf", c(F_cdf = "cdf", bounds), d, f,
        req = "cdf"
      ),
      why = "f(x) = F'(x)",
      need = .pipsa_wiz_missing(d, "cdf")
    ))
  }
  # support
  if (has("cdf") && !has("pdf")) {
    return(.pipsa_wiz_rec(
      title,
      fn = "pipsa_continuous_find_k_cdf",
      call = .pipsa_wiz_mk(
        "pipsa_continuous_find_k_cdf", c(F_expr = "cdf", "lower"), d, f,
        req = c("cdf", "lower")
      ),
      why = "Upper end k of the support: smallest k > lower with F(k) = 1",
      need = .pipsa_wiz_missing(d, "lower")
    ))
  }
  .pipsa_wiz_rec(
    title,
    fn = "pipsa_continuous_find_k_pdf",
    call = .pipsa_wiz_mk(
      "pipsa_continuous_find_k_pdf", c(f = "pdf", "lower", "breaks"), d, f,
      req = c("pdf", "lower")
    ),
    why = "Upper end k of the support: integral of f(x) from lower to k = 1",
    need = .pipsa_wiz_missing(d, c("pdf", "lower"))
  )
}

#' SD as text: sigma, or sqrt(sigma_sq) when the variance is given
#' @noRd
.pipsa_wiz_sigma_txt <- function(d, f) {
  if (!is.null(d[["sigma"]])) return(f("sigma"))
  if (!is.null(d[["sigma_sq"]])) return(paste0("sqrt(", f("sigma_sq"), ")"))
  "?"
}

#' @noRd
.pipsa_wiz_normal <- function(d, ask, f) {
  has <- function(...) .pipsa_wiz_has(d, c(...))
  title <- "Normal distribution (chapter 5)"
  if (has("x1", "p1", "x2", "p2")) {
    req <- c("x1", "p1", "x2", "p2")
    return(.pipsa_wiz_rec(
      title,
      fn = "pipsa_normal_find_params",
      call = .pipsa_wiz_mk("pipsa_normal_find_params", req, d, f, req = req),
      why = c(
        "Two known quantiles P(X <= x1) = p1, P(X <= x2) = p2:",
        "x_i = mu + z_(p_i) sigma, two equations -> mu and sigma"
      ),
      need = .pipsa_wiz_missing(d, req)
    ))
  }
  if (has("central_prob")) {
    req <- c("mu", "a", "b", "central_prob")
    return(.pipsa_wiz_rec(
      title,
      fn = "pipsa_normal_find_sigma",
      call = .pipsa_wiz_mk("pipsa_normal_find_sigma", req, d, f, req = req),
      why = c(
        "mu known and P(a <= X <= b) = central_prob for an interval",
        "symmetric around mu: (b - mu) / sigma = z_((1 + central_prob) / 2)"
      ),
      need = .pipsa_wiz_missing(d, req)
    ))
  }
  sig <- .pipsa_wiz_sigma_txt(d, f)
  why_sd <- if (has("sigma_sq") && !has("sigma")) {
    "sigma_sq given: N(mu, sigma) takes the SD, so sigma = sqrt(sigma_sq)"
  }
  need <- .pipsa_wiz_missing(d, c("mu", "sigma|sigma_sq"))
  mu <- if (has("mu")) f("mu") else "?"
  if (identical(ask, "cutoff") || has("bottom", "top")) {
    rest <- .pipsa_wiz_mk("", c("bottom", "top", "value", "N"), d, f)
    rest <- substr(rest, 2, nchar(rest) - 1)
    return(.pipsa_wiz_rec(
      title,
      fn = "pipsa_normal_cutoff",
      call = paste0(
        "pipsa_normal_cutoff(mu = ", mu, ", sigma = ", sig,
        if (nzchar(rest)) paste0(", ", rest), ")"
      ),
      why = c(
        "Leave out the lowest share \"bottom\" and the highest \"top\":",
        "lower = mu + z_(bottom) sigma, upper = mu + z_(1 - top) sigma",
        why_sd
      ),
      also = "N gives the expected counts; value a probability among the admitted",
      need = c(need, .pipsa_wiz_missing(d, "bottom|top"))
    ))
  }
  if (has("p")) {
    return(.pipsa_wiz_rec(
      title,
      call = paste0("qnorm(", f("p"), ", mean = ", mu, ", sd = ", sig, ")"),
      why = c("Quantile: the x with P(X <= x) = p", why_sd),
      also = "P(X > x) = p? Use 1 - p, or lower.tail = FALSE",
      need = need
    ))
  }
  ab <- .pipsa_wiz_mk("", c("a", "b"), d, f)
  ab <- substr(ab, 2, nchar(ab) - 1)
  call <- paste0(
    "pipsa_normal_prob(mu = ", mu, ", sigma = ", sig,
    if (nzchar(ab)) paste0(", ", ab), ")"
  )
  .pipsa_wiz_rec(
    title,
    fn = "pipsa_normal_prob",
    call = call,
    why = c(
      "Z = (X - mu) / sigma ~ N(0, 1): P(a <= X <= b) = Phi(z_b) - Phi(z_a)",
      why_sd
    ),
    also = c(
      "Sum of independent Normals: N(sum mu_i, sqrt(sum sigma_i^2))",
      "Sum or mean of n iid variables: pipsa_wizard(\"clt\", ...)",
      "The value x for a given probability: add p = ..."
    ),
    need = c(need, .pipsa_wiz_missing(d, "a|b"))
  )
}

#' @noRd
.pipsa_wiz_clt <- function(d, ask, f) {
  mode <- d[["mode"]]
  why <- "Central Limit Theorem for n iid variables X_i with mean mu and SD sigma:"
  why <- c(why, if (is.null(mode)) {
    "Sum Sn ~ N(n mu, sigma sqrt(n)); mean Xbar ~ N(mu, sigma / sqrt(n))"
  } else if (identical(mode, "sum")) {
    "Sum Sn = X_1 + ... + X_n ~ N(n mu, sigma sqrt(n))"
  } else {
    "Mean Xbar ~ N(mu, sigma / sqrt(n))"
  })
  n <- d[["n"]]
  if (is.numeric(n) && n <= 30) {
    why <- c(why, paste0(
      "n = ", n, " is small: the CLT is an approximation for large n ",
      "(exact only if the X_i are Normal)"
    ))
  }
  if (!is.null(d[["sigma_sq"]]) && is.null(d[["sigma"]])) {
    why <- c(why, "sigma_sq given: the function takes the SD, sigma = sqrt(sigma_sq)")
  }
  sig <- .pipsa_wiz_sigma_txt(d, f)
  rest <- .pipsa_wiz_mk(
    "", c("n", "mode", "a", "b"), d, f,
    req = c("n", "mode")
  )
  rest <- substr(rest, 2, nchar(rest) - 1)
  mu <- if (is.null(d[["mu"]])) "?" else f("mu")
  .pipsa_wiz_rec(
    "Central Limit Theorem (chapter 5)",
    fn = "pipsa_clt_prob",
    call = paste0(
      "pipsa_clt_prob(mu = ", mu, ", sigma = ", sig, ", ", rest, ")"
    ),
    why = why,
    also = c(
      "mu and sigma are those of ONE variable X_i",
      "X_i Binomial or Poisson? pipsa_wizard(\"discrete\", ..., ask = \"approx\")"
    ),
    need = .pipsa_wiz_missing(
      d, c("mu", "sigma|sigma_sq", "n", "mode", "a|b")
    )
  )
}

#' @noRd
.pipsa_wiz_cont_model <- function(d, ask, f) {
  has <- function(...) .pipsa_wiz_has(d, c(...))
  ask <- if (!is.null(ask)) {
    .pipsa_wiz_ask(ask, c("uniform", "exponential"))
  } else if (has("rate", "mean")) {
    "exponential"
  } else {
    "uniform"
  }
  if (ask == "exponential") {
    fn <- "pipsa_cont_exponential"
    return(.pipsa_wiz_rec(
      "Exponential distribution (chapter 5)",
      fn = fn,
      call = .pipsa_wiz_mk(fn, .pipsa_wiz_id(fn), d, f),
      why = c(
        "Waiting time X ~ Exp(lambda): F(x) = 1 - e^(-lambda x),",
        "E = 1 / lambda, Var = 1 / lambda^2; memoryless: P(X > s + t | X > s) = P(X > t)"
      ),
      also = "Given the mean instead of the rate? mean = ... (rate = 1 / mean)",
      need = .pipsa_wiz_missing(d, "rate|mean")
    ))
  }
  fn <- "pipsa_cont_uniform"
  req <- c("a", "b")
  .pipsa_wiz_rec(
    "Continuous uniform (chapter 5)",
    fn = fn,
    call = .pipsa_wiz_mk(fn, .pipsa_wiz_id(fn), d, f, req = req),
    why = c(
      "X ~ U(a, b): f(x) = 1 / (b - a) on [a, b],",
      "E = (a + b) / 2, Var = (b - a)^2 / 12"
    ),
    need = .pipsa_wiz_missing(d, req)
  )
}

#' @noRd
.pipsa_wiz_linear <- function(d, ask, f) {
  fn <- "pipsa_linear_rv"
  has <- function(...) .pipsa_wiz_has(d, c(...))
  if (has("coef", "means", "vars")) {
    req <- c("coef", "means", "vars")
    why <- c(
      "W = sum(c_i X_i) + b, X_i independent:",
      "E[W] = sum(c_i E[X_i]) + b, Var(W) = sum(c_i^2 Var(X_i))"
    )
  } else {
    req <- c("mean_x", "var_x")
    why <- "Y = aX + b: E[Y] = a E[X] + b, Var(Y) = a^2 Var(X), SD(Y) = |a| SD(X)"
  }
  .pipsa_wiz_rec(
    "Linear transformation / combination (chapter 5)",
    fn = fn,
    call = .pipsa_wiz_mk(fn, .pipsa_wiz_id(fn), d, f, req = req),
    why = c(why, "b moves the mean but not the variance"),
    also = c(
      "X - Y: coef = c(1, -1), and the variances still ADD",
      "Normal variables? normal_a, normal_b give P(normal_a <= Y <= normal_b)"
    ),
    need = .pipsa_wiz_missing(d, req)
  )
}

# Chapter 6

#' @noRd
.pipsa_wiz_estimate <- function(d, ask, f) {
  if (identical(ask, "compare") || .pipsa_wiz_has(d, c("T1", "T2"))) {
    fn <- "pipsa_compare_estimators"
    return(.pipsa_wiz_rec(
      "Comparing estimators (chapter 6)",
      fn = fn,
      call = .pipsa_wiz_mk(fn, .pipsa_wiz_id(fn), d, f, req = c("T1", "T2")),
      why = c(
        "T = w1 X1 + ... + wn Xn: E[T] = mu sum(w_i), so unbiased <=> sum(w_i) = 1;",
        "Var(T) = sigma^2 sum(w_i^2): the smaller, the more efficient"
      ),
      need = .pipsa_wiz_missing(d, c("T1", "T2"))
    ))
  }
  .pipsa_wiz_rec(
    "Point estimators (chapter 6)",
    fn = "pipsa_point_estimators",
    call = .pipsa_wiz_mk(
      "pipsa_point_estimators", .pipsa_wiz_id("pipsa_point_estimators"),
      d, f,
      req = "x"
    ),
    why = c(
      "xbar estimates mu, the quasi-variance s^2 (divides by n - 1)",
      "estimates sigma^2 without bias, p_hat estimates p"
    ),
    also = "s_n^2 (divides by n) is the BIASED estimator",
    need = .pipsa_wiz_missing(d, "x")
  )
}

#' @noRd
.pipsa_wiz_sampling <- function(d, ask, f) {
  has <- function(...) .pipsa_wiz_has(d, c(...))
  if (is.null(ask)) {
    ask <- if (has("s2_low", "s2_high")) {
      "variance"
    } else if (has("p") && !has("mu", "sigma", "sigma_sq", "s", "s_sq")) {
      "proportion"
    } else {
      "mean"
    }
  } else {
    ask <- .pipsa_wiz_ask(ask, c("mean", "variance", "proportion"))
  }
  if (ask == "proportion") {
    fn <- "pipsa_sampling_prop_prob"
    why <- "p_hat ~ N(p, sqrt(p (1 - p) / n)) for n large (np >= 5 and n(1 - p) >= 5)"
    p <- d[["p"]]
    n <- d[["n"]]
    if (is.numeric(p) && is.numeric(n) && min(n * p, n * (1 - p)) < 5) {
      why <- c(why, paste0(
        "WARNING: here np = ", .pipsa_wiz_num(n * p), ", n(1 - p) = ",
        .pipsa_wiz_num(n * (1 - p)), ": the Normal approximation is poor"
      ))
    }
    return(.pipsa_wiz_rec(
      "Probability about the sample proportion (chapter 6)",
      fn = fn,
      call = .pipsa_wiz_mk(fn, .pipsa_wiz_id(fn), d, f, req = c("p", "n")),
      why = why,
      need = .pipsa_wiz_missing(d, c("p", "n", "a|b"))
    ))
  }
  n <- .pipsa_wiz_size(d, "x", "ni", "n")
  if (ask == "variance") {
    fn <- "pipsa_sampling_var_prob"
    df <- if (is.na(n)) "n - 1" else n - 1
    why <- paste0("(n - 1) S^2 / sigma^2 ~ Chi-square(", df, ")")
    if (isTRUE(d[["s_biased"]])) {
      why <- "s_biased = TRUE: n S_n^2 / sigma^2 ~ Chi-square(n - 1)"
    }
    return(.pipsa_wiz_rec(
      "Probability about the sample variance (chapter 6)",
      fn = fn,
      call = .pipsa_wiz_mk(fn, .pipsa_wiz_id(fn), d, f, req = "n"),
      why = why,
      need = .pipsa_wiz_missing(
        d, c("n", "sigma_sq|sigma|sigma2", "s2_low|s2_high")
      )
    ))
  }
  fn <- "pipsa_sampling_mean_prob"
  why <- if (has("sigma", "sigma_sq")) {
    "sigma known -> Xbar ~ N(mu, sigma / sqrt(n))"
  } else if (is.na(n)) {
    "sigma unknown: Normal with s if n > 30, else (Xbar - mu) / (S / sqrt(n)) ~ t(n - 1)"
  } else if (n > 30) {
    paste0("sigma unknown but n = ", n, " > 30 -> Normal using s")
  } else {
    paste0(
      "sigma unknown and n = ", n, " <= 30 -> (Xbar - mu) / (S / sqrt(n)) ~ t(",
      n - 1, ")"
    )
  }
  if (is.numeric(d[["N"]]) && is.finite(d[["N"]])) {
    why <- c(why, paste0(
      "Finite population N = ", d[["N"]], ": SE times sqrt((N - n) / (N - 1))"
    ))
  }
  .pipsa_wiz_rec(
    "Probability about the sample mean (chapter 6)",
    fn = fn,
    call = .pipsa_wiz_mk(fn, .pipsa_wiz_id(fn), d, f, req = c("mu", "n")),
    why = why,
    also = "P(sample variance in [s2_low, s2_high])? ask = \"variance\"",
    need = .pipsa_wiz_missing(
      d, c("mu", "n", "sigma|sigma_sq|s|s_sq", "a|b")
    )
  )
}

#' @noRd
.pipsa_wiz_sample_size <- function(d, ask, f) {
  has <- function(...) .pipsa_wiz_has(d, c(...))
  why <- character()
  if (is.null(ask)) {
    if (has("sigma", "sigma_sq")) {
      ask <- "mean"
    } else {
      ask <- "proportion"
      if (!has("p")) {
        why <- c(
          "No sigma and no p: assuming a PROPORTION with p = 0.5 (worst case,",
          "largest n). For a mean, give sigma"
        )
      }
    }
  } else {
    ask <- .pipsa_wiz_ask(ask, c("mean", "proportion"))
  }
  also <- c(
    "E is the margin of error (half the width of the interval)",
    "For a proportion, E as a decimal: 3% -> 0.03"
  )
  if (has("current_n")) {
    also <- c(also, "current_n given: the result also says how many MORE are needed")
  }
  if (ask == "mean") {
    fn <- "pipsa_sample_size_mean"
    if (!has("sigma") && has("sigma_sq")) {
      why <- c(why, "sigma_sq given: the function takes the SD, sigma = sqrt(sigma_sq)")
    }
    call <- .pipsa_wiz_mk(
      fn, c("E", "alpha", "conf", "N", "current_n"), d, f,
      req = "E", extra = paste("sigma =", .pipsa_wiz_sigma_txt(d, f))
    )
    return(.pipsa_wiz_rec(
      "Sample size for a mean (chapter 6)",
      fn = fn, call = call,
      why = c("n = (z_(alpha/2) sigma / E)^2, rounded UP", why),
      also = also,
      need = .pipsa_wiz_missing(d, c("E", "sigma|sigma_sq"))
    ))
  }
  fn <- "pipsa_sample_size_prop"
  .pipsa_wiz_rec(
    "Sample size for a proportion (chapter 6)",
    fn = fn,
    call = .pipsa_wiz_mk(fn, .pipsa_wiz_id(fn), d, f, req = "E"),
    why = c(
      "n = z_(alpha/2)^2 p q / E^2, rounded UP (p = 0.5 if no estimate)",
      why
    ),
    also = also,
    need = .pipsa_wiz_missing(d, "E")
  )
}

#' @noRd
.pipsa_wiz_ci <- function(d, ask, f) {
  .pipsa_wiz_inference(d, ask, f, test = FALSE)
}

#' @noRd
.pipsa_wiz_ht <- function(d, ask, f) {
  .pipsa_wiz_inference(d, ask, f, test = TRUE)
}

#' Sample variance of sample i (quasi), or NA: from s_i_sq, s_i or raw x_i
#' @noRd
.pipsa_wiz_var <- function(d, i, n) {
  v <- d[[paste0("s", i, "_sq")]]
  if (is.null(v) && !is.null(d[[paste0("s", i)]])) v <- d[[paste0("s", i)]]^2
  if (!is.null(v)) {
    if (isTRUE(d[["s_biased"]])) v <- v * n / (n - 1)
    return(v)
  }
  x <- d[[paste0("x", i)]]
  if (!is.numeric(x)) return(NA_real_)
  ni <- d[[paste0("ni", i)]]
  stats::var(if (is.null(ni)) x else rep(x, ni))
}

#' Confidence intervals and hypothesis tests: which parameter, z or t, ...
#' @noRd
.pipsa_wiz_inference <- function(d, ask, f, test) {
  has <- function(...) .pipsa_wiz_has(d, c(...))
  params <- c(
    "mean", "variance", "proportion", "poisson", "diff_means", "ratio_var",
    "diff_prop"
  )
  why <- character()
  also <- character()
  if (is.null(ask)) {
    ask <- if (isTRUE(d[["paired"]])) {
      "diff_means"
    } else if (has("p1", "p2", "succ1", "succ2")) {
      "diff_prop"
    } else if (has(
      "xbar1", "xbar2", "mean1", "mean2", "sigma1", "sigma2", "sigma1_sq",
      "sigma2_sq", "equal_var"
    )) {
      "diff_means"
    } else if (has("s1", "s2", "s1_sq", "s2_sq")) {
      "ratio_var"
    } else if (has("x1", "x2", "n1", "n2")) {
      "diff_means"
    } else if (has("p_hat", "successes")) {
      "proportion"
    } else if (has("lambda_hat")) {
      "poisson"
    } else {
      "mean"
    }
    also <- c(also, paste0(
      "Parameter guessed from the data: ", ask, ". Another one? ask = ",
      paste0("\"", setdiff(params, ask), "\"", collapse = ", ")
    ))
  } else {
    ask <- .pipsa_wiz_ask(ask, params)
  }
  alpha <- if (has("conf")) {
    1 - d[["conf"]]
  } else if (has("alpha")) {
    d[["alpha"]]
  } else {
    0.05
  }
  if (!has("conf", "alpha")) {
    why <- c(why, "No conf/alpha given: alpha = 0.05 (95%) by default")
  }
  need <- character()
  if (test && ask %in% c("mean", "variance", "proportion", "poisson")) {
    need <- .pipsa_wiz_missing(d, "null_value")
  }

  # ---- The rule behind each parameter ----
  if (ask == "mean") {
    n <- .pipsa_wiz_size(d, "x", "ni", "n")
    why <- c(why, if (has("sigma", "sigma_sq")) {
      "sigma known -> Z = (xbar - mu) / (sigma / sqrt(n)) ~ N(0, 1)"
    } else if (is.na(n)) {
      "sigma unknown: Normal if n > 30, else Student t(n - 1) (n not given yet)"
    } else if (n > 30) {
      paste0("sigma unknown but n = ", n, " > 30 -> Normal using s (course rule)")
    } else {
      paste0("sigma unknown and n = ", n, " <= 30 -> Student t with ", n - 1, " df")
    })
    if (is.numeric(d[["N"]]) && is.finite(d[["N"]])) {
      why <- c(why, "Finite population N: SE times sqrt((N - n) / (N - 1))")
    }
    if (has("s", "s_sq") && !has("s_biased")) {
      also <- c(also, "s must be the QUASI-SD (divides by n - 1); if it divides by n, add s_biased = TRUE")
    }
    if (!has("x")) {
      need <- c(need, .pipsa_wiz_missing(
        d, c("xbar", "n", "s|s_sq|sigma|sigma_sq")
      ))
    }
  } else if (ask == "variance") {
    n <- .pipsa_wiz_size(d, "x", "ni", "n")
    df <- if (is.na(n)) "n - 1" else n - 1
    why <- c(why, paste0("(n - 1) s^2 / sigma^2 ~ Chi-square(", df, ")"))
    if (test) {
      also <- c(also, "null_value is the VARIANCE sigma0^2 (square sigma0 if the statement gives the SD)")
    }
    if (!has("x")) need <- c(need, .pipsa_wiz_missing(d, c("n", "s|s_sq")))
  } else if (ask == "proportion") {
    n <- .pipsa_wiz_size(d, "x", "ni", "n")
    why <- c(why, "p_hat ~ N(p, sqrt(p q / n)) for large n")
    if (test) {
      why <- c(why, "The z statistic uses p_hat in the standard error (UMA convention)")
      if (!is.na(n) && n <= 30 && !has("exact_binomial")) {
        why <- c(why, paste0(
          "n = ", n, " <= 30 -> exact Binomial B(n, p0) test recommended"
        ))
      }
    } else if (!is.na(n) && n <= 30) {
      also <- c(also, paste0("n = ", n, " is small for the Normal approximation"))
    }
    if (!has("x") || !test) {
      need <- c(need, .pipsa_wiz_missing(d, c("n", "p_hat|successes")))
    }
  } else if (ask == "poisson") {
    why <- c(why, "lambda_hat = xbar ~ N(lambda, sqrt(lambda / n)) for large n")
    if (!has("x")) need <- c(need, .pipsa_wiz_missing(d, c("lambda_hat", "n")))
  } else if (ask == "diff_means") {
    if (isTRUE(d[["paired"]])) {
      nd <- if (is.numeric(d[["x1"]])) length(d[["x1"]]) else NA
      why <- c(
        why,
        "Paired data (same individuals measured twice): works with d = x1 - x2",
        if (is.na(nd)) {
          "n_d > 30 -> Normal, else t(n_d - 1)"
        } else if (nd > 30) {
          paste0("n_d = ", nd, " > 30 -> Normal")
        } else {
          paste0("n_d = ", nd, " <= 30 -> t(", nd - 1, ")")
        }
      )
      need <- c(need, .pipsa_wiz_missing(d, c("x1", "x2")))
    } else {
      n1 <- .pipsa_wiz_size(d, "x1", "ni1", "n1")
      n2 <- .pipsa_wiz_size(d, "x2", "ni2", "n2")
      known1 <- has("sigma1", "sigma1_sq")
      known2 <- has("sigma2", "sigma2_sq")
      if (known1 && known2) {
        why <- c(why, "Both sigmas known -> Normal")
      } else {
        if (known1 || known2) {
          why <- c(why, "Only ONE sigma given: the function uses both sample SDs")
        }
        if (is.na(n1) || is.na(n2)) {
          why <- c(why, "sigmas unknown: Normal if n1 + n2 > 30, else pooled t or Welch UMA t")
        } else if (n1 + n2 > 30) {
          why <- c(why, paste0(
            "sigmas unknown but n1 + n2 = ", n1 + n2, " > 30 -> Normal with s1, s2"
          ))
        } else {
          why <- c(why, paste0("sigmas unknown and n1 + n2 = ", n1 + n2, " <= 30:"))
          eq <- d[["equal_var"]]
          v1 <- .pipsa_wiz_var(d, 1, n1)
          v2 <- .pipsa_wiz_var(d, 2, n2)
          if (is.null(eq) && !is.na(v1) && !is.na(v2)) {
            f_ratio <- v1 / v2
            lo <- stats::qf(alpha / 2, n1 - 1, n2 - 1)
            hi <- stats::qf(1 - alpha / 2, n1 - 1, n2 - 1)
            eq <- f_ratio >= lo && f_ratio <= hi
            why <- c(why, paste0(
              "Preliminary F test: F = s1^2 / s2^2 = ", .pipsa_wiz_num(f_ratio),
              if (eq) " in " else " outside ",
              "[", .pipsa_wiz_num(lo), ", ", .pipsa_wiz_num(hi), "] -> ",
              if (eq) "equal" else "different", " variances",
              " (the function runs this test itself when equal_var is not given)"
            ))
          }
          if (is.null(eq)) {
            why <- c(why, "equal_var not given: the function picks pooled or Welch with a preliminary F test")
          } else if (eq) {
            why <- c(why, paste0(
              "Equal variances -> pooled t(n1 + n2 - 2) = t(", n1 + n2 - 2, ")"
            ))
          } else {
            df_txt <- if (!is.na(v1) && !is.na(v2)) {
              w1 <- v1 / n1
              w2 <- v2 / n2
              .pipsa_wiz_num(
                (w1 + w2)^2 / (w1^2 / (n1 + 1) + w2^2 / (n2 + 1)) - 2
              )
            } else {
              "f"
            }
            why <- c(why, paste0(
              "Different variances -> Welch UMA t(", df_txt, "), ",
              "f = (v1 + v2)^2 / (v1^2 / (n1 + 1) + v2^2 / (n2 + 1)) - 2"
            ))
            also <- c(also, "Do NOT use t.test() for Welch: the UMA degrees of freedom are different")
          }
        }
      }
      also <- c(also, "Same individuals measured twice? Add paired = TRUE with raw x1 and x2")
      for (i in 1:2) {
        if (!has(paste0("x", i))) {
          need <- c(need, .pipsa_wiz_missing(d, c(
            paste0("xbar", i, "|mean", i), paste0("n", i),
            paste0("s", i, "|s", i, "_sq|sigma", i, "|sigma", i, "_sq")
          )))
        }
      }
    }
  } else if (ask == "ratio_var") {
    n1 <- .pipsa_wiz_size(d, "x1", "ni1", "n1")
    n2 <- .pipsa_wiz_size(d, "x2", "ni2", "n2")
    df <- if (is.na(n1) || is.na(n2)) "n1 - 1, n2 - 1" else paste0(n1 - 1, ", ", n2 - 1)
    why <- c(why, paste0("(s1^2 / sigma1^2) / (s2^2 / sigma2^2) ~ F(", df, ")"))
    for (i in 1:2) {
      if (!has(paste0("x", i))) {
        need <- c(need, .pipsa_wiz_missing(d, c(
          paste0("n", i), paste0("s", i, "|s", i, "_sq")
        )))
      }
    }
  } else {
    why <- c(why, "p1_hat - p2_hat ~ N(p1 - p2, sqrt(p1 q1 / n1 + p2 q2 / n2))")
    need <- c(need, .pipsa_wiz_missing(
      d, c("n1", "n2", "p1|succ1", "p2|succ2")
    ))
  }

  # ---- The call ----
  if (test) {
    if (!has("alt", "alternative")) {
      why <- c(why, "alt not given: two-sided H1 (!=); one-sided: alt = \"<\" or \">\" (the direction of H1)")
    }
    map <- .pipsa_wiz_id("pipsa_ht", drop = "type")
    names(map) <- map
    # pipsa_ht() takes the Poisson estimate as the sample mean
    if (ask == "poisson" && has("lambda_hat")) map[["xbar"]] <- "lambda_hat"
    small_prop <- ask == "proportion" && !has("exact_binomial") &&
      !is.na(n) && n <= 30
    extra <- if (small_prop) "exact_binomial = TRUE" else character()
    fn <- "pipsa_ht"
    call <- .pipsa_wiz_mk(
      fn, map, d, f,
      req = need[!grepl(" ", need, fixed = TRUE)],
      lead = paste0("\"", ask, "\""), extra = extra
    )
    also <- c(also, "$ci also gives the confidence interval; $p_value, $decision")
  } else {
    fn <- switch(ask,
      mean = "pipsa_ci_mean",
      variance = "pipsa_ci_variance",
      proportion = "pipsa_ci_proportion",
      poisson = "pipsa_ci_poisson",
      diff_means = "pipsa_ci_diff_means",
      ratio_var = "pipsa_ci_ratio_variances",
      diff_prop = "pipsa_ci_diff_proportions"
    )
    call <- .pipsa_wiz_mk(
      fn, .pipsa_wiz_id(fn), d, f,
      req = need[!grepl(" ", need, fixed = TRUE)]
    )
    also <- c(also, "Asked to test a value instead? pipsa_wizard(\"ht\", ..., null_value = ...)")
  }
  unused <- setdiff(
    names(d),
    c(.pipsa_wiz_args[[fn]], if (test && ask == "poisson") "lambda_hat")
  )
  unused <- intersect(unused, unlist(.pipsa_wiz_args))
  if (length(unused)) {
    why <- c(why, paste0(
      "Not passed (", fn, "() has no such argument): ",
      paste(unused, collapse = ", ")
    ))
  }
  title <- paste0(
    if (test) "Hypothesis test" else "Confidence interval", ": ",
    switch(ask,
      mean = "mean mu",
      variance = "variance sigma^2",
      proportion = "proportion p",
      poisson = "Poisson lambda",
      diff_means = "difference of means mu1 - mu2",
      ratio_var = "ratio of variances sigma1^2 / sigma2^2",
      diff_prop = "difference of proportions p1 - p2"
    ),
    " (chapter 6)"
  )
  .pipsa_wiz_rec(
    title,
    fn = fn, call = call, why = why, also = also, need = need
  )
}

#' @noRd
.pipsa_wiz_chisq <- function(d, ask, f) {
  has <- function(...) .pipsa_wiz_has(d, c(...))
  if (is.null(ask)) {
    ask <- if (has("tab")) "independence" else "gof"
  } else {
    ask <- .pipsa_wiz_ask(ask, c("independence", "gof"))
  }
  if (ask == "independence") {
    fn <- "pipsa_chisq_independence"
    tab <- d[["tab"]]
    df <- if (length(dim(tab)) == 2) {
      paste0(" = (", nrow(tab), " - 1)(", ncol(tab), " - 1) = ", (nrow(tab) - 1) * (ncol(tab) - 1))
    } else {
      ""
    }
    return(.pipsa_wiz_rec(
      "Chi-square test of independence (chapter 6)",
      fn = fn,
      call = .pipsa_wiz_mk(fn, .pipsa_wiz_id(fn), d, f, req = "tab"),
      why = c(
        "Expected e_ij = n_i. n_.j / n; X^2 = sum (n_ij - e_ij)^2 / e_ij",
        paste0("~ Chi-square with df = (r - 1)(c - 1)", df)
      ),
      also = "tab: a matrix of observed counts, e.g. matrix(c(...), nrow = 2, byrow = TRUE)",
      need = .pipsa_wiz_missing(d, "tab")
    ))
  }
  fn <- "pipsa_chisq_gof"
  why <- c(
    "Goodness of fit: X^2 = sum (o_i - e_i)^2 / e_i ~ Chi-square(k - 1 - m),",
    "m = number of parameters estimated from the sample"
  )
  if (has("dist") && !has("params")) {
    why <- c(why, "dist without params: its parameters are estimated from the sample (they count in m)")
  }
  .pipsa_wiz_rec(
    "Chi-square goodness of fit (chapter 6)",
    fn = fn,
    call = .pipsa_wiz_mk(fn, .pipsa_wiz_id(fn), d, f, req = "observed"),
    why = why,
    also = "Classes with e_i < 5 are merged (merge_rule)",
    need = .pipsa_wiz_missing(d, c("observed", "probs|expected|dist"))
  )
}

#' @noRd
.pipsa_wiz_power <- function(d, ask, f) {
  has <- function(...) .pipsa_wiz_has(d, c(...))
  why <- character()
  ask <- if (!is.null(ask)) {
    .pipsa_wiz_ask(ask, c("mean", "proportion", "binom"))
  } else if (has("sigma")) {
    "mean"
  } else if (has("k_crit")) {
    "binom"
  } else {
    why <- "No sigma: assuming a test for a proportion (exact binomial test? ask = \"binom\")"
    "proportion"
  }
  req <- c("null_value", "alt_value", "n", if (ask == "mean") "sigma")
  why <- c(
    "Type I error alpha = P(reject H0 | H0 true); type II error",
    "beta = P(keep H0 | the true value is alt_value); power = 1 - beta",
    switch(ask,
      mean = "Critical value with Xbar ~ N(mu0, sigma / sqrt(n)), beta with N(mu1, sigma / sqrt(n))",
      proportion = "Critical value with p_hat ~ N(p0, sqrt(p0 q0 / n)), beta with N(p1, sqrt(p1 q1 / n))",
      binom = c(
        "Exact: X ~ B(n, p); alpha and beta are binomial sums over the rejection region",
        if (!has("k_crit")) "k_crit not given: the function finds it from alpha"
      )
    ),
    why
  )
  .pipsa_wiz_rec(
    "Errors and power of a test (chapter 6)",
    fn = "pipsa_ht_power",
    call = .pipsa_wiz_mk(
      "pipsa_ht_power", .pipsa_wiz_id("pipsa_ht_power", "type"), d, f,
      req = req, lead = paste0("type = \"", ask, "\"")
    ),
    why = why,
    also = "alt says where H1 is: \">\" when alt_value > null_value",
    need = .pipsa_wiz_missing(d, req)
  )
}

#' Print the wizard's recommendation
#' @noRd
.pipsa_wiz_print <- function(rec, oneline = NULL) {
  pad <- function(lines, head) {
    if (!length(lines)) return(invisible())
    cat(paste0("  ", c(head, rep(strrep(" ", nchar(head)), length(lines) - 1)), lines, "\n"), sep = "")
  }
  cat("\n[Wizard] ", rec$title, "\n", sep = "")
  pad(rec$why, "Why : ")
  use <- if (!is.null(rec$fn)) {
    paste0(rec$fn, "()")
  } else if (length(rec$call)) {
    "no pipsa_ function: base R formula"
  } else {
    "- (not enough data to choose yet, see Need)"
  }
  pad(use, "Use : ")
  pad(rec$call, "Call: ")
  pad(rec$also, "Also: ")
  pad(if (length(rec$need)) paste(rec$need, collapse = ", ") else "-", "Need: ")
  pad(oneline, "Same in one line: ")
  cat("\n")
}

#' The recommendation for an exercise type
#'
#' @param ex The data as expressions (what was typed), for the printed call.
#' @noRd
.pipsa_wiz_decide <- function(exercise, d, ex, ask) {
  f <- function(nm) paste(deparse(ex[[nm]], width.cutoff = 500L), collapse = " ")
  switch(exercise,
    counting = .pipsa_wiz_counting(d, ask, f),
    hypergeometric = .pipsa_wiz_hypergeometric(d, ask, f),
    events = .pipsa_wiz_events(d, ask, f),
    events3 = .pipsa_wiz_events3(d, ask, f),
    bayes = .pipsa_wiz_bayes(d, ask, f),
    urn = .pipsa_wiz_urn(d, ask, f),
    reliability = .pipsa_wiz_reliability(d, ask, f),
    table = .pipsa_wiz_table(d, ask, f),
    discrete = .pipsa_wiz_discrete(d, ask, f),
    continuous = .pipsa_wiz_continuous(d, ask, f),
    cont_model = .pipsa_wiz_cont_model(d, ask, f),
    normal = .pipsa_wiz_normal(d, ask, f),
    linear = .pipsa_wiz_linear(d, ask, f),
    clt = .pipsa_wiz_clt(d, ask, f),
    estimate = .pipsa_wiz_estimate(d, ask, f),
    sampling = .pipsa_wiz_sampling(d, ask, f),
    sample_size = .pipsa_wiz_sample_size(d, ask, f),
    ci = .pipsa_wiz_ci(d, ask, f),
    ht = .pipsa_wiz_ht(d, ask, f),
    chisq = .pipsa_wiz_chisq(d, ask, f),
    power = .pipsa_wiz_power(d, ask, f)
  )
}

### STEP-BY-STEP MODE (pipsa_wizard() with no data, interactive session)

#' Read one line from the student (its own function so tests can swap it)
#' @noRd
.pipsa_wiz_read <- function(prompt) readline(prompt)

#' Pick one option by its number (or a prefix of its name)
#'
#' @param options Character vector of labels, optionally named by key.
#' @param dont_know Label of option 0 (also a blank line), or `NULL` if the
#'   question must be answered.
#' @return The index picked, 0 for "I don't know".
#' @noRd
.pipsa_wiz_choose <- function(question, options, dont_know = NULL) {
  cat("\n", question, "\n", sep = "")
  if (!is.null(dont_know)) cat(sprintf("  %2d: %s\n", 0L, dont_know))
  cat(sprintf("  %2d: %s\n", seq_along(options), options), sep = "")
  keys <- names(options)
  repeat {
    ans <- trimws(.pipsa_wiz_read("> "))
    if (!is.null(dont_know) && ans %in% c("", "0")) return(0L)
    i <- suppressWarnings(as.integer(ans))
    if (!is.na(i) && i >= 1 && i <= length(options)) return(i)
    if (!is.null(keys) && nzchar(ans)) {
      hit <- pmatch(ans, keys)
      if (!is.na(hit)) return(hit)
    }
    cat(
      "  Type a number from ", if (is.null(dont_know)) 1 else 0, " to ",
      length(options), "\n", sep = ""
    )
  }
}

#' Pick several options by their numbers; integer(0) for none
#' @noRd
.pipsa_wiz_choose_many <- function(question, options) {
  cat("\n", question, "\n", sep = "")
  cat(sprintf("  %2d: %s\n", seq_along(options), options), sep = "")
  repeat {
    ans <- trimws(.pipsa_wiz_read("Numbers, e.g. 1 3 4 (blank: none) > "))
    if (!nzchar(ans)) return(integer())
    i <- suppressWarnings(as.integer(strsplit(ans, "[ ,;]+")[[1]]))
    if (!anyNA(i) && all(i >= 1 & i <= length(options))) return(unique(i))
    cat("  Only numbers from 1 to ", length(options), "\n", sep = "")
  }
}

#' Read data typed as in R: `5`, or `xbar = 5, n = 20`
#'
#' The values are evaluated in `env` (so `x = datos` works) and the typed
#' expressions are kept, so the printed call shows `datos`.
#'
#' @param name The name of an unnamed value, or `NULL` if names are required.
#' @return `list(d = values, ex = expressions)`, both empty for a blank line.
#' @noRd
.pipsa_wiz_value <- function(prompt, name, env) {
  repeat {
    line <- trimws(.pipsa_wiz_read(prompt))
    if (!nzchar(line)) return(list(d = list(), ex = list()))
    out <- tryCatch(
      {
        args <- as.list(str2lang(paste0("list(", line, "\n)")))[-1]
        nms <- names(args)
        if (is.null(nms)) nms <- rep("", length(args))
        unnamed <- !nzchar(nms)
        if (sum(unnamed) > (!is.null(name))) {
          stop("give each value its name, e.g. n = 20", call. = FALSE)
        }
        nms[unnamed] <- name
        names(args) <- nms
        vals <- lapply(args, eval, envir = env)
        keep <- !vapply(vals, is.null, logical(1))
        list(d = vals[keep], ex = args[keep])
      },
      error = function(e) {
        cat("  ", conditionMessage(e), ". Try again (blank: skip)\n", sep = "")
        NULL
      }
    )
    if (!is.null(out)) return(out)
  }
}

#' Plain label of a piece of data, e.g. `"Sample mean xbar [xbar]"`
#' @noRd
.pipsa_wiz_label <- function(name, ch) {
  for (cc in unique(as.character(c(ch, 4:6)))) {
    lab <- .pipsa_wiz_catalog[[cc]][name]
    if (!is.na(lab)) return(paste0(lab, " [", name, "]"))
  }
  name
}

#' How well a goal fits the data the student ticked
#'
#' +1 per field group covered, -1 per ticked name the goal can't use, -0.25
#' per field group not covered (so that, on a tie, the goal needing less
#' extra data comes first).
#'
#' @noRd
.pipsa_wiz_score <- function(goal, ticked) {
  groups <- strsplit(goal$fields, "[|+]")
  covered <- vapply(groups, function(a) any(a %in% ticked), logical(1))
  usable <- c(unlist(groups), goal$opt)
  sum(covered) - sum(!ticked %in% usable) - 0.25 * sum(!covered)
}

#' Alternatives of a "Need" item: "s (or s_sq or sigma)" -> c("s", "s_sq", "sigma")
#' @noRd
.pipsa_wiz_alts <- function(item) {
  if (!grepl(" (or ", item, fixed = TRUE)) return(item)
  c(
    sub(" \\(or .*", "", item),
    strsplit(sub(".*\\(or (.*)\\)$", "\\1", item), " or ", fixed = TRUE)[[1]]
  )
}

#' Summary statistics of each sample: not asked once its raw data is given
#' @noRd
.pipsa_wiz_summaries <- list(
  x = c("xbar", "n", "s", "s_sq", "p_hat", "successes", "lambda_hat"),
  x1 = c("xbar1", "mean1", "n1", "s1", "s1_sq"),
  x2 = c("xbar2", "mean2", "n2", "s2", "s2_sq")
)

#' The step-by-step wizard: start from what the student knows
#'
#' @param exercise Type already known, or `NULL`.
#' @param ask Already known `ask`, or `NULL`.
#' @param env Where the typed values are evaluated.
#' @return Invisibly, as pipsa_wizard().
#' @noRd
.pipsa_wiz_interactive <- function(exercise = NULL, ask = NULL,
                                   env = parent.frame()) {
  cat(
    "\n[Wizard] Answer what you know: 0 or a blank line = \"I don't know\" / skip.",
    "\n         Type values as in R: 5, 1/3, c(2, 4), datos, my_f, \"poisson\"...\n",
    sep = ""
  )
  # ---- 1. Chapter (or the type, if already given) ----
  goals <- .pipsa_wiz_goals
  if (!is.null(exercise)) {
    exercise <- match.arg(exercise, names(.pipsa_wiz_types))
    goals <- Filter(function(g) g$type == exercise, goals)
    if (!is.null(ask)) {
      same <- Filter(function(g) identical(g$ask, ask), goals)
      if (length(same)) goals <- same
    }
    chs <- .pipsa_wiz_types[[exercise]]$ch
  } else {
    i <- .pipsa_wiz_choose(
      "Which chapter is the exercise from?",
      c(
        "Chapter 4: counting and probability (events, Bayes)",
        "Chapter 5: random variables (discrete, continuous, Normal, CLT)",
        "Chapter 6: inference (estimation, intervals, tests, chi-square)"
      ),
      dont_know = "Not sure"
    )
    chs <- if (i == 0) 4:6 else (4:6)[i]
    goals <- Filter(function(g) g$ch %in% chs, goals)
  }

  d <- list()
  ex <- list()
  asked <- character()
  put <- function(v) {
    d[names(v$d)] <<- v$d
    ex[names(v$ex)] <<- v$ex
  }
  label <- function(nm) {
    if (nm %in% names(goal$labels)) {
      return(paste0(goal$labels[[nm]], " [", nm, "]"))
    }
    .pipsa_wiz_label(nm, goal$ch)
  }

  # ---- 2. What does it ask? (or start from the data) ----
  goal <- NULL
  ticked <- character()
  i <- if (length(goals) == 1) {
    1L
  } else {
    .pipsa_wiz_choose(
      "What does the statement ask?",
      vapply(goals, `[[`, "", "label"),
      dont_know = "I don't know: start from the data it gives"
    )
  }
  if (i > 0) {
    goal <- goals[[i]]
  } else {
    cat_names <- character()
    cat_labels <- character()
    for (cc in as.character(chs)) {
      cat_names <- c(cat_names, names(.pipsa_wiz_catalog[[cc]]))
      cat_labels <- c(cat_labels, paste0(
        .pipsa_wiz_catalog[[cc]],
        if (length(chs) > 1) paste0(" (ch. ", cc, ")")
      ))
    }
    picked <- .pipsa_wiz_choose_many(
      "Which data does the statement give? (only the ones you see in it)",
      cat_labels
    )
    ticked <- unique(cat_names[picked])
    if (length(ticked)) {
      score <- vapply(goals, .pipsa_wiz_score, numeric(1), ticked = ticked)
      top <- utils::head(order(-score), 3)
      i <- .pipsa_wiz_choose(
        "These fit your data best (best first). Which one is it?",
        vapply(goals[top], `[[`, "", "label"),
        dont_know = "None of these: show all"
      )
      if (i > 0) goal <- goals[[top[i]]]
    }
    if (is.null(goal)) {
      goal <- goals[[.pipsa_wiz_choose(
        "Then pick what is closest to the question:",
        vapply(goals, `[[`, "", "label")
      )]]
    }
    for (nm in ticked) {
      put(.pipsa_wiz_value(paste0(label(nm), ": "), nm, env))
      asked <- c(asked, nm)
    }
  }
  exercise <- goal$type
  ask <- goal$ask
  for (nm in names(goal$set)) {
    d[[nm]] <- goal$set[[nm]]
    ex[[nm]] <- goal$set[[nm]]
  }

  # One piece of data, or a group of alternatives ("s|s_sq|sigma")
  ask_field <- function(alts) {
    if (exercise %in% c("estimate", "ci", "ht")) {
      for (raw in names(.pipsa_wiz_summaries)) {
        if (!is.null(d[[raw]])) alts <- setdiff(alts, .pipsa_wiz_summaries[[raw]])
      }
    }
    if (any(names(d) %in% alts)) return(invisible())
    alts <- setdiff(alts, asked)
    if (!length(alts)) return(invisible())
    if (length(alts) > 1 && all(alts %in% .pipsa_wiz_ends)) {
      # The two ends of an interval: the statement may give both
      for (nm in alts) ask_field(nm)
      return(invisible())
    }
    asked <<- c(asked, alts)
    nm <- alts
    if (length(alts) > 1) {
      j <- .pipsa_wiz_choose(
        "Which of these does the statement give?",
        vapply(alts, label, ""),
        dont_know = "None of them"
      )
      if (j == 0) return(invisible())
      nm <- alts[j]
    }
    if (!is.null(.pipsa_wiz_rules[[nm]])) return(ask_rule(nm))
    put(.pipsa_wiz_value(paste0(label(nm), ": "), nm, env))
  }
  # "a+b+c": any of them, the student ticks the ones the statement gives
  ask_some <- function(alts) {
    alts <- setdiff(alts, c(names(d), asked))
    if (!length(alts)) return(invisible())
    asked <<- c(asked, alts)
    picked <- .pipsa_wiz_choose_many(
      "Which of these does the statement give? (tick all of them)",
      vapply(alts, label, "")
    )
    for (nm in alts[picked]) put(.pipsa_wiz_value(paste0(label(nm), ": "), nm, env))
  }
  ask_rule <- function(nm) {
    rule <- .pipsa_wiz_rules[[nm]]
    asked <<- union(asked, nm)
    if (!is.null(rule$when) && is.null(d[[rule$when]])) return(invisible())
    j <- .pipsa_wiz_choose(
      rule$q, rule$opts,
      dont_know = if (is.null(rule$dont_know)) {
        "I don't know / it doesn't say"
      } else {
        rule$dont_know
      }
    )
    if (j > 0) {
      ex[[nm]] <<- str2lang(names(rule$opts)[j])
      d[[nm]] <<- eval(ex[[nm]])
    }
  }

  # ---- 3. The data of the goal, then its rule questions ----
  cat("\n", goal$label, "\n", sep = "")
  for (fd in goal$fields) {
    if (grepl("+", fd, fixed = TRUE)) {
      ask_some(strsplit(fd, "+", fixed = TRUE)[[1]])
    } else {
      ask_field(strsplit(fd, "|", fixed = TRUE)[[1]])
    }
  }
  for (nm in goal$rules) if (!nm %in% asked) ask_rule(nm)

  # ---- 4. Whatever the decider still needs, then anything else ----
  repeat {
    rec <- .pipsa_wiz_decide(exercise, d, ex, ask)
    todo <- Filter(
      function(alts) !all(alts %in% asked),
      lapply(rec$need, .pipsa_wiz_alts)
    )
    if (!length(todo)) break
    for (alts in todo) {
      if (length(alts) == 1 && !is.null(.pipsa_wiz_rules[[alts]])) {
        ask_rule(alts)
      } else {
        ask_field(alts)
      }
      asked <- union(asked, alts)
    }
  }
  cat(
    "\nAnything else from the statement? Type it as name = value",
    "\n(e.g. N = 500, s_biased = TRUE); a blank line to finish.\n",
    sep = ""
  )
  repeat {
    v <- .pipsa_wiz_value("> ", NULL, env)
    if (!length(v$d)) break
    put(v)
  }

  # ---- 5. The recommendation ----
  known <- c(
    unlist(.pipsa_wiz_args[.pipsa_wiz_types[[exercise]]$fns]),
    .pipsa_wiz_types[[exercise]]$extra
  )
  unknown <- setdiff(names(d), known)
  if (length(unknown)) {
    cat("\n(Not used for \"", exercise, "\": ", paste(unknown, collapse = ", "), ")\n", sep = "")
  }
  rec <- .pipsa_wiz_decide(exercise, d, ex, ask)
  args <- vapply(names(ex), function(nm) {
    paste(nm, "=", paste(deparse(ex[[nm]], width.cutoff = 500L), collapse = " "))
  }, "")
  oneline <- paste0(
    "pipsa_wizard(", paste(c(
      paste0("\"", exercise, "\""), args,
      if (!is.null(ask)) paste0("ask = \"", ask, "\"")
    ), collapse = ", "), ")"
  )
  .pipsa_wiz_print(rec, oneline)
  invisible(rec[c("fn", "call", "why", "also", "need")])
}

#' Exam wizard: which function fits this exercise?
#'
#' Give the kind of exercise and the data of the statement; the wizard tells
#' you which function of chapters 4 to 6 to use, why (the course rule behind
#' the choice: z or t, pooled or Welch, which approximation...) and prints the
#' call ready to paste. It only recommends: it never runs the function.
#'
#' @section Theory & Exam Note:
#' **Step by step.** In an interactive session, `pipsa_wizard()` with no data
#' asks you questions and starts from whatever you know: the chapter, what the
#' statement asks (if you don't know, tick the data it gives and it suggests
#' the exercises that fit), the data in plain words ("Sample mean", "Population
#' SD, KNOWN"...) and the course-rule questions (equal variances? H1?). Answer
#' 0 or leave it blank for "I don't know". At the end it also prints the same
#' recommendation as a one-line `pipsa_wizard(...)` call. `pipsa_wizard("ci")`
#' starts it already knowing the type.
#'
#' **In one line.** Give the type and the data. Outside an interactive
#' session, `pipsa_wizard()` with no arguments lists the exercise types and
#' the data each one takes:
#' - Chapter 4: `"counting"`, `"hypergeometric"`, `"events"`, `"bayes"`.
#' - Chapter 5: `"discrete"`, `"continuous"`, `"normal"`, `"clt"`.
#' - Chapter 6: `"estimate"`, `"sampling"`, `"sample_size"`, `"ci"`, `"ht"`,
#'   `"chisq"`.
#'
#' Name the data as in the functions it recommends (`xbar`, `n`, `s`,
#' `sigma_sq`, `p_hat`, `successes`, `x1`, `x2`, `tab`, ...). Pass vectors and
#' R functions through variables (`x = datos`, `pdf = f`) so the printed call
#' uses those names. When the data alone can't decide, `ask` says what the
#' statement asks for (e.g. `ask = "quantile"`, `ask = "variance"`).
#'
#' "Need" lists the data still missing; in the call they appear as `?`.
#' This file depends on no other file: paste it alone to use it in the exam.
#'
#' @param exercise Kind of exercise (prefixes work, e.g. `"hyper"`), or
#'   nothing to list them all.
#' @param ... The data of the statement, every one with its name.
#' @param ask What is asked, when the data alone can't decide: the parameter
#'   for `"ci"` / `"ht"` (`"mean"`, `"variance"`, `"proportion"`,
#'   `"poisson"`, `"diff_means"`, `"ratio_var"`, `"diff_prop"`), `"prob"` or
#'   `"approx"` for `"discrete"`, `"prob"`, `"quantile"`, ... for
#'   `"continuous"`, `"mean"` or `"variance"` for `"sampling"`, ...
#' @return Invisibly, a list with `$fn` (function name), `$call` (the line(s)
#'   to paste), `$why`, `$also` and `$need`; with no `exercise`, the names of
#'   the exercise types.
#' @examples
#' pipsa_wizard()
#' pipsa_wizard("ci", xbar = 5, n = 20, s = 2, conf = 0.95)
#' datos <- c(2.3, 1.9, 2.4, 2.6, 2.1, 2.2, 2.5, 1.8)
#' pipsa_wizard("ht", x = datos, null_value = 2, alt = ">")
#' pipsa_wizard("ci", xbar1 = 10, xbar2 = 12, n1 = 8, n2 = 10, s1 = 2, s2 = 3)
#' pipsa_wizard("discrete", n = 200, p = 0.01, a = 5, ask = "approx")
#' pipsa_wizard("normal", x1 = 60, p1 = 0.1, x2 = 80, p2 = 0.9)
#' f <- function(x) x / 2
#' pipsa_wizard("continuous", pdf = f, lower = 0, upper = 2, p = 0.5)
#' @export
pipsa_wizard <- function(exercise = NULL, ..., ask = NULL) {
  # ---- [1. GUARDS & INPUTS] ----
  types <- .pipsa_wiz_types
  if (...length() == 0 && interactive()) {
    # No data: ask step by step, starting from what the student knows
    return(.pipsa_wiz_interactive(exercise, ask, parent.frame()))
  }
  if (is.null(exercise)) {
    cat("\n[Wizard] pipsa_wizard(\"<type>\", <data>, ask = ...). Types:\n")
    for (ch in 4:6) {
      cat("\n  Chapter", ch, "\n")
      for (nm in names(types)[vapply(types, `[[`, numeric(1), "ch") == ch]) {
        cat(sprintf("    %-15s %s\n", nm, types[[nm]]$desc))
        cat(sprintf("    %-15s give: %s\n", "", types[[nm]]$give))
      }
    }
    cat("\nIn an interactive session, pipsa_wizard() asks you step by step.\n\n")
    return(invisible(names(types)))
  }
  exercise <- match.arg(exercise, names(types))
  d <- list(...)
  ex <- as.list(substitute(list(...)))[-1]
  if (length(d) && (is.null(names(d)) || any(!nzchar(names(d))))) {
    stop("Give every piece of data with its name, e.g. n = 20", call. = FALSE)
  }
  keep <- !vapply(d, is.null, logical(1))
  d <- d[keep]
  ex <- ex[keep]
  known <- c(unlist(.pipsa_wiz_args[types[[exercise]]$fns]), types[[exercise]]$extra)
  unknown <- setdiff(names(d), known)
  if (length(unknown)) {
    hint <- vapply(unknown, function(u) {
      dist <- utils::adist(u, known)[1, ]
      if (min(dist) <= 2) paste0(" (did you mean ", known[which.min(dist)], "?)") else ""
    }, character(1))
    warning(
      "Not used by the wizard for \"", exercise, "\": ",
      paste0(unknown, hint, collapse = ", "),
      call. = FALSE
    )
  }

  # ---- [2. CORE] ----
  rec <- .pipsa_wiz_decide(exercise, d, ex, ask)

  # ---- [3. OUTPUT] ----
  .pipsa_wiz_print(rec)
  invisible(rec[c("fn", "call", "why", "also", "need")])
}
