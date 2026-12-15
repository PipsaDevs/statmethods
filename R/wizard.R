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
# At the end, the exam guide: a briefing per kind of exercise and examples of
# each value, shown as you answer and looked up with pipsa_exam_examples().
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
  pipsa_ci_proportion = c("alpha", "n", "p_hat", "successes", "conf", "N"),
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
  three_events = list(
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
  unif_exp = list(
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
    c1 = "The condition goes from c1 (\"ratio\": f(d1) = cond_val * f(c1))",
    d1 = "The condition goes to d1 (\"ratio\": f(d1) = cond_val * f(c1))",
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
    dist = "Distribution to fit, in quotes: \"poisson\", \"binomial\", \"normal\", \"exponential\" or \"uniform\"",
    values = "Value of each class, as c(0, 1, 2, ...) (Poisson, binomial)",
    breaks = "Class limits, k + 1 of them, as c(...) (Normal, exponential; uniform with intervals)",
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
      "\"ratio\"" = "A ratio: f(d1) = cond_val * f(c1)"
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
#' @param topic Its exam briefing in `.pipsa_wiz_topics` (shown once picked).
#' @param labels Labels that replace the catalog's for this goal only (when a
#'   name means something else here, e.g. `a` in Y = aX + b).
#' @noRd
.pipsa_wiz_goal <- function(ch, type, label, ask = NULL, set = list(),
                            fields = character(), opt = character(),
                            rules = character(), topic = NULL,
                            labels = character()) {
  list(
    ch = ch, type = type, label = label, ask = ask, set = set,
    fields = fields, opt = opt, rules = rules, topic = topic, labels = labels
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
    lab = "a proportion p", fields = c("n", "p_hat|successes"), opt = "N"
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
  one_sample <- c("mean", "variance", "proportion", "poisson")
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
        rules = c(pr$rules, if (test) "alt"),
        topic = paste0(
          "ch6_", if (test) "ht" else "ci", "_",
          if (nm %in% one_sample) "1sample" else "2sample"
        )
      )
    })
  }
  bounds <- c("a", "b")
  incl <- c("include_a", "include_b")
  cont <- function(ask, label, fields, opt = "breaks",
                   topic = "ch5_cont_pdf_cdf") {
    g(5, "continuous", paste0("X given by f(x) or F(x): ", label),
      ask = ask, fields = fields, opt = opt, topic = topic
    )
  }
  disc <- function(..., topic = "ch5_disc_model") g(5, "discrete", ..., topic = topic)
  power <- function(ask, label, fields) {
    g(6, "power", paste("Power / type II error of a test:", label),
      ask = ask, fields = c("null_value", "alt_value", "n", fields, "alpha"),
      rules = "alt", topic = "ch6_power",
      labels = c(null_value = "Value under H0 (mu0 or p0)")
    )
  }
  fx <- c("pdf|cdf", "lower", "upper")
  c(
    list(
      # Chapter 4
      g(4, "counting", "How many ways: arrangements, orderings or groups",
        fields = c("n", "k"), rules = c("order", "repetition"),
        topic = "ch4_counting"
      ),
      g(4, "counting",
        "Orderings of ALL n elements when some are equal (anagrams: MISSISSIPPI)",
        fields = c("n", "reps"), topic = "ch4_counting"
      ),
      g(4, "hypergeometric",
        "A probability drawing WITHOUT replacement (e.g. 3 defective out of 20)",
        fields = c("N", "K", "n", "k"), topic = "ch4_hypergeom"
      ),
      g(4, "urn", "Two draws in a row from an urn (with or without replacement)",
        fields = c("fav", "other"), rules = "replace", topic = "ch4_urn_draws"
      ),
      g(4, "urn", "A ball is moved from urn A to urn B, then one is drawn from B",
        fields = c("a_fav", "a_other", "b_fav", "b_other"),
        topic = "ch4_urn_draws"
      ),
      g(4, "events", "Two events: P(A or B), P(A | B), are they independent?",
        fields = c("pA", "pB", "pAB"), topic = "ch4_events2"
      ),
      g(4, "events",
        "Two events from other data: P(A or B), P(B | A), a two-stage tree...",
        fields = c(
          "pA",
          "pB+pAB+p_union+pA_given_B+pB_given_A+pB_given_notA+p_only_A+p_only_B"
        ),
        rules = c("indep", "incomp"), topic = "ch4_events2"
      ),
      g(4, "three_events", "Three events A, B, C: union, none, exactly one...",
        fields = c("pA", "pB", "pC", "pAB", "pAC", "pBC", "pABC"),
        opt = "total", rules = "indep", topic = "ch4_events3",
        labels = c(
          pA = "P(A), or how many are in A (then give total)",
          pB = "P(B), or how many are in B",
          pC = "P(C), or how many are in C"
        )
      ),
      g(4, "table",
        "A two-way table: joint, marginal and conditional probabilities",
        fields = c("tab", "row", "col"), topic = "ch4_table"
      ),
      g(4, "bayes", "Several causes A_i: total P(D), or P(A_i | D) (Bayes)",
        fields = c("priors", "conds"), opt = "names", topic = "ch4_bayes"
      ),
      g(4, "bayes", "Diagnostic test: P(ill | positive), predictive values",
        fields = c("prevalence", "sensitivity", "specificity"),
        topic = "ch4_diagnostic"
      ),
      g(4, "bayes", "P(D) is known and one P(D | A_k) is missing",
        fields = c("known_priors", "known_conds", "missing_prior", "total_p"),
        topic = "ch4_bayes"
      ),
      g(4, "bayes",
        "Several sources, n trials from ONE of them: P(source | what was seen)",
        fields = c("priors", "rates", "n", "k_min|k_max"), opt = "names",
        topic = "ch4_bayes_binom",
        labels = c(n = "Number of trials n (all from the same source)")
      ),
      g(4, "reliability",
        "Independent components: P(the system works) in series, parallel, k of n",
        fields = c("p", "k"), topic = "ch4_reliability",
        labels = c(k = "k, for \"exactly / at least / at most k work\" (optional)")
      ),
      g(4, "reliability",
        "The fewest trials (or components) to reach a target probability",
        fields = c("p", "target", "k"), topic = "ch4_reliability",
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
        opt = incl, rules = incl, topic = "ch5_disc_table"
      ),
      disc("X given by a table with an unknown constant k (find k first)",
        ask = "find_k", fields = c("x", "const", "coef"),
        topic = "ch5_disc_find_k",
        labels = c(coef = "Coefficient of k in each P(X = x), as c(...)")
      ),
      disc("Approximate a binomial probability (n large)",
        ask = "approx", set = list(model = "binomial"),
        fields = c("n", "p", bounds), opt = incl, rules = incl,
        topic = "ch5_disc_approx"
      ),
      disc("Approximate a Poisson probability (lambda large)",
        ask = "approx", set = list(model = "poisson"),
        fields = c("lambda", bounds), opt = incl, rules = incl,
        topic = "ch5_disc_approx"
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
        opt = c("c1", "d1", "c2", "d2", "breaks"), topic = "ch5_cont_2k"
      ),
      cont("find_c", "the c with P(a <= X <= c) equal to a given probability",
        c(fx, "a", "target_prob")
      ),
      cont("cdf", "F(x) from f(x)", c("pdf", "lower", "upper")),
      cont("pdf", "f(x) from F(x)", c("cdf", "lower", "upper"), opt = character()),
      cont("support", "an unknown end k of the support", c("pdf|cdf", "lower")),
      g(5, "unif_exp", "Continuous uniform U(a, b): any value in [a, b] equally likely",
        ask = "uniform", fields = c("a", "b", "lo|hi", "q"),
        topic = "ch5_cont_unif_exp",
        labels = c(a = "Smallest value a", b = "Largest value b")
      ),
      g(5, "unif_exp", "Exponential: waiting time until an event (rate or mean)",
        ask = "exponential", fields = c("rate|mean", "lo|hi", "q"),
        topic = "ch5_cont_unif_exp"
      ),
      g(5, "normal", "Normal: P(a <= X <= b)",
        fields = c("mu", "sigma|sigma_sq", bounds), topic = "ch5_normal_prob"
      ),
      g(5, "normal", "Normal: the value x with a given probability (quantile)",
        fields = c("mu", "sigma|sigma_sq", "p"), topic = "ch5_normal_prob"
      ),
      g(5, "normal", "Normal: find sigma from the probability of an interval around mu",
        fields = c("mu", bounds, "central_prob"), topic = "ch5_normal_params"
      ),
      g(5, "normal", "Normal: find mu and sigma from two known probabilities",
        fields = c("x1", "p1", "x2", "p2"), topic = "ch5_normal_params"
      ),
      g(5, "normal",
        "Normal: cut-offs leaving out the bottom / top share (admitted band)",
        ask = "cutoff", fields = c("mu", "sigma|sigma_sq", "bottom|top"),
        opt = c("value", "N"), topic = "ch5_normal_cutoff"
      ),
      g(5, "linear", "Y = aX + b: mean and variance (and a probability if X is Normal)",
        fields = c("a", "b", "mean_x", "var_x", "normal_a|normal_b"),
        topic = "ch5_linear_rv",
        labels = c(a = "a in Y = aX + b", b = "b in Y = aX + b")
      ),
      g(5, "linear", "A combination c1 X1 + c2 X2 + ... (+ b) of independent variables",
        fields = c("coef", "means", "vars", "b", "normal_a|normal_b"),
        topic = "ch5_linear_rv",
        labels = c(
          coef = "Coefficients c_i, as c(...)",
          b = "Constant b added (blank: 0)"
        )
      ),
      g(5, "clt", "SUM of n independent variables (Central Limit Theorem)",
        set = list(mode = "sum"), fields = c("mu", "sigma|sigma_sq", "n", bounds),
        topic = "ch5_clt"
      ),
      g(5, "clt", "MEAN of n independent variables (Central Limit Theorem)",
        set = list(mode = "mean"), fields = c("mu", "sigma|sigma_sq", "n", bounds),
        topic = "ch5_clt"
      ),
      # Chapter 6
      g(6, "estimate", "Point estimates from a sample (mean, quasi-variance, proportion)",
        fields = "x", opt = c("ni", "prop_cond"), topic = "ch6_estimators"
      ),
      g(6, "estimate", "Compare estimators T = w1 X1 + ... (unbiased? more efficient?)",
        ask = "compare", fields = c("T1", "T2", "T3"), topic = "ch6_estimators"
      ),
      g(6, "sampling", "Probability that the sample mean xbar is between two values",
        ask = "mean", fields = c("mu", "n", "sigma|sigma_sq|s|s_sq", bounds),
        opt = c("N", "s_biased"), topic = "ch6_sampling"
      ),
      g(6, "sampling", "Probability that the sample variance S^2 is between two values",
        ask = "variance", fields = c("sigma_sq|sigma", "n", "s2_low", "s2_high"),
        opt = "s_biased", topic = "ch6_sampling"
      ),
      g(6, "sampling", "Probability that the sample proportion p_hat is between two values",
        ask = "proportion", fields = c("p", "n", bounds), topic = "ch6_sampling",
        labels = c(
          p = "Population proportion p",
          a = "Left end a of the interval for p_hat",
          b = "Right end b of the interval for p_hat"
        )
      ),
      g(6, "sample_size", "Sample size to estimate a MEAN with a given error E",
        ask = "mean", fields = c("E", "sigma|sigma_sq", "conf|alpha"),
        opt = c("N", "current_n"), topic = "ch6_sample_size"
      ),
      g(6, "sample_size", "Sample size to estimate a PROPORTION with a given error E",
        ask = "proportion", fields = c("E", "p", "conf|alpha"),
        opt = c("N", "current_n"), topic = "ch6_sample_size"
      )
    ),
    inference(FALSE),
    inference(TRUE),
    list(
      power("mean", "a mean (sigma known)", "sigma"),
      power("proportion", "a proportion (Normal approximation)", character()),
      power("binom", "exact binomial, reject H0 when X >= k (or <= k)", "k_crit"),
      g(6, "chisq", "Chi-square: are two variables independent? (contingency table)",
        ask = "independence", fields = c("tab", "alpha|conf"),
        topic = "ch6_chisq_indep"
      ),
      g(6, "chisq", "Chi-square: do the data fit a distribution? (goodness of fit)",
        ask = "gof", fields = c("observed", "probs|expected|dist", "alpha|conf"),
        opt = c("values", "breaks", "params", "m", "binomial_size", "merge_rule"),
        topic = "ch6_chisq_gof"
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
.pipsa_wiz_three_events <- function(d, ask, f) {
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
        "  \"cond_prob\" (P(c1..d1 | c2..d2)) or \"ratio\" (f(d1) = cond_val * f(c1))",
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
.pipsa_wiz_unif_exp <- function(d, ask, f) {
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
    if (is.numeric(d[["N"]]) && is.finite(d[["N"]])) {
      why <- c(why, "Finite population N: SE times sqrt((N - n) / (N - 1))")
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
            # Both samples constant: 0 / 0 = NaN, but the variances ARE equal
            # (0), as in .pipsa_two_means_se()
            eq <- is.nan(f_ratio) || (f_ratio >= lo && f_ratio <= hi)
            why <- c(why, if (is.nan(f_ratio)) {
              "Preliminary F test: s1^2 = s2^2 = 0 -> equal variances"
            } else {
              paste0(
                "Preliminary F test: F = s1^2 / s2^2 = ",
                .pipsa_wiz_num(f_ratio), if (eq) " in " else " outside ",
                "[", .pipsa_wiz_num(lo), ", ", .pipsa_wiz_num(hi), "] -> ",
                if (eq) "equal" else "different", " variances",
                " (the function runs this test itself when equal_var is not",
                " given)"
              )
            })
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
  # What each distribution needs to build its classes
  dist <- d[["dist"]]
  cls <- if (is.character(dist) && !has("probs", "expected")) {
    switch(tolower(dist),
      poisson = ,
      binomial = "values",
      normal = ,
      exponential = "breaks",
      NULL
    )
  }
  .pipsa_wiz_rec(
    "Chi-square goodness of fit (chapter 6)",
    fn = fn,
    call = .pipsa_wiz_mk(fn, .pipsa_wiz_id(fn), d, f, req = c("observed", cls)),
    why = why,
    also = "Classes with e_i < 5 are merged (merge_rule)",
    need = .pipsa_wiz_missing(d, c("observed", "probs|expected|dist", cls))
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
  req <- c(
    "null_value", "alt_value", "n", if (ask == "mean") "sigma",
    if (ask == "binom") "alt"
  )
  why <- c(
    "Type I error alpha = P(reject H0 | H0 true); type II error",
    "beta = P(keep H0 | the true value is alt_value); power = 1 - beta",
    switch(ask,
      mean = "Critical value with Xbar ~ N(mu0, sigma / sqrt(n)), beta with N(mu1, sigma / sqrt(n))",
      proportion = "Critical value with p_hat ~ N(p0, sqrt(p0 q0 / n)), beta with N(p1, sqrt(p1 q1 / n))",
      binom = c(
        "Exact: X ~ B(n, p); alpha and beta are binomial sums over the rejection region",
        "The region is one tail: alt = \">\" (X >= k_crit) or \"<\" (X <= k_crit)",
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
    three_events = .pipsa_wiz_three_events(d, ask, f),
    bayes = .pipsa_wiz_bayes(d, ask, f),
    urn = .pipsa_wiz_urn(d, ask, f),
    reliability = .pipsa_wiz_reliability(d, ask, f),
    table = .pipsa_wiz_table(d, ask, f),
    discrete = .pipsa_wiz_discrete(d, ask, f),
    continuous = .pipsa_wiz_continuous(d, ask, f),
    unif_exp = .pipsa_wiz_unif_exp(d, ask, f),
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
#' @param preview Function of an option's index, run for `?N` (e.g. its exam
#'   briefing), or `NULL`.
#' @param words If `TRUE`, an answer with letters that is no option is
#'   returned as text (words from the statement, to search).
#' @return The index picked, 0 for "I don't know", or the words typed.
#' @noRd
.pipsa_wiz_choose <- function(question, options, dont_know = NULL,
                              preview = NULL, words = FALSE) {
  cat("\n", question, "\n", sep = "")
  if (!is.null(dont_know)) cat(sprintf("  %2d: %s\n", 0L, dont_know))
  cat(sprintf("  %2d: %s\n", seq_along(options), options), sep = "")
  if (words) {
    cat("  (Or type words from the statement to search, e.g. contraste media)\n")
  }
  if (!is.null(preview)) cat("  (?N: the exam guide of option N, e.g. ?2)\n")
  keys <- names(options)
  repeat {
    ans <- trimws(.pipsa_wiz_read("> "))
    if (!is.null(preview) && grepl("^\\?\\s*[0-9]+$", ans)) {
      i <- as.integer(sub("^\\?\\s*", "", ans))
      if (i >= 1 && i <= length(options)) {
        preview(i)
        next
      }
    }
    if (!is.null(dont_know) && ans %in% c("", "0")) return(0L)
    i <- suppressWarnings(as.integer(ans))
    if (!is.na(i) && i >= 1 && i <= length(options)) return(i)
    if (!is.null(keys) && nzchar(ans)) {
      hit <- pmatch(ans, keys)
      if (!is.na(hit)) return(hit)
    }
    if (words && grepl("[[:alpha:]]", ans)) return(ans)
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
#' `?` shows exam examples of the value asked, `??` the exam briefing of the
#' exercise (`topic`).
#'
#' @param name The name of an unnamed value, or `NULL` if names are required.
#' @param topic Id of the exercise's briefing in `.pipsa_wiz_topics`, or `NULL`.
#' @return `list(d = values, ex = expressions)`, both empty for a blank line.
#' @noRd
.pipsa_wiz_value <- function(prompt, name, env, topic = NULL) {
  repeat {
    line <- trimws(.pipsa_wiz_read(prompt))
    if (!nzchar(line)) return(list(d = list(), ex = list()))
    if (line == "??" || (line == "?" && is.null(name))) {
      if (!is.null(topic)) .pipsa_wiz_briefing(topic)
      next
    }
    if (line == "?") {
      .pipsa_wiz_value_help(name)
      next
    }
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

#' The goals that match words from the statement, best first
#'
#' A goal scores what its exam topic scores (.pipsa_wiz_search) plus 2 for
#' each word (3 letters or more) in its own label, which tells apart the goals
#' of one topic ("contraste varianza": the test about the variance). The
#' labels are in English, so common Spanish words count as their translation.
#' With `data` (the names given), how well the goal fits them counts too
#' (3 times .pipsa_wiz_score), so "media" with xbar, n, s means inference.
#'
#' @return The matching goals, with their scores in attribute "score".
#' @noRd
.pipsa_wiz_find <- function(words, goals = .pipsa_wiz_goals,
                            data = character()) {
  topic <- .pipsa_wiz_search(words)
  q <- chartr("\u00e1\u00e9\u00ed\u00f3\u00fa\u00f1\u00fc", "aeiounu", tolower(words))
  tokens <- strsplit(q, "[^[:alnum:]_]+")[[1]]
  tokens <- tokens[nchar(tokens) >= 3]
  es <- c(
    media = "mean", medias = "means", varianza = "variance",
    varianzas = "variances", proporcion = "proportion",
    proporciones = "proportions", diferencia = "difference",
    cociente = "ratio", contraste = "test", intervalo = "interval",
    emparejados = "paired", apareados = "paired", tamano = "size",
    muestra = "sample", suma = "sum", potencia = "power",
    independientes = "independent", sucesos = "events", urna = "urn"
  )
  tokens <- unique(c(tokens, es[tokens[tokens %in% names(es)]]))
  score <- vapply(goals, function(g) {
    sc <- if (is.null(g$topic) || is.na(topic[g$topic])) 0 else topic[[g$topic]]
    if (sc == 0) return(0)
    lab <- tolower(g$label)
    sc <- sc + 2 * sum(vapply(tokens, grepl, logical(1), x = lab, fixed = TRUE))
    if (length(data)) sc <- sc + 3 * .pipsa_wiz_score(g, data)
    sc
  }, numeric(1))
  keep <- order(-score)[seq_len(sum(score > 0))]
  structure(goals[keep], score = score[keep])
}

#' Print the goal picked and the start of its exam briefing (when to use it
#' and the traps)
#' @noRd
.pipsa_wiz_show_goal <- function(goal) {
  cat("\n", goal$label, "\n", sep = "")
  e <- .pipsa_wiz_topics[[goal$topic]]
  if (is.null(e)) return(invisible())
  cat("  Use it when: ", e$use_when, "\n", sep = "")
  cat("  Not this if: ", e$not_when, "\n", sep = "")
}

#' The step-by-step wizard: start from what the student knows
#'
#' @param exercise Type already known, words from the statement to search, or
#'   `NULL`.
#' @param ask Already known `ask`, or `NULL`.
#' @param env Where the typed values are evaluated.
#' @return Invisibly, as pipsa_wizard().
#' @noRd
.pipsa_wiz_interactive <- function(exercise = NULL, ask = NULL,
                                   env = parent.frame()) {
  cat(
    "\n[Wizard] Answer what you know: 0 or a blank line = \"I don't know\" / skip.",
    "\n         Type values as in R: 5, 1/3, c(2, 4), datos, my_f, \"poisson\"...",
    "\n         ? at a value: exam examples of it; ??: the exam guide.\n",
    sep = ""
  )
  # ---- 1. Chapter (or the type, if already given) ----
  goals <- .pipsa_wiz_goals
  words <- NULL
  if (!is.null(exercise) && is.na(pmatch(exercise, names(.pipsa_wiz_types)))) {
    # Not a type: words from the statement
    words <- exercise
    exercise <- NULL
    chs <- 4:6
  } else if (!is.null(exercise)) {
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
      dont_know = "Not sure", words = TRUE
    )
    if (is.character(i)) {
      words <- i
      i <- 0
    }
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
  value <- function(nm) {
    .pipsa_wiz_value(paste0(label(nm), ": "), nm, env, goal$topic)
  }
  guide <- function(gl) function(i) .pipsa_wiz_briefing(gl[[i]]$topic)
  label <- function(nm) {
    if (nm %in% names(goal$labels)) {
      return(paste0(goal$labels[[nm]], " [", nm, "]"))
    }
    .pipsa_wiz_label(nm, goal$ch)
  }

  # ---- 2. What does it ask? (words to search, or start from the data) ----
  goal <- NULL
  ticked <- character()
  i <- if (length(goals) == 1) 1L
  while (is.null(i)) {
    if (!is.null(words)) {
      found <- .pipsa_wiz_find(words, goals)
      if (!length(found)) {
        cat("\nNothing matches \"", words, "\": try other words, or pick from the list.\n", sep = "")
      } else {
        top <- utils::head(found, 5)
        j <- .pipsa_wiz_choose(
          paste0("These match \"", words, "\" (best first). Which one is it?"),
          vapply(top, `[[`, "", "label"),
          dont_know = "None of these: show the list",
          preview = guide(top), words = TRUE
        )
        if (is.character(j)) {
          words <- j
          next
        }
        if (j > 0) {
          goal <- top[[j]]
          i <- -1L
          break
        }
      }
      words <- NULL
    }
    i <- .pipsa_wiz_choose(
      "What does the statement ask?",
      vapply(goals, `[[`, "", "label"),
      dont_know = "I don't know: start from the data it gives",
      preview = guide(goals), words = TRUE
    )
    if (is.character(i)) {
      words <- i
      i <- NULL
    }
  }
  if (i != 0) {
    if (i > 0) goal <- goals[[i]]
    .pipsa_wiz_show_goal(goal)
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
        dont_know = "None of these: show all",
        preview = guide(goals[top])
      )
      if (i > 0) goal <- goals[[top[i]]]
    }
    if (is.null(goal)) {
      goal <- goals[[.pipsa_wiz_choose(
        "Then pick what is closest to the question:",
        vapply(goals, `[[`, "", "label"),
        preview = guide(goals)
      )]]
    }
    .pipsa_wiz_show_goal(goal)
    for (nm in ticked) {
      put(value(nm))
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
    put(value(nm))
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
    for (nm in alts[picked]) put(value(nm))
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
    v <- .pipsa_wiz_value("> ", NULL, env, goal$topic)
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
#' **Exam guide.** Once you pick what the statement asks, it tells you when
#' to use that exercise and its traps. Type `?` at a value prompt for exam
#' examples of that value, `??` for the whole briefing (examples and the
#' procedure by hand) and `?N` in a list to see option N's briefing first.
#' [pipsa_exam_examples()] looks the same guide up.
#'
#' **Words from the statement.** Instead of a number, type words from the
#' statement (English or Spanish: `contraste varianza`, `seguro siniestros`)
#' and pick from what matches, or start with `pipsa_wizard("contraste
#' media")`. In one line, `pipsa_wizard("contraste varianza", x = datos,
#' null_value = 4)` uses the words only if they point to one exercise type
#' (the data counts too) and prints how it read them.
#'
#' **In one line.** Give the type and the data. Outside an interactive
#' session, `pipsa_wizard()` with no arguments lists the exercise types and
#' the data each one takes:
#' - Chapter 4: `"counting"`, `"hypergeometric"`, `"events"`, `"three_events"`,
#'   `"bayes"`, `"urn"`, `"reliability"`, `"table"`.
#' - Chapter 5: `"discrete"`, `"continuous"`, `"unif_exp"`, `"normal"`,
#'   `"linear"`, `"clt"`.
#' - Chapter 6: `"estimate"`, `"sampling"`, `"sample_size"`, `"ci"`, `"ht"`,
#'   `"power"`, `"chisq"`.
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
#' @param exercise Kind of exercise (prefixes work, e.g. `"hyper"`), words
#'   from the statement to search, or nothing to list them all.
#' @param ... The data of the statement, every one with its name.
#' @param ask What is asked, when the data alone can't decide: the parameter
#'   for `"ci"` / `"ht"` (`"mean"`, `"variance"`, `"proportion"`,
#'   `"poisson"`, `"diff_means"`, `"ratio_var"`, `"diff_prop"`), `"prob"` or
#'   `"approx"` for `"discrete"`, `"prob"`, `"quantile"`, ... for
#'   `"continuous"`, `"mean"`, `"variance"` or `"proportion"` for
#'   `"sampling"`, `"mean"`, `"proportion"` or `"binom"` for `"power"`, ...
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
#' pipsa_wizard("power", null_value = 0.2, alt_value = 0.5, n = 10, k_crit = 5, alt = ">", ask = "binom")
#' pipsa_wizard("contraste varianza", x = datos, null_value = 0.1)
#' @export
pipsa_wizard <- function(exercise = NULL, ..., ask = NULL) {
  # ---- [1. GUARDS & INPUTS] ----
  types <- .pipsa_wiz_types
  if (...length() == 0 && interactive()) {
    # No data: ask step by step, starting from what the student knows
    return(.pipsa_wiz_interactive(exercise, ask, parent.frame()))
  }
  set <- list()
  if (!is.null(exercise) && is.na(pmatch(exercise, names(types)))) {
    # Not a type: words from the statement. Use them only if they point to
    # one type; otherwise list what they match, never pick silently.
    found <- .pipsa_wiz_find(exercise, data = ...names())
    if (!length(found)) {
      stop(
        "\"", exercise, "\" is no exercise type and matches no exam topic. ",
        "pipsa_wizard() lists the types; pipsa_exam_examples() the topics.",
        call. = FALSE
      )
    }
    sc <- attr(found, "score")
    best <- found[sc == max(sc)]
    tys <- unique(vapply(best, `[[`, "", "type"))
    if (...length() == 0 || length(tys) > 1) {
      top <- utils::head(found, 5)
      cat("\n[Wizard] \"", exercise, "\" matches (best first):\n", sep = "")
      cat(sprintf(
        "  %-12s %s\n", paste0("\"", vapply(top, `[[`, "", "type"), "\""),
        vapply(top, `[[`, "", "label")
      ), sep = "")
      if (...length() == 0) {
        cat("\nGive the type and the data, e.g. pipsa_wizard(\"",
          top[[1]]$type, "\", ...)\n\n", sep = ""
        )
        return(invisible(vapply(top, `[[`, "", "type")))
      }
      stop(
        "\"", exercise, "\" fits more than one type (", paste(tys, collapse = ", "),
        "): give the type as the first argument", call. = FALSE
      )
    }
    read <- paste0("\"", tys, "\" (", types[[tys]]$desc, ")")
    if (length(best) == 1 && (!is.null(best[[1]]$ask) || length(best[[1]]$set))) {
      if (is.null(ask)) ask <- best[[1]]$ask
      set <- best[[1]]$set
      read <- best[[1]]$label
    }
    cat("\n[Wizard] \"", exercise, "\" read as: ", read, sep = "")
    exercise <- tys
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
  for (nm in setdiff(names(set), names(d))) {
    d[[nm]] <- set[[nm]]
    ex[[nm]] <- set[[nm]]
  }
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

### EXAM GUIDE (moved here from the exam wizard of PR #28)
# What a student needs besides the function: when to use each exercise, the
# traps (NOT THIS ONE IF), exam examples, the procedure by hand and Spanish
# keywords; plus exam examples of each value. pipsa_wizard() shows them as you
# go (each goal has a topic; "?" at a value prompt, "??" for the whole guide)
# and pipsa_exam_examples() looks them up. The guide only informs: the
# decisions stay in the deciders above.

#' Exam examples of each value: how a statement phrases it
#' @noRd
.pipsa_wiz_examples <- list(
  # --- Chapter 4 ---
  pA = list(
    label = "P(A) \u2014 probability of event A",
    examples = c(
      "\"60% of students study English (A)\" -> pA = 0.60",
      "\"La probabilidad de aprobar el primer examen es 0.65\" -> pA = 0.65",
      "Leave blank (Enter) if P(A) is unknown"
    )
  ),
  pB = list(
    label = "P(B) \u2014 probability of event B",
    examples = c(
      "\"50% study French (B)\" -> pB = 0.50",
      "\"P(B) = 1/3\" -> pB = 1/3",
      "Leave blank if P(B) is not given directly"
    )
  ),
  pAB = list(
    label = "P(A and B) \u2014 intersection",
    examples = c(
      "\"30% do both A and B\" -> pAB = 0.30",
      "\"P(A n B) = 0.3\" -> pAB = 0.3"
    )
  ),
  p_union = list(
    label = "P(A or B) \u2014 union (at least one of A, B)",
    examples = c(
      "\"80% study at least one of the two\" -> p_union = 0.80",
      "\"P(A U B) = 0.8\" -> p_union = 0.8"
    )
  ),
  pA_given_B = list(
    label = "P(A | B) \u2014 conditional probability of A given B",
    examples = c(
      "\"70% of those who study French also study English\" -> pA_given_B = 0.70",
      "\"Sabiendo que ocurre B, la probabilidad de A es 0.7\" -> pA_given_B = 0.7"
    )
  ),
  pB_given_A = list(
    label = "P(B | A) \u2014 conditional probability of B given A",
    examples = c(
      "\"Si aprueba el 1er examen, la prob. de aprobar el 2o es 0.85\" -> pB_given_A = 0.85",
      "\"Among A, 40% also have B\" -> pB_given_A = 0.40"
    )
  ),
  pB_given_notA = list(
    label = "P(B | not A) \u2014 conditional probability of B given NOT A",
    examples = c(
      "\"Si suspende el 1er examen, la prob. de aprobar el 2o es 0.40\" -> pB_given_notA = 0.40",
      "\"For those without A, 20% have B\" -> pB_given_notA = 0.20"
    )
  ),
  p_only_A = list(
    label = "P(A - B) = P(A and not B) \u2014 only A",
    examples = c(
      "\"P(A - B) = 0.2\" -> p_only_A = 0.2",
      "\"25% study English but not French\" -> p_only_A = 0.25"
    )
  ),
  p_only_B = list(
    label = "P(B - A) = P(B and not A) \u2014 only B",
    examples = c(
      "\"15% study only French\" -> p_only_B = 0.15"
    )
  ),
  indep = list(
    label = "Are the events independent? (TRUE / FALSE)",
    examples = c(
      "\"A y B son sucesos independientes\" -> TRUE",
      "\"Two parts manufactured independently\" -> TRUE",
      "If not stated -> FALSE"
    )
  ),
  incomp = list(
    label = "Are the events incompatible / disjoint? (TRUE / FALSE)",
    examples = c(
      "\"Sucesos incompatibles / mutuamente excluyentes\" -> TRUE",
      "If not stated -> FALSE"
    )
  ),
  pC = list(
    label = "P(C) (or count of C if using counts)",
    examples = c("\"75 practican tenis\" -> 75", "\"20% have C\" -> 0.20")
  ),
  pAC = list(
    label = "P(A and C) (or count of A and C)",
    examples = c("\"36 practican futbol y tenis\" -> 36")
  ),
  pBC = list(
    label = "P(B and C) (or count of B and C)",
    examples = c("\"48 practican tenis y baloncesto\" -> 48")
  ),
  pABC = list(
    label = "P(A and B and C) (or count of all three)",
    examples = c("\"15 practican los tres deportes\" -> 15")
  ),
  total = list(
    label = "Total count (leave blank if inputs are already probabilities)",
    examples = c("\"De 120 jovenes encuestados...\" -> total = 120")
  ),
  priors = list(
    label = "Prior probabilities P(A_1), P(A_2), ... as c(...)",
    examples = c(
      "\"Machine A produces 30%, B 50%, C 20%\" -> c(0.30, 0.50, 0.20)",
      "\"40% todo riesgo, 60% a terceros\" -> c(0.40, 0.60)",
      "\"3 urns chosen at random\" -> c(1/3, 1/3, 1/3)"
    )
  ),
  conds = list(
    label = "Conditional probabilities P(Event | A_i) as c(...)",
    examples = c(
      "\"Defect rates are 1%, 2%, 4%\" -> c(0.01, 0.02, 0.04)",
      "\"3 machines: 0.003%, 0.002%, 0.006%\" -> c(0.00003, 0.00002, 0.00006)",
      "\"Urn A has 6/10 red, Urn B has 3/10 red\" -> c(6/10, 3/10)"
    )
  ),
  rates = list(
    label = "Per-trial failure/success rate p_i for each source as c(...)",
    examples = c(
      "\"2% monthly claim (comprehensive) vs 1% (third-party)\" -> c(0.02, 0.01)",
      "\"GPS daily failure: 0.001 on boat, 0.0002 on land\" -> c(0.001, 0.0002)"
    )
  ),
  names = list(
    label = "Source names as c(\"A\", \"B\", ...) (optional)",
    examples = c("c(\"Server1\", \"Server2\", \"Server3\")", "c(\"TodoRiesgo\", \"Terceros\")")
  ),
  known_priors = list(
    label = "Known priors P(A_j) whose P(D | A_j) are known, as c(...)",
    examples = c("\"Supplier 1 (1/6) and Supplier 2 (1/2) have known rates\" -> c(1/6, 1/2)")
  ),
  known_conds = list(
    label = "Known conditional rates P(D | A_j) as c(...)",
    examples = c("\"18% and 8% defective\" -> c(0.18, 0.08)")
  ),
  missing_prior = list(
    label = "Prior P(A_k) of the source with unknown conditional rate",
    examples = c("\"Remaining 1/3 comes from Supplier 3\" -> 1/3")
  ),
  total_p = list(
    label = "Overall total probability P(D)",
    examples = c("\"Overall 10% of items are defective\" -> 0.10")
  ),
  prevalence = list(
    label = "Prevalence P(Disease / Condition)",
    examples = c(
      "\"2% of the population has the disease\" -> 0.02",
      "\"1 in 1000 people are infected\" -> 1/1000"
    )
  ),
  sensitivity = list(
    label = "Sensitivity P(Positive | Sick)",
    examples = c(
      "\"Test detects 95% of sick people\" -> 0.95",
      "\"False negative rate is 5%\" -> sensitivity = 1 - 0.05 = 0.95"
    )
  ),
  specificity = list(
    label = "Specificity P(Negative | Healthy)",
    examples = c(
      "\"Test is negative in 90% of healthy people\" -> 0.90",
      "\"False positive rate is 4%\" -> specificity = 1 - 0.04 = 0.96"
    )
  ),
  n = list(
    label = "Number of items / trials / sample size n",
    examples = c(
      "\"5 components inspected\" -> n = 5",
      "\"25 observations / sample of 25\" -> n = 25",
      "\"6 months history\" -> n = 6",
      "\"100 tosses / 30 devices\" -> n = 100 or n = 30"
    )
  ),
  k = list(
    label = "Chosen count / target successes k",
    examples = c(
      "\"Exactly 2 defective\" -> k = 2",
      "\"At least 2 working\" -> k = 2",
      "\"Choose 4 out of 20\" -> k = 4"
    )
  ),
  k_min = list(
    label = "Minimum successes in evidence (k_min)",
    examples = c(
      "\"At least one claim in 6 months\" -> k_min = 1 (and k_max = 6)",
      "\"None defective\" -> k_min = 0 (and k_max = 0)",
      "\"Exactly 2 defective\" -> k_min = 2 (and k_max = 2)"
    )
  ),
  k_max = list(
    label = "Maximum successes in evidence (k_max)",
    examples = c(
      "\"At least one in n trials\" -> k_max = n",
      "\"At most 1\" -> k_max = 1",
      "\"Exactly 2\" -> k_max = 2"
    )
  ),
  N = list(
    label = "Total population size N",
    examples = c(
      "\"18 electronic components in warehouse\" -> N = 18",
      "\"Spanish deck of 40 cards / standard 52 cards\" -> N = 40 or 52",
      "\"Finite population of 500 students (CI / sample size)\" -> N = 500"
    )
  ),
  K = list(
    label = "Number of successes / defectives in the population K",
    examples = c(
      "\"Of which 5 are defective\" -> K = 5",
      "\"4 aces in a 40-card deck\" -> K = 4"
    )
  ),
  order = list(
    label = "Does order matter? (TRUE = variations/perms, FALSE = combinations)",
    examples = c(
      "\"PIN codes, passwords, podiums, As-Rey-Caballo in that order\" -> TRUE",
      "\"Committees, lottery numbers, hands of cards, groups\" -> FALSE"
    )
  ),
  repetition = list(
    label = "Is repetition allowed? (TRUE / FALSE)",
    examples = c(
      "\"Digits can be repeated (PIN 0000-9999)\" -> TRUE",
      "\"All digits different / without replacement\" -> FALSE"
    )
  ),
  reps = list(
    label = "Group sizes for anagrams / permutations with repetition as c(...) (optional)",
    examples = c(
      "\"Anagrams of BANANA (n=6: 3 A, 2 N, 1 B)\" -> reps = c(3, 2, 1)"
    )
  ),
  fav = list(
    label = "Number of favourable balls in the urn",
    examples = c("\"7 white and 5 black balls (asking about white)\" -> fav = 7")
  ),
  other = list(
    label = "Number of other balls in the urn",
    examples = c("\"7 white and 5 black balls\" -> other = 5")
  ),
  replace = list(
    label = "With replacement? (TRUE / FALSE)",
    examples = c(
      "\"Sin reemplazamiento / sin devolucion\" -> FALSE",
      "\"Con reemplazamiento / devolviendo la bola\" -> TRUE"
    )
  ),
  a_fav = list(
    label = "Favourable balls in Urn A (source urn)",
    examples = c("\"Urn A has 5 white and 10 red (asking about white)\" -> a_fav = 5")
  ),
  a_other = list(
    label = "Other balls in Urn A",
    examples = c("\"Urn A has 5 white and 10 red\" -> a_other = 10")
  ),
  b_fav = list(
    label = "Favourable balls in Urn B (destination urn)",
    examples = c("\"Urn B has 6 white and 8 red\" -> b_fav = 6")
  ),
  b_other = list(
    label = "Other balls in Urn B",
    examples = c("\"Urn B has 6 white and 8 red\" -> b_other = 8")
  ),
  p = list(
    label = "Probability p (scalar or vector c(...))",
    examples = c(
      "Binomial/Geometric: \"4% defective\" -> p = 0.04",
      "System reliability: \"3 components with 0.9, 0.85, 0.8\" -> p = c(0.9, 0.85, 0.8)",
      "Discrete table: \"P(X=x) = 0.1, 0.2, 0.3, 0.25, 0.15\" -> p = c(0.1, 0.2, 0.3, 0.25, 0.15)",
      "Sample size proportion: \"previous estimate 30%\" -> p = 0.30 (leave blank for worst-case 0.5)"
    )
  ),
  target = list(
    label = "Target minimum probability (0 to 1)",
    examples = c(
      "\"Probabilidad de al menos 0.95\" -> target = 0.95",
      "\"Mas favorable (> 50%)\" -> target = 0.50"
    )
  ),
  tab = list(
    label = "Contingency table as matrix(c(...), nrow = ..., byrow = TRUE)",
    examples = c(
      "\"2x2 table: row1 = 30, 20; row2 = 10, 40\" -> matrix(c(30, 20, 10, 40), nrow = 2, byrow = TRUE)"
    )
  ),
  row = list(
    label = "Row index of interest (default 1)",
    examples = c("\"First row (Men / Machine A)\" -> row = 1")
  ),
  col = list(
    label = "Column index of interest (default 1)",
    examples = c("\"Second column (Defective / Yes)\" -> col = 2")
  ),

  # --- Chapter 5 ---
  x = list(
    label = "Values of X as c(...) (or raw sample vector in Ch. 6)",
    examples = c(
      "Discrete table: \"0, 1, 2, 3, 4 orders\" -> c(0, 1, 2, 3, 4)",
      "Raw sample (Ch. 6): c(2.2, 2.66, 2.74, 3.41) or variable name datos"
    )
  ),
  const = list(
    label = "Constant terms in P(X = x_i) = const_i + coef_i * k",
    examples = c(
      "\"P(X=x) = k*(x+1)\" -> const = c(0, 0, 0, 0)",
      "\"P(X) = 0.1, 0.2, k, 2k\" -> const = c(0.1, 0.2, 0, 0)"
    )
  ),
  coef = list(
    label = "Coefficients multiplying k (or weights c_i in linear combination)",
    examples = c(
      "Find k: \"P(X=x) = k*(x+1) for x=0:3\" -> coef = c(1, 2, 3, 4)",
      "Linear combo: \"W = X - Y\" -> coef = c(1, -1); \"W = 2X + 3Y\" -> coef = c(2, 3)"
    )
  ),
  model = list(
    label = "Discrete model: \"binomial\", \"poisson\", \"geometric\", \"uniform\", \"bernoulli\", \"negbinom\"",
    examples = c(
      "\"30 devices, 8% fail each\" -> \"binomial\"",
      "\"5 incidents per hour on average\" -> \"poisson\"",
      "\"Inspect until the FIRST defective\" -> \"geometric\"",
      "\"Fair die 1..6\" -> \"uniform\"",
      "\"Trial of the 3rd success\" -> \"negbinom\""
    )
  ),
  lambda = list(
    label = "Poisson mean rate lambda (for the exact time/space period asked!)",
    examples = c(
      "\"5 per hour, asking about 1 hour\" -> lambda = 5",
      "\"5 per hour, asking about HALF an hour\" -> lambda = 5 * 0.5 = 2.5",
      "\"5 per hour, asking about 2 hours\" -> lambda = 5 * 2 = 10"
    )
  ),
  r = list(
    label = "Number of successes r (Negative Binomial)",
    examples = c("\"Third success occurs on the 10th trial\" -> r = 3")
  ),
  a = list(
    label = "Lower bound a of the interval (or multiplier a in Y = aX + b, or U(a, b) min)",
    examples = c(
      "\"P(X >= 2)\" -> a = 2 (and b = Inf)",
      "\"P(1 <= X < 4)\" -> a = 1, b = 4, include_b = FALSE",
      "\"P(X <= 3)\" -> a = -Inf, b = 3",
      "\"Uniform on [10, 30]\" -> a = 10, b = 30"
    )
  ),
  b = list(
    label = "Upper bound b of the interval (or shift b in Y = aX + b, or U(a, b) max)",
    examples = c(
      "\"P(X <= 5)\" -> b = 5 (and a = -Inf)",
      "\"P(15 <= X <= 24)\" -> a = 15, b = 24",
      "\"P(X > 14)\" -> a = 14, b = Inf"
    )
  ),
  include_a = list(
    label = "Include lower bound a? (TRUE for >=, FALSE for >)",
    examples = c(
      "\"At least 2 (X >= 2)\" -> include_a = TRUE",
      "\"More than 2 / exceeds 2 (X > 2)\" -> include_a = FALSE"
    )
  ),
  include_b = list(
    label = "Include upper bound b? (TRUE for <=, FALSE for <)",
    examples = c(
      "\"At most 3 (X <= 3)\" -> include_b = TRUE",
      "\"Fewer than 4 (X < 4)\" -> include_b = FALSE"
    )
  ),
  mean_x = list(
    label = "Mean E[X] of X",
    examples = c("\"E[X] = 3/4\" -> mean_x = 0.75")
  ),
  var_x = list(
    label = "Variance Var(X) of X (note: square SD if SD is given!)",
    examples = c("\"Var(X) = 3/80\" -> var_x = 3/80", "\"SD(X) = 4\" -> var_x = 4^2 = 16")
  ),
  means = list(
    label = "Vector of means c(mu1, mu2, ...) for independent variables",
    examples = c("\"X ~ N(50, 4^2), Y ~ N(48, 3^2)\" -> means = c(50, 48)")
  ),
  vars = list(
    label = "Vector of VARIANCES c(v1, v2, ...) (square SDs if SDs given!)",
    examples = c("\"SDs are 4 and 3\" -> vars = c(4^2, 3^2)")
  ),
  pdf = list(
    label = "Density function f(x) as an R function (e.g. function(x) 3 * x^2)",
    examples = c(
      "\"f(x) = 3x^2 on [0,1]\" -> function(x) 3 * x^2",
      "\"Piecewise: 0.2*x on [0,2], 0.4*x - 0.4 on [2,3]\" -> function(x) ifelse(x <= 2, 0.2*x, 0.4*x - 0.4)"
    )
  ),
  cdf = list(
    label = "Distribution function F(x) as an R function",
    examples = c(
      "\"F(x) = 1 - exp(-x/3)\" -> function(x) 1 - exp(-x / 3)",
      "\"F(x) = x*(2 - x) on [0, 1]\" -> function(x) x * (2 - x)"
    )
  ),
  g = list(
    label = "Unnormalized density g(x) WITHOUT unknown k (so f(x) = k * g(x))",
    examples = c(
      "\"f(x) = c * x^2 on [0, 2]\" -> function(x) x^2",
      "\"f(x) = k * (1 - x^2) on [0, 1]\" -> function(x) 1 - x^2",
      "\"f(x) = k*x on [0,2], k*(4-x) on [2,4]\" -> function(x) ifelse(x <= 2, x, 4 - x)"
    )
  ),
  g1 = list(
    label = "First basis function g1(x) multiplying k1 in f(x) = k1*g1(x) + k2*g2(x)",
    examples = c(
      "\"f(x) = k1*x^2 + k2\" -> g1 = function(x) x^2",
      "\"f(x) = a + b*x\" -> g1 = function(x) 1"
    )
  ),
  g2 = list(
    label = "Second basis function g2(x) multiplying k2",
    examples = c(
      "\"f(x) = k1*x^2 + k2\" -> g2 = function(x) 1",
      "\"f(x) = a + b*x\" -> g2 = function(x) x"
    )
  ),
  lower = list(
    label = "Lower endpoint of the support of X",
    examples = c("\"0 <= x <= 2\" -> lower = 0", "\"|x| < 1\" -> lower = -1", "\"x >= 0\" -> lower = 0")
  ),
  upper = list(
    label = "Upper endpoint of the support of X (use Inf if unbounded)",
    examples = c("\"0 <= x <= 2\" -> upper = 2", "\"x >= 0\" -> upper = Inf")
  ),
  breaks = list(
    label = "Interior split points where piecewise f(x) changes formula (or class breaks in Ch. 6)",
    examples = c(
      "Piecewise f(x) split at 2 on [0, 4] -> breaks = 2",
      "GoF intervals 0-10, 10-20, ..., 90-100 -> breaks = seq(0, 100, 10)"
    )
  ),
  cond_type = list(
    label = "Second condition for 2 constants: \"mean\", \"prob\", \"cond_prob\", or \"ratio\"",
    examples = c(
      "\"E(X) = 7/5\" -> \"mean\"",
      "\"P(0 <= X <= 0.5) = 0.25\" -> \"prob\"",
      "\"P(X^2 <= 1/9 | X^2 <= 1/4) = 0.5\" -> \"cond_prob\" (with c1=0, d1=1/3, c2=0, d2=1/2)",
      "\"f(1) = 2 * f(0)\" -> \"ratio\" (with cond_val = 2, c1 = 0, d1 = 1)"
    )
  ),
  cond_val = list(
    label = "Numeric target value of the second condition",
    examples = c("\"E(X) = 7/5\" -> 7/5", "\"f(1) = 2 * f(0)\" -> 2")
  ),
  rate = list(
    label = "Exponential rate lambda (events per unit time)",
    examples = c("\"3 arrivals per hour\" -> rate = 3", "\"Mean lifetime is 10 h\" -> rate = 1/10 (or use mean = 10)")
  ),
  mean = list(
    label = "Mean of the Exponential distribution (= 1 / rate)",
    examples = c("\"Average waiting time is 10 minutes\" -> mean = 10")
  ),
  q = list(
    label = "Cumulative probability q for quantile Q(q) (0 < q < 1)",
    examples = c(
      "\"Median\" -> q = 0.5",
      "\"Third quartile Q3\" -> q = 0.75",
      "\"Value exceeded by 15%\" -> q = 1 - 0.15 = 0.85"
    )
  ),
  mu = list(
    label = "Population mean mu",
    examples = c("\"Mean 40 hours\" -> mu = 40", "\"Media mu = 12\" -> mu = 12")
  ),
  sigma = list(
    label = "KNOWN population standard deviation sigma (NOT variance!)",
    examples = c(
      "\"Desviacion tipica poblacional conocida sigma = 8\" -> sigma = 8",
      "\"Varianza poblacional sigma^2 = 16\" -> sigma = sqrt(16) = 4 (or pass sigma_sq = 16)"
    )
  ),
  sigma_sq = list(
    label = "KNOWN population variance sigma^2",
    examples = c("\"Varianza 100\" -> sigma_sq = 100", "\"sigma^2 = 16\" -> sigma_sq = 16")
  ),
  bottom = list(
    label = "Bottom tail proportion (excluded / low category)",
    examples = c("\"10% con menor duracion\" -> bottom = 0.10", "\"25% nivel demasiado bajo\" -> bottom = 0.25")
  ),
  top = list(
    label = "Top tail proportion (excluded / superior category)",
    examples = c("\"20% con mayor duracion\" -> top = 0.20", "\"15% nivel demasiado alto\" -> top = 0.15")
  ),
  value = list(
    label = "Threshold value inside the admitted band (optional)",
    examples = c("\"Porcentaje de estandar con duracion > 42 horas\" -> value = 42")
  ),
  central_prob = list(
    label = "Central probability P(a <= X <= b) around mu (to find sigma)",
    examples = c("\"90% of pieces are between 9.8 and 10.2\" -> central_prob = 0.90")
  ),
  x1 = list(
    label = "Value x1 (Normal params) OR raw data of sample 1 (Ch. 6)",
    examples = c(
      "Normal params: \"10% score below 60\" -> x1 = 60, p1 = 0.10",
      "Ch. 6 two samples: x1 = c(12.1, 11.8, 13.0)"
    )
  ),
  p1 = list(
    label = "P(X <= x1) (Normal params) OR sample proportion 1 (Ch. 6)",
    examples = c(
      "Normal params: \"10% below 60\" -> p1 = 0.10; \"20% ABOVE 80\" -> p1 = 0.80",
      "Ch. 6: \"60% in group A\" -> p1 = 0.60"
    )
  ),
  x2 = list(
    label = "Value x2 (Normal params) OR raw data of sample 2 (Ch. 6)",
    examples = c("Normal params: \"90% below 80\" -> x2 = 80, p2 = 0.90", "Ch. 6: x2 = c(10.5, 11.2)")
  ),
  p2 = list(
    label = "P(X <= x2) (Normal params) OR sample proportion 2 (Ch. 6)",
    examples = c("Normal params: \"Top 10% above 80\" -> p2 = 0.90", "Ch. 6: \"50% in group B\" -> p2 = 0.50")
  ),
  mode = list(
    label = "CLT target: \"sum\" (total of n items) or \"mean\" (average of n items)",
    examples = c(
      "\"Total weight of 12 people in an elevator exceeds 900 kg\" -> \"sum\"",
      "\"Average duration of 36 batteries is below 39 h\" -> \"mean\""
    )
  ),

  # --- Chapter 6 ---
  xbar = list(
    label = "Sample mean xbar",
    examples = c("\"Media muestral xbar = 160\" -> xbar = 160", "\"Duracion media de 9.4 horas\" -> xbar = 9.4")
  ),
  s = list(
    label = "Sample quasi-SD s (divides by n - 1)",
    examples = c("\"Desviacion tipica muestral s = 1.2\" -> s = 1.2")
  ),
  s_sq = list(
    label = "Sample quasi-variance s^2 (divides by n - 1)",
    examples = c("\"Cuasivarianza muestral S^2 = 0.36\" -> s_sq = 0.36")
  ),
  s_biased = list(
    label = "Is the given SD/variance BIASED (divided by n instead of n - 1)?",
    examples = c(
      "\"Varianza muestral (dividida por n)\" -> s_biased = TRUE",
      "\"Cuasivarianza / desviacion tipica muestral (default in R)\" -> s_biased = FALSE"
    )
  ),
  p_hat = list(
    label = "Sample proportion p_hat (0 to 1)",
    examples = c("\"18% of the sample\" -> p_hat = 0.18", "Or give successes and n instead")
  ),
  successes = list(
    label = "Number of successes in the sample",
    examples = c("\"27 infested out of 150 fruits\" -> successes = 27 (and n = 150)", "\"110 heads in 200 tosses\" -> successes = 110")
  ),
  lambda_hat = list(
    label = "Sample mean count (Poisson lambda_hat)",
    examples = c("\"Average of 3.2 arrivals per hour over 50 hours\" -> lambda_hat = 3.2, n = 50")
  ),
  conf = list(
    label = "Confidence level (0 to 1, e.g. 0.95 for 95%)",
    examples = c("\"Nivel de confianza del 95%\" -> conf = 0.95", "\"99% confidence\" -> conf = 0.99")
  ),
  alpha = list(
    label = "Significance level alpha (= 1 - conf, e.g. 0.05)",
    examples = c("\"Nivel de significacion alpha = 0.05\" -> alpha = 0.05", "\"At 1% significance\" -> alpha = 0.01")
  ),
  E = list(
    label = "Maximum margin of error E (HALF the CI width!)",
    examples = c(
      "\"Error maximo de estimacion de 2 cm\" -> E = 2",
      "\"Este a menos de 1.2 cm de la media\" -> E = 1.2",
      "\"Intervalo de longitud / amplitud 4\" -> E = 4 / 2 = 2",
      "\"Margin of error of 3 percentage points (3%)\" -> E = 0.03"
    )
  ),
  current_n = list(
    label = "Sample size already collected (for 'how many ADDITIONAL observations?')",
    examples = c("\"Con n = 144 ya tomados, cuantas observaciones adicionales?\" -> current_n = 144")
  ),
  null_value = list(
    label = "Hypothesized value under H0 (mu0, sigma0^2, p0, lambda0)",
    examples = c(
      "\"La media es 500 ml\" -> null_value = 500",
      "\"La varianza no supera 25\" -> null_value = 25 (if sigma0 = 5, use 5^2 = 25!)",
      "\"Moneda justa / mayoria (>50%)\" -> null_value = 0.5",
      "\"Diferencia de medias = 0\" -> null_value = 0"
    )
  ),
  alt = list(
    label = "Alternative hypothesis H1: \"!=\", \"<\", or \">\"",
    examples = c(
      "\"Distinto de / diferente / sesgada\" -> \"!=\"",
      "\"Inferior a / menor que / ha disminuido\" -> \"<\"",
      "\"Superior a / mayor que / supera / mejora\" -> \">\""
    )
  ),
  alt_value = list(
    label = "True value under H1 (for power / Type II error beta)",
    examples = c("\"Power when true mean is mu1 = 105\" -> alt_value = 105", "\"True proportion p1 = 0.6\" -> alt_value = 0.6")
  ),
  paired = list(
    label = "Are the two samples PAIRED (before/after on the same subjects)?",
    examples = c(
      "\"Antes y despues en las mismas 8 personas\" -> paired = TRUE",
      "\"Dos grupos independientes A y B\" -> paired = FALSE"
    )
  ),
  equal_var = list(
    label = "Equal variances? (TRUE = pooled t, FALSE = Welch, NA = auto F-test)",
    examples = c(
      "\"Suponiendo varianzas iguales\" -> TRUE",
      "\"Varianzas distintas\" -> FALSE",
      "\"No dice nada (hacer test F automatico)\" -> leave blank"
    )
  ),
  observed = list(
    label = "Observed counts per category/interval as c(...)",
    examples = c("\"Frecuencias: 2, 30, 80, 145, 250...\" -> c(2, 30, 80, 145, 250, 245, 140, 75, 28, 5)")
  ),
  dist = list(
    label = "Distribution to test: \"uniform\", \"poisson\", \"binomial\", \"normal\", \"exponential\"",
    examples = c(
      "\"Sigue una distribucion normal?\" -> \"normal\"",
      "\"Sigue una Poisson?\" -> \"poisson\"",
      "\"Dado justo / digitos equiprobables\" -> \"uniform\""
    )
  ),
  probs = list(
    label = "Theoretical probabilities under H0 as c(...) (optional)",
    examples = c("\"Mendel 9:3:3:1\" -> c(9, 3, 3, 1) / 16", "\"20%, 30%, 50%\" -> c(0.2, 0.3, 0.5)")
  ),
  values = list(
    label = "Discrete values for Poisson/Binomial GoF as c(...)",
    examples = c("\"0, 1, 2, 3, 4+ accidents\" -> c(0, 1, 2, 3, 4)")
  ),
  params = list(
    label = "Known parameters for GoF as named vector (leave blank to estimate from data)",
    examples = c(
      "c(lambda = 1.5) (when sample xbar = 1.5 is given with a '4 or more' class \u2014 also set m = 1!)",
      "c(lambda = 2)", "c(mean = 50, sd = 10)", "c(p = 0.3)", "c(rate = 0.2)"
    )
  ),
  m = list(
    label = "Number of estimated parameters m for GoF df = k - m - 1 (optional; use m = 1 when passing sample xbar via params)",
    examples = c(
      "\"Total bugs = 150 in 100 modules -> xbar = 1.5, pass params = c(lambda = 1.5) AND m = 1\"",
      "Leave blank if params is blank (m is counted automatically) or if params are known theoretical values (m = 0)"
    )
  ),
  ev_a = list(
    label = "Conditional prob P(ev_a <= X <= ev_b | cond_a <= X <= cond_b): event lower bound ev_a (optional)",
    examples = c("\"P(X <= 2 | X >= 1)\" -> ev_a = -Inf, ev_b = 2, cond_a = 1, cond_b = Inf")
  ),
  ev_b = list(
    label = "Conditional prob: event upper bound ev_b (optional)",
    examples = c("\"P(X <= 2 | X >= 1)\" -> ev_b = 2")
  ),
  cond_a = list(
    label = "Conditional prob: condition lower bound cond_a (optional)",
    examples = c("\"P(X <= 2 | X >= 1)\" -> cond_a = 1")
  ),
  cond_b = list(
    label = "Conditional prob: condition upper bound cond_b (optional)",
    examples = c("\"P(X <= 2 | X >= 1)\" -> cond_b = Inf")
  ),
  lin_a = list(
    label = "Optional linear transform Y = lin_a * X + lin_b: multiplier lin_a",
    examples = c("\"Let Y = 2X + 1\" -> lin_a = 2, lin_b = 1")
  ),
  lin_b = list(
    label = "Optional linear transform Y = lin_a * X + lin_b: shift lin_b",
    examples = c("\"Let Y = 2X + 1\" -> lin_b = 1")
  )
)

#' The exam topics: one briefing per kind of exercise, with search keywords
#' @noRd
.pipsa_wiz_topics <- list(
  # ==================== CHAPTER 4 ====================
  ch4_events2 = list(
    ch = 4,
    title = "Two Events A & B (union, intersection, conditionals, 2-stage tree, independence)",
    keywords = c(
      "event", "events", "suceso", "sucesos", "union", "intersection", "interseccion",
      "neither", "ninguno", "only", "solo", "both", "ambos", "either", "alguno",
      "conditional", "condicionada", "given", "sabiendo", "independent", "independientes",
      "dependent", "dependientes", "incompatible", "disjoint", "mutually exclusive",
      "de morgan", "complement", "complementario", "two exams", "dos examenes",
      "aprueba", "suspende", "english", "french", "sequential", "tree", "arbol",
      "difference", "a-b", "exactly one", "exactamente uno"
    ),
    use_when = "Two events A and B with any 3 probabilities (or 2 + independent/incompatible), OR a 2-stage tree P(A), P(B|A), P(B|not A).",
    not_when = "3+ causes/machines -> ch4_bayes | 3 events A,B,C -> ch4_events3 | Contingency table of counts -> ch4_table.",
    examples = c(
      "60% study English (A), 50% French (B), 70% of French also study English. Find P(both), P(at least one), P(neither), P(only A), P(B|A), P(A|not B), independent?",
      "P(pass exam 1) = 0.65; if pass, P(pass 2) = 0.85; if fail, P(pass 2) = 0.40. Find P(pass both), P(fail both), P(pass exactly one), P(pass 2), P(pass 1 | pass 2).",
      "P(A U B) = 0.8, P(A n B) = 0.3, P(A - B) = 0.2. Find P(B - A'), P(B n A'), P(A' n B'), P(A|B), P(A|B')."
    ),
    procedure = c(
      "1. Write given probabilities (divide % by 100).",
      "2. Find P(A n B): from P(A|B)*P(B), P(B|A)*P(A), P(A)+P(B)-P(A U B), or P(A)*P(B) if independent.",
      "3. Union: P(A U B) = P(A) + P(B) - P(A n B). Neither: 1 - P(A U B).",
      "4. Only A: P(A) - P(A n B). Exactly one: P(only A) + P(only B).",
      "5. Independent iff P(A n B) = P(A)*P(B). Incompatible iff P(A n B) = 0."
    ),
    fns = c("pipsa_events_solve", "pipsa_events")
  ),

  ch4_events3 = list(
    ch = 4,
    title = "Three Events A, B, C (inclusion-exclusion, Venn diagram, counts)",
    keywords = c(
      "three events", "tres sucesos", "inclusion", "exclusion", "venn",
      "futbol", "baloncesto", "tenis", "sports", "deportes", "ningun deporte",
      "all three", "los tres", "at least two", "al menos dos", "a b c"
    ),
    use_when = "Three events A, B, C with pairwise and triple intersections (or counts out of a total N), asking for union, none, only A, etc.",
    not_when = "Only 2 events -> ch4_events2 | 3 mutually exclusive causes/machines -> ch4_bayes.",
    examples = c(
      "Out of 120 youths: 61 play football, 64 basketball, 75 tennis; 23 F&B, 36 F&T, 48 T&B; 15 all three. How many play NO sport?",
      "A, B, C independent with P(A)=0.4, P(B)=0.3, P(C)=0.2. Find P(A U B U C), P(none), P(exactly one)."
    ),
    procedure = c(
      "1. P(A U B U C) = P(A) + P(B) + P(C) - P(AB) - P(AC) - P(BC) + P(ABC).",
      "2. P(none) = 1 - P(A U B U C). Multiply by total N if counts are asked."
    ),
    fns = "pipsa_events3"
  ),

  ch4_bayes = list(
    ch = 4,
    title = "Total Probability & Bayes Theorem (machines, servers, channels, missing rate)",
    keywords = c(
      "bayes", "total probability", "probabilidad total", "machine", "maquina", "maquinas",
      "server", "servidor", "load balancer", "supplier", "proveedor", "factory", "fabrica",
      "center", "centro", "distribucion", "proceda", "came from", "comes from", "origin",
      "defective", "defectuoso", "damage", "dano", "missing rate", "porcentaje desconocido",
      "mascarillas", "capacitacion", "curso", "estante", "cajon", "drawer",
      "login", "authentication", "channels", "web", "mobile", "api", "complete system", "sistema completo"
    ),
    use_when = "A partition of causes A_1, ..., A_m with priors P(A_i) and conditional rates P(D|A_i). Asks for P(D), P(A_i|D), P(A_i|not D), most likely cause, independence of A_i and D, complete system of events, OR solves an unknown rate P(D|A_k) given overall P(D).",
    not_when = "Disease test with sensitivity/specificity -> ch4_diagnostic | Evidence is k events in n trials from the SAME source -> ch4_bayes_binomial.",
    examples = c(
      "Authentication service: Web 0.60 (fail 0.02), Mobile 0.30 (0.05), API 0.10 (0.20). Find P(F), P(W|F), P(M|F), P(A|F), most likely origin, are W and F independent?, complete system = {W, M, A}.",
      "3 distribution centers handle 40%, 35%, 25% of shipments; damage rates 1%, 2%, 4%. Find P(damaged) and P(center i | damaged).",
      "Missing rate: 3 suppliers (1/6, 1/2, 1/3); first two have 18% and 8% defective; overall defective rate is 10%. Find supplier 3's defect rate."
    ),
    procedure = c(
      "1. Total Probability: P(D) = sum( P(A_i) * P(D | A_i) ).",
      "2. Bayes: P(A_i | D) = P(A_i) * P(D | A_i) / P(D).",
      "3. Independence check: A_i and D are independent iff P(D | A_i) == P(D) (shown in $independent_of_B).",
      "4. Complete system of events: ONLY the partition of causes {A_1, ..., A_m} (pairwise disjoint, union = E), NEVER including the effect D.",
      "5. Missing conditional: P(D | A_k) = (P(D) - sum_{j!=k} P(A_j)P(D|A_j)) / P(A_k)."
    ),
    fns = c("pipsa_bayes", "pipsa_solve_missing_cond")
  ),

  ch4_bayes_binom = list(
    ch = 4,
    title = "Bayes with Binomial / Repeated Evidence (k of n trials from the SAME source)",
    keywords = c(
      "bayes binomial", "same machine", "misma maquina", "mismo centro", "same supplier",
      "6 months", "6 meses", "365 days", "365 dias", "year", "ano", "seguro", "insurance",
      "todo riesgo", "terceros", "reclamacion", "claim", "gps", "barco", "boat",
      "siberia", "urales", "lote de 4", "lot of", "at least one claim", "al menos una reclamacion",
      "dos personas", "two positives", "repeated evidence"
    ),
    use_when = "A source A_i is chosen ONCE (with prior P(A_i)), then n independent trials are observed from that SAME source (with rate p_i), and we observe between k_min and k_max successes/failures.",
    not_when = "Only 1 trial per observation -> ch4_bayes | n items drawn from DIFFERENT random sources -> first ch4_bayes to get p, then ch5_disc_model Binomial(n, p).",
    examples = c(
      "Insurance: 40% comprehensive (2%/month claim), 60% third-party (1%/month). Over 6 months: P(at least 1 claim), P(comprehensive | >=1 claim). -> n=6, k_min=1, k_max=6.",
      "3 machines (30%, 50%, 20%), defect rates (0.00003, 0.00002, 0.00006). Lot of 4 from same machine: P(>=1 defective), P(B | 0 defective), P(B | all 4 defective).",
      "GPS: 10% on boat (0.001/day), 90% on land (0.0002/day). Over 365 days: P(>=1 failure), P(boat | >=1 failure)."
    ),
    procedure = c(
      "1. For each source i, compute P(Evidence | A_i) = sum_{k=k_min}^{k_max} dbinom(k, n, rate_i).",
      "   (For 'at least 1': 1 - (1 - rate_i)^n; for 'none': (1 - rate_i)^n; for 'all': rate_i^n.)",
      "2. Apply Total Probability & Bayes with these conditional probabilities."
    ),
    fns = "pipsa_bayes_binomial"
  ),

  ch4_diagnostic = list(
    ch = 4,
    title = "Diagnostic / Clinical Test (prevalence, sensitivity, specificity)",
    keywords = c(
      "diagnostic", "diagnostico", "disease", "enfermedad", "enfermo", "sick", "healthy", "sano",
      "prevalence", "prevalencia", "sensitivity", "sensibilidad", "specificity", "especificidad",
      "positive", "positivo", "negative", "negativo", "false positive", "falso positivo",
      "false negative", "falso negativo", "symptom", "sintoma", "test", "prueba medica", "ppv", "npv"
    ),
    use_when = "Medical/diagnostic test or symptom with prevalence P(E), sensitivity P(+|E), and specificity P(-|not E) (or false positive rate = 1 - specificity).",
    not_when = "3+ diseases/sources -> ch4_bayes.",
    examples = c(
      "2% of population has disease E; 75% of sick show symptom S; 4% of healthy show symptom S (so specificity = 0.96). Find P(S), P(E|S), P(E|not S).",
      "Prevalence 10%, sensitivity 95%, specificity 90%. Find P(positive), P(sick | positive), P(healthy | negative)."
    ),
    procedure = c(
      "1. P(+) = prev * sens + (1 - prev) * (1 - spec).",
      "2. PPV = P(E | +) = prev * sens / P(+).",
      "3. NPV = P(not E | -) = (1 - prev) * spec / (1 - P(+))."
    ),
    fns = "pipsa_diagnostic_test"
  ),

  ch4_counting = list(
    ch = 4,
    title = "Counting: Variations, Permutations, Anagrams, Combinations",
    keywords = c(
      "counting", "combinatoria", "combinations", "combinaciones", "permutations", "permutaciones",
      "variations", "variaciones", "arrangements", "how many ways", "cuantas formas", "cuantos modos",
      "pin", "password", "contrasena", "clave", "matricula", "licence plate", "anagram", "anagrama",
      "committee", "comite", "groups of", "order matters", "orden importa", "repetition", "repeticion"
    ),
    use_when = "Counting how many arrangements, codes, words, committees, or groups can be formed.",
    not_when = "Asking for a PROBABILITY of k successes without replacement -> ch4_hypergeom.",
    examples = c(
      "4-digit PIN codes with repetition (n=10, k=4, order=TRUE, rep=TRUE) vs all different (rep=FALSE).",
      "How many ways to choose a committee of 4 from 10 people (order=FALSE, rep=FALSE).",
      "How many distinct words (anagrams) from BANANA (n=6, reps=c(3,2,1))."
    ),
    procedure = c(
      "1. Does order matter? YES -> Variations/Permutations; NO -> Combinations.",
      "2. Repetition allowed? Order+NoRep: V(n,k)=n!/(n-k)! | Order+Rep: n^k | NoOrder+NoRep: C(n,k) | NoOrder+Rep: C(n+k-1,k).",
      "3. Permutations with repeated items (anagrams): n! / (r1! * r2! * ...)."
    ),
    fns = c("pipsa_counting", "pipsa_perm", "pipsa_combination")
  ),

  ch4_hypergeom = list(
    ch = 4,
    title = "Hypergeometric: Draws WITHOUT Replacement (servers, urn, lot inspection, cards)",
    keywords = c(
      "hypergeometric", "hipergeometrica", "without replacement", "sin reemplazamiento",
      "sin devolucion", "urn", "urna", "lot", "lote", "batch", "inspection", "inspeccion",
      "warehouse", "almacen", "cards", "cartas", "baraja", "deck", "ases", "aces", "oros",
      "lottery", "loteria", "primitiva", "committee", "mujeres", "women", "faulty", "defectuosas",
      "data centre", "servers", "both faulty", "possible cases", "laplace"
    ),
    use_when = "Drawing n items WITHOUT replacement from a finite population of N items where K are successes/faulty, asking for possible cases C(N,n), P(X = k), P(X >= 1), P(2nd faulty | 1st faulty).",
    not_when = "WITH replacement or huge population with given p -> ch5_disc_model (Binomial) | Only 2 draws asking full tree -> ch4_urn_draws.",
    examples = c(
      "Data centre has 10 servers, 4 faulty, choose 2 without replacement: possible cases C(10,2)=45, P(both faulty)=6/45, P(>=1 faulty)=1-15/45, P(2nd|1st)=3/9.",
      "Warehouse has 18 components, 5 defective. Select 5 without replacement. Find P(X=2), P(X=0), P(X>=1), P(X=2 | X>=1).",
      "40-card Spanish deck, draw 3 without replacement: P(3 aces) -> N=40, K=4, n=3, k=3."
    ),
    procedure = c(
      "1. Possible cases: C(N, n) = choose(N, n).",
      "2. P(X = k) = C(K, k) * C(N - K, n - k) / C(N, n) = dhyper(k, K, N - K, n).",
      "3. P(X >= 1) = 1 - P(X = 0). P(2nd faulty | 1st faulty) = (K - 1) / (N - 1)."
    ),
    fns = c("pipsa_hypergeom", "pipsa_combination")
  ),

  ch4_urn_draws = list(
    ch = 4,
    title = "Urn: Two Consecutive Draws (tree) OR Ball Transfer Between Two Urns",
    keywords = c(
      "two draws", "dos bolas", "consecutivamente", "same color", "mismo color",
      "second ball", "segunda bola", "first ball", "primera bola", "transfer",
      "se pasa a la segunda", "pasa a la urna", "bolsa", "semillas", "seeds",
      "with replacement", "con reemplazamiento", "sin reemplazamiento", "urna a", "urna b"
    ),
    use_when = "Either (a) drawing 2 balls consecutively from one urn (same color, second is white, P(1st|2nd)), OR (b) transferring 1 ball from Urn A to Urn B and then drawing from B.",
    not_when = "Drawing n >= 3 balls without replacement counting successes -> ch4_hypergeom.",
    examples = c(
      "Urn with 7 white and 5 black balls, 2 draws without replacement: P(same color), P(2nd white), P(2nd white | 1st black), P(both white | >=1 white).",
      "Bag A has 5 white & 10 red seeds; Bag B has 6 white & 8 red. Move 1 random seed from A to B, then draw from B. Find P(white)."
    ),
    procedure = c(
      "1. Two draws: compute P(FF), P(FO), P(OF), P(OO) using N-1 denominator (without replacement) or N (with).",
      "2. Transfer: Total Probability over whether the moved ball was Favourable or Other."
    ),
    fns = c("pipsa_urn_draws", "pipsa_urn_transfer")
  ),

  ch4_reliability = list(
    ch = 4,
    title = "System Reliability (series, parallel, k-of-n) & Minimum Trials for Target P",
    keywords = c(
      "series", "serie", "parallel", "paralelo", "system", "sistema", "components", "componentes",
      "reliability", "fiabilidad", "redundancy", "redundancia", "k of n", "all work", "at least one works",
      "how many tries", "cuantas veces", "cuantos torpedos", "cuantos segundos", "tiempo necesario",
      "minimum n", "minimo de inspecciones", "torpedo", "barco", "hundir", "double six", "par de 6",
      "tornillos", "detiene"
    ),
    use_when = "Either (a) independent components in series/parallel/k-of-n, OR (b) finding the minimum number of trials n so that P(at least k successes) >= target.",
    not_when = "Sample size for a Confidence Interval error E -> ch6_sample_size.",
    examples = c(
      "3 independent components with working probs 0.9, 0.85, 0.8: P(series works), P(parallel works), P(at least 2 work).",
      "3% of screws are defective (1 per second). How many seconds for P(detect at least 1) >= 0.95? -> p=0.03, target=0.95 -> 99.",
      "How many throws of a pair of dice so P(at least one double 6) > 0.5? -> p=1/36, target=0.5 -> 25."
    ),
    procedure = c(
      "1. Series: prod(p). Parallel (at least 1 works): 1 - prod(1 - p).",
      "2. Min trials for P(X >= 1) >= target: 1 - (1 - p)^n >= target => n = ceiling(log(1 - target) / log(1 - p))."
    ),
    fns = c("pipsa_system_reliability", "pipsa_min_trials")
  ),

  ch4_table = list(
    ch = 4,
    title = "Two-Way Table of Counts: Marginal, Joint & Conditional Probabilities",
    keywords = c(
      "two-way", "tabla de doble entrada", "contingency", "contingencia", "marginal",
      "joint", "conjunta", "row", "fila", "column", "columna", "men", "women", "hombres", "mujeres"
    ),
    use_when = "A 2-way table of counts is given and the question asks for marginal, joint, union, or conditional probabilities.",
    not_when = "The question asks to TEST whether the two variables are independent (alpha, p-value, chi-square) -> ch6_chisq_indep.",
    examples = c(
      "2x2 table of Men/Women vs Smoker/Non-smoker: find P(Men), P(Smoker), P(Men and Smoker), P(Smoker | Men)."
    ),
    procedure = c(
      "1. Divide every cell by grand total N to get joint probabilities.",
      "2. Row/col sums give marginals; conditional = joint / marginal."
    ),
    fns = "pipsa_table_prob"
  ),

  # ==================== CHAPTER 5 ====================
  ch5_disc_table = list(
    ch = 5,
    title = "Discrete Random Variable from Table x / P(X=x) or Step CDF F(x)",
    keywords = c(
      "table", "tabla", "mass function", "funcion de probabilidad", "funcion de masa",
      "discrete", "discreta", "expected value", "esperanza", "valor esperado", "pedidos",
      "orders", "step function", "escalonada", "jumps", "saltos", "median", "mediana",
      "mode", "moda", "quartiles", "cuartiles", "iqr", "skewness", "asimetria", "kurtosis",
      "curtosis", "game", "juego", "insurance", "prima", "seguro", "coche", "monedas", "coins"
    ),
    use_when = "A table of values x and probabilities P(X = x) (or step CDF F(x)) is given, asking for F(x), E[X], Var(X), SD, median, mode, quartiles, or interval probabilities.",
    not_when = "Table has an unknown constant k -> ch5_disc_find_k | Named model (Binomial, Poisson, Geometric) -> ch5_disc_model.",
    examples = c(
      "Orders per hour x = 0..4 with p = c(0.10, 0.20, 0.30, 0.25, 0.15). Find F(x), E[X], Var(X), SD, P(X>=2), P(1<=X<4), P(X<=3 | X>=1).",
      "Car insurance (12,000 EUR): 15% accident chance; damages 20% (0.8), 60% (0.12), 100% (0.08). Build x, p and find fair premium E[X]."
    ),
    procedure = c(
      "1. Check sum(p) = 1. Compute F(x) = cumsum(p).",
      "2. E[X] = sum(x * p), Var(X) = sum((x - E[X])^2 * p), SD = sqrt(Var(X)).",
      "3. Median: smallest x with F(x) >= 0.5 (if F(x_i) == 0.5 exactly, average x_i and x_{i+1}).",
      "4. Interval probs: be careful with < vs <= for discrete variables!"
    ),
    fns = c("pipsa_gen_prob_dist", "pipsa_discrete_popstats", "pipsa_discrete_interval_prob")
  ),

  ch5_disc_find_k = list(
    ch = 5,
    title = "Find Unknown Constant k in a Discrete Probability Function",
    keywords = c(
      "find k", "hallar k", "valor de k", "constant k", "constante k",
      "discrete k", "p(x=x) =", "funcion de probabilidad k"
    ),
    use_when = "Discrete variable with P(X = x_i) = const_i + coef_i * k containing an unknown constant k.",
    not_when = "Continuous density f(x) with unknown k -> ch5_cont_pdf_cdf.",
    examples = c(
      "P(X = x) = k * (x + 1) for x = 0, 1, 2, 3. Find k, F(x), E[X], Var(X).",
      "x = 1, 2, 3, 4 with p = 0.1, 0.2, k, 2k. Find k."
    ),
    procedure = c(
      "1. Use sum(P(X = x_i)) = 1 => k = (1 - sum(const)) / sum(coef).",
      "2. Substitute k back and compute table + moments."
    ),
    fns = "pipsa_discrete_find_k"
  ),

  ch5_disc_model = list(
    ch = 5,
    title = "Discrete Models: Binomial, Poisson, Geometric, Uniform, Bernoulli, NegBinom",
    keywords = c(
      "binomial", "poisson", "geometric", "geometrica", "bernoulli", "discrete uniform",
      "uniforme discreta", "negative binomial", "binomial negativa", "pascal",
      "first success", "primer exito", "primer fallo", "hasta encontrar el primero",
      "incidencias", "calls", "llamadas", "arrivals", "llegadas", "accidents", "accidentes",
      "per hour", "por hora", "por minuto", "per day", "por dia", "media hora",
      "devices", "dispositivos", "pasteles", "comprobaciones", "builds", "alerts", "alertas"
    ),
    use_when = "Named discrete model: Binomial B(n, p) [count successes in n tries], Poisson(lambda) [counts per time/space], Geometric(p) [tries until 1st success], Uniform(a..b), Bernoulli(p), or NegBinom(r, p).",
    not_when = "n or lambda is huge and question says 'approximate' -> ch5_disc_approx | Without replacement from small population -> ch4_hypergeom.",
    examples = c(
      "Binomial: 30 devices, p = 0.08 fail. Find E[X], Var(X), P(X=2), P(X<=3), P(2<=X<=5), P(X<=2 | X>=1).",
      "Poisson: 5 incidents/hour. Find P(X=7 in 1h), P(X=6 | X>=4), P(X>=3 in 0.5h -> lambda=2.5), P(X>12 in 2h -> lambda=10).",
      "Geometric: 4% defective cakes, inspect until 1st defective. Find P(X=6), P(X>10), P(X<=20), E[X]=1/p."
    ),
    procedure = c(
      "1. Identify model: fixed n tries -> Binomial; rate per period -> Poisson (scale lambda to the period!); until 1st success -> Geometric.",
      "2. Watch R's geometric: R counts FAILURES (k - 1), while pipsa_disc_dist('geometric', p) uses course convention (trial number >= 1)!",
      "3. Discrete bounds: P(X < k) = P(X <= k - 1), P(X >= k) = 1 - P(X <= k - 1)."
    ),
    fns = c("pipsa_disc_dist", "pipsa_negbinom")
  ),

  ch5_disc_approx = list(
    ch = 5,
    title = "Approximation of Binomial or Poisson (Normal + CC / Poisson)",
    keywords = c(
      "approximate", "aproximar", "aproximacion", "continuity correction", "correccion por continuidad",
      "central telefonica", "switchboard", "totally occupied", "totalmente ocupada", "saturated",
      "capacity", "capacidad", "large n", "n grande", "lambda = 400", "de moivre",
      "errors per hour", "errores por hora", "poisson(36)", "p(36)", "normal approximation"
    ),
    use_when = "Approximating a Binomial B(n, p) with n > 30 (by Normal when np >= 5 & nq >= 5, by Poisson when np < 5 or nq < 5) OR approximating Poisson(lambda) by Normal when lambda > 10.",
    not_when = "Sum/mean of general continuous variables -> ch5_clt.",
    examples = c(
      "Errors per hour ~ Poisson(36): lambda = 36 > 10 -> N(36, 6). Normal approx with CC vs exact Poisson for P(X >= 45).",
      "Telephone exchange: Poisson(lambda = 400) calls/min, capacity 450. P(X >= 450) using Normal + continuity correction.",
      "Binomial(n = 200, p = 0.01): approximate P(X >= 5) -> Poisson(lambda = 2)."
    ),
    procedure = c(
      "1. Binomial with n > 30 -> Normal if np >= 5 and nq >= 5; Poisson(np) if np < 5 (Poisson(nq), counting failures, if nq < 5).",
      "2. Poisson -> Normal if lambda > 10: N(lambda, sqrt(lambda)) (2nd param is SD, not variance!).",
      "3. Apply continuity correction +-0.5 on integer bounds."
    ),
    fns = c("pipsa_approx_binomial", "pipsa_approx_poisson")
  ),

  ch5_linear_rv = list(
    ch = 5,
    title = "Linear Transformation Y = aX + b & Combination of Independent RVs",
    keywords = c(
      "linear", "lineal", "y = ax + b", "4x + 2", "3x - 1", "change of units", "cambio de unidades",
      "cost", "coste", "profit", "beneficio", "x > y", "x - y", "difference of normals",
      "diferencia de normales", "sum of normals", "suma de normales", "combinacion lineal",
      "two independent normals", "dos normales"
    ),
    use_when = "Computing E[aX + b], Var(aX + b), SD(aX + b), OR mean/variance/probability for a linear combination W = sum(c_i * X_i) + b of independent RVs (including P(X > Y) for two independent Normals).",
    not_when = "Sum or average of n IDENTICAL variables -> ch5_clt.",
    examples = c(
      "X has E[X]=3/4, Var(X)=3/80; define Y = 4X + 2. Find E[Y], Var(Y), P(Y > 4).",
      "X ~ N(50, 4^2) and Y ~ N(48, 3^2) independent. Find P(X > Y) -> W = X - Y, coef=c(1,-1), normal_a=0."
    ),
    procedure = c(
      "1. E[aX + b] = a*E[X] + b; Var(aX + b) = a^2 * Var(X); SD = |a| * SD(X).",
      "2. For independent X_i: E[sum c_i X_i] = sum c_i E[X_i]; Var(sum c_i X_i) = sum c_i^2 Var(X_i) (ALWAYS PLUS!).",
      "3. For P(X > Y): define W = X - Y ~ N(muX - muY, sqrt(varX + varY)), compute P(W > 0)."
    ),
    fns = "pipsa_linear_rv"
  ),

  ch5_cont_pdf_cdf = list(
    ch = 5,
    title = "Continuous RV from f(x) or F(x): find k, CDF/PDF, moments, quantiles, cond prob, Y=aX+b",
    keywords = c(
      "density", "densidad", "pdf", "f(x)", "cdf", "F(x)", "funcion de distribucion",
      "funcion de densidad", "continuous", "continua", "find k", "hallar k", "hallar c",
      "constante", "piecewise", "a trozos", "triangular", "integral", "integrate",
      "upper limit", "limite superior", "farmaco", "drug", "waiting time", "tiempo de espera",
      "cuartil", "quartile", "median", "mediana", "mode", "moda", "exceeded by", "superado por",
      "download time", "descarga", "handshake", "k x^2", "kx^2"
    ),
    use_when = "A continuous variable is given by a formula f(x) or F(x) (possibly piecewise or with an unknown constant k or unknown upper limit), asking for k, F(x), f(x), E[X], Var(X), median, quartiles, mode, P(a<=X<=b), conditional P(A|B), or Y = aX + b.",
    not_when = "TWO unknown constants k1, k2 -> ch5_cont_2k | Named Uniform/Exponential -> ch5_cont_unif_exp | Named Normal -> ch5_normal_prob.",
    examples = c(
      "Download time: f(x) = k*x^2 on [0, 3]. Find k, P(1<=X<=2), mean, var, median, P(X<=2 | X>=1), and E(Y), V(Y) for Y = 2X + 1.",
      "f(x) = k*x on [0,2], k*(4-x) on (2,4]. Find k, F(x), Q1, Q3, P(X>3 | X>1), P(|X-2|>1).",
      "f(x) = 0.2x on [0,2], 0.4x-0.4 on [2,3]. Find F(x) and c such that P(0.75 <= X <= c) = 0.5."
    ),
    procedure = c(
      "1. Scale constant k: k = 1 / integral(g(x), lower, upper).",
      "2. F(x) = integral(f, lower, x); f(x) = F'(x). Always pass breaks for piecewise f(x)!",
      "3. E[X] = integral(x*f(x)), Var(X) = E[X^2] - E[X]^2. Median: solve F(x) = 0.5.",
      "4. Conditional P(A | B) = P(A n B) / P(B). Linear Y = aX + b: E(Y) = a*E(X)+b, V(Y) = a^2*V(X)."
    ),
    fns = c(
      "pipsa_find_k_scale", "pipsa_cont_cdf", "pipsa_cont_pdf_from_cdf",
      "pipsa_cont_popstats", "pipsa_cont_prob", "pipsa_cont_cond_prob",
      "pipsa_cont_quantile", "pipsa_linear_rv"
    )
  ),

  ch5_cont_2k = list(
    ch = 5,
    title = "Continuous Density with TWO Unknown Constants (k1, k2) + Extra Condition",
    keywords = c(
      "two constants", "dos constantes", "k1", "k2", "a y b", "k y a", "a + bx",
      "k1 x^2 + k2", "k(x^2 + ax)", "doble de la densidad", "twice the density"
    ),
    use_when = "Density f(x) = k1*g1(x) + k2*g2(x) has TWO unknown constants determined by integral(f) = 1 plus one extra condition (given E[X], a probability, a conditional probability, or a ratio f(x2) = r*f(x1)).",
    not_when = "Only 1 unknown constant k -> ch5_cont_pdf_cdf.",
    examples = c(
      "f(x) = k(x^2 + ax) = k1*x^2 + k2*x on [0, 2] with E[X] = 7/5. Find k1, k2 (then a = k2/k1).",
      "f(x) = k1*x^2 + k2 on [0, 1] with P(X^2 <= 1/9 | X^2 <= 1/4) = 0.5.",
      "f(x) = a + b*x on [0, 1] with f(1) = 2*f(0). Find a, b and Q1."
    ),
    procedure = c(
      "1. Equation 1: k1 * I(g1) + k2 * I(g2) = 1.",
      "2. Equation 2: from E[X], P(c<=X<=d), conditional prob, or f(d1) = r*f(c1).",
      "3. Solve the 2x2 linear system with pipsa_cont_find_2k()."
    ),
    fns = "pipsa_cont_find_2k"
  ),

  ch5_cont_unif_exp = list(
    ch = 5,
    title = "Continuous Uniform U(a, b) & Exponential Exp(lambda)",
    keywords = c(
      "continuous uniform", "uniforme continua", "uniformemente", "uniformly",
      "exponential", "exponencial", "memoryless", "sin memoria", "falta de memoria",
      "lifetime", "vida util", "duracion", "bus", "train", "autobus", "tiempo entre llegadas",
      "waiting", "espera", "tarea", "task"
    ),
    use_when = "Variable follows Continuous Uniform U(a, b) (equally likely in an interval) OR Exponential Exp(lambda) (waiting time / lifetime, memoryless property).",
    not_when = "Discrete equally likely integers (die) -> ch5_disc_model | Bell-shaped Normal -> ch5_normal_prob.",
    examples = c(
      "Task time ~ U(10, 30) min: find f(x), F(x), mean, var, sd, IQR, P(15 <= X <= 24). Then 8 independent tasks: P(>=2 take >25 min) -> Binomial(8, P(X>25)).",
      "Lifetime ~ Exp(mean = 10 h): find P(X > 15), median, P(X > 15 | X > 5) = P(X > 10) by memoryless property."
    ),
    procedure = c(
      "1. U(a, b): f(x) = 1/(b-a), E[X] = (a+b)/2, Var = (b-a)^2/12, P(lo<=X<=hi) = (hi-lo)/(b-a).",
      "2. Exp(lambda): E[X] = 1/lambda, Var = 1/lambda^2, P(X > t) = exp(-lambda*t), memoryless: P(X > s+t | X > s) = P(X > t)."
    ),
    fns = c("pipsa_cont_uniform", "pipsa_cont_exponential")
  ),

  ch5_normal_prob = list(
    ch = 5,
    title = "Normal Distribution N(mu, sigma): Probabilities, Percentiles, % & Expected Count",
    keywords = c(
      "normal", "gaussian", "gauss", "campana", "bell", "normally distributed",
      "distribucion normal", "height", "altura", "weight", "peso", "score", "puntuacion",
      "battery", "bateria", "how many", "cuantas", "cuantos", "expected number",
      "specification", "especificacion", "z-score", "tipificar", "standardize",
      "latency", "latencia", "95th percentile", "faster"
    ),
    use_when = "X ~ N(mu, sigma) with mu and sigma (or sigma^2) given, asking for P(X <= b), P(X >= a), P(a <= X <= b), a percentile q, percentage, or expected count out of N.",
    not_when = "Two-tail admitted band (top x% AND bottom y%) -> ch5_normal_cutoff | Unknown mu or sigma -> ch5_normal_params | Sum/mean of n items -> ch5_clt | Testing whether sample data is normal -> ch6_chisq_gof.",
    examples = c(
      "API latency ~ N(120, 15): P(X > 140), P(100 <= X <= 130), and 95th percentile (q = 0.95 -> 144.6728).",
      "Batteries ~ N(40, 6). Of 300 batteries, how many expected between 38 and 45 hours?",
      "Population N(mu=12, sigma^2=16 -> sigma=4): P(X > 14)."
    ),
    procedure = c(
      "1. Check whether SD sigma or VARIANCE sigma^2 is given (if variance, take sqrt!).",
      "2. Prob: pnorm(b, mu, sigma) - pnorm(a, mu, sigma). Percentile q: qnorm(q, mu, sigma).",
      "3. Percentage = 100 * prob. Expected count out of N = N * prob."
    ),
    fns = "pipsa_normal_prob"
  ),

  ch5_normal_cutoff = list(
    ch = 5,
    title = "Normal Cut-offs, Percentiles & Admitted Band (top x%, bottom y%)",
    keywords = c(
      "cutoff", "cut-off", "limites", "limits", "percentile", "percentil", "quantile", "cuantil",
      "top", "bottom", "admitted", "admitidos", "rejected", "rechazados", "candidates", "candidatos",
      "estandar", "standard", "baja calidad", "calidad superior", "exceeded by", "superado por"
    ),
    use_when = "X ~ N(mu, sigma) asking for a percentile, top x% / bottom y% limits, or conditional probability/count inside the admitted band.",
    not_when = "Finding P(a <= X <= b) for given a, b -> ch5_normal_prob.",
    examples = c(
      "200 candidates ~ N(32.3, 8.5): top 15% too high, bottom 25% too low. Find admitted limits [26.75, 41.11] and % admitted with score > 35.",
      "Batteries ~ N(40, 6): bottom 10% low quality, top 20% superior. Find standard limits and % of standard > 42h."
    ),
    procedure = c(
      "1. Lower limit = qnorm(bottom, mu, sigma); Upper limit = qnorm(1 - top, mu, sigma).",
      "2. Admitted share = 1 - bottom - top.",
      "3. P(X > v | admitted) = (pnorm(upper, mu, sigma) - pnorm(v, mu, sigma)) / share."
    ),
    fns = "pipsa_normal_cutoff"
  ),

  ch5_normal_params = list(
    ch = 5,
    title = "Find Unknown sigma and/or mu in a Normal Distribution",
    keywords = c(
      "find sigma", "hallar sigma", "find mu", "hallar mu", "unknown sigma", "desviacion desconocida",
      "central interval", "intervalo centrado", "two percentiles", "dos percentiles",
      "filling machine", "envasadora", "llenado", "calibrar"
    ),
    use_when = "Normal distribution where sigma (and/or mu) is unknown, given either (a) mu + central interval probability P(a <= X <= b), OR (b) two cumulative probabilities P(X <= x1) = p1 and P(X <= x2) = p2.",
    not_when = "Both mu and sigma are already known -> ch5_normal_prob.",
    examples = c(
      "Find sigma: mu = 10, 90% of items lie in [9.8, 10.2] -> pipsa_normal_find_sigma(10, 9.8, 10.2, 0.90).",
      "Find mu and sigma: 10% score <= 60 and 90% score <= 80 -> pipsa_normal_find_params(60, 0.10, 80, 0.90)."
    ),
    procedure = c(
      "1. Central interval: z = qnorm((1 + central_prob)/2), sigma = (b - mu) / z.",
      "2. Two points: z1 = qnorm(p1), z2 = qnorm(p2); sigma = (x2 - x1)/(z2 - z1); mu = x1 - z1*sigma."
    ),
    fns = c("pipsa_normal_find_sigma", "pipsa_normal_find_params")
  ),

  ch5_clt = list(
    ch = 5,
    title = "Central Limit Theorem: Sum or Mean of n i.i.d. Variables",
    keywords = c(
      "clt", "tcl", "central limit", "limite central", "sum of", "suma de", "total weight",
      "peso total", "total time", "tiempo total", "elevator", "ascensor", "lift",
      "maximum load", "carga maxima", "overload", "sobrecarga", "one after another",
      "uno tras otro", "average of n", "media de n"
    ),
    use_when = "Probability about the SUM (S_n = X_1 + ... + X_n) or MEAN (Xbar = S_n / n) of n independent identical variables with mean mu and SD sigma.",
    not_when = "Population is Normal and s (sample SD) is used with small n -> ch6_sampling (uses t).",
    examples = c(
      "12 people in an elevator, each weight mu = 72 kg, sigma = 10 kg. P(total weight > 900 kg) -> mode = 'sum', a = 900.",
      "50 packages, mu = 2 kg, sigma = 0.3 kg. P(average weight between 1.95 and 2.05) -> mode = 'mean'."
    ),
    procedure = c(
      "1. Sum S_n ~ N(n * mu, sqrt(n) * sigma).",
      "2. Mean Xbar ~ N(mu, sigma / sqrt(n))."
    ),
    fns = "pipsa_clt_prob"
  ),

  # ==================== CHAPTER 6 ====================
  ch6_estimators = list(
    ch = 6,
    title = "Point Estimators (from sample) OR Compare Linear Estimators (unbiased, best)",
    keywords = c(
      "point estimator", "estimador puntual", "estimar", "estimate", "quasivariance", "cuasivarianza",
      "unbiased", "insesgado", "centrado", "efficient", "eficiente", "minimum variance",
      "varianza minima", "compare estimators", "comparar estimadores", "mejor estimador", "t1", "t2"
    ),
    use_when = "Either (a) computing point estimates (xbar, s^2, s, p_hat) from a sample vector, OR (b) comparing linear estimators T1, T2, ... for unbiasedness and minimum variance.",
    not_when = "Confidence interval -> ch6_ci_1sample.",
    examples = c(
      "From sample x = c(12, 14, 15, 13, 16), estimate mean, quasivariance, and proportion > 13.",
      "Compare T1 = (X1+X2+X3)/3 and T2 = 0.5*X1 + 0.25*X2 + 0.25*X3: which is unbiased and has smaller variance?"
    ),
    procedure = c(
      "1. Sample: xbar = mean(x), s^2 = var(x) (divides by n-1), biased var = s^2 * (n-1)/n.",
      "2. Linear estimator sum(w_i * X_i): unbiased iff sum(w_i) = 1; Var = sum(w_i^2) * sigma^2 (smaller is more efficient)."
    ),
    fns = c("pipsa_point_estimators", "pipsa_compare_estimators")
  ),

  ch6_sampling = list(
    ch = 6,
    title = "Sampling Distribution Probability (Sample Mean, Sample Variance, Sample Proportion)",
    keywords = c(
      "sampling distribution", "distribucion muestral", "sample mean", "media muestral",
      "sample variance", "varianza muestral", "cuasivarianza", "sample proportion",
      "proporcion muestral", "differ", "difiera", "no difiera", "within d", "menos de",
      "salarios", "calidad del agua", "water quality", "particulas"
    ),
    use_when = "Probability about a sample statistic BEFORE/GIVEN a population parameter: P(a <= Xbar <= b), P(|Xbar - mu| <= d), P(s2_low <= S^2 <= s2_high), or P(a <= p_hat <= b).",
    not_when = "Confidence interval -> ch6_ci_1sample | Hypothesis test -> ch6_ht_1sample.",
    examples = c(
      "Normal pop mu = 12, sigma^2 = 16, sample n = 9: P(Xbar > 14) and Var(Xbar) = 16/9.",
      "Water quality: n = 16, sample s = 10.85. P(|Xbar - mu| <= 8) -> use mu = 0, a = -8, b = 8 (Student t, df = 15!).",
      "Salaries: sigma = 1200, n = 25. P(S^2 > 2500) -> Chi-square with df = 24."
    ),
    procedure = c(
      "1. Sample mean: sigma known or n > 30 -> Z = (Xbar - mu)/(sigma/sqrt(n)); sigma unknown & n <= 30 -> t_{n-1}.",
      "2. For P(|Xbar - mu| <= d) without mu: pass mu = 0, a = -d, b = d!",
      "3. Sample variance: (n - 1)*S^2 / sigma^2 ~ chi-square(n - 1).",
      "4. Sample proportion: p_hat ~ N(p, sqrt(p*(1-p)/n))."
    ),
    fns = c("pipsa_sampling_mean_prob", "pipsa_sampling_var_prob", "pipsa_sampling_prop_prob")
  ),

  ch6_sample_size = list(
    ch = 6,
    title = "Sample Size n for a Given Margin of Error E (Mean or Proportion)",
    keywords = c(
      "sample size", "tamano muestral", "tamanio muestral", "how many observations",
      "cuantas observaciones", "observaciones adicionales", "additional observations",
      "error maximo", "margin of error", "margen de error", "precision", "amplitud", "width", "length"
    ),
    use_when = "Finding the minimum sample size n (or additional observations beyond current_n) so that a confidence interval has margin of error at most E.",
    not_when = "How many trials so P(at least 1) >= 0.95 -> ch4_reliability.",
    examples = c(
      "Height ~ N with sigma = 7 cm, 95% conf, max error E = 2 cm -> pipsa_sample_size_mean(E = 2, conf = 0.95, sigma = 7).",
      "Pop variance 100 (sigma=10), n=144 already taken, want 95% conf with E = 1.2 -> current_n = 144.",
      "Proportion CI with 95% conf and error <= 3% (E = 0.03), no pilot p -> p = 0.5 worst case."
    ),
    procedure = c(
      "1. Mean: n = ceiling((z_{alpha/2} * sigma / E)^2). (If CI total width L is given, E = L / 2!)",
      "2. Proportion: n = ceiling(z_{alpha/2}^2 * p * (1 - p) / E^2). Use p = 0.5 if unknown.",
      "3. Finite population N: n_f = ceiling(n0 * N / (n0 + N - 1)). Additional = max(0, n - current_n)."
    ),
    fns = c("pipsa_sample_size_mean", "pipsa_sample_size_prop")
  ),

  ch6_ci_1sample = list(
    ch = 6,
    title = "1-Sample Confidence Interval (Mean, Variance/SD, Proportion, Poisson lambda)",
    keywords = c(
      "confidence interval", "intervalo de confianza", "ci", "ic", "intervalo",
      "mean", "media", "variance", "varianza", "cuasivarianza", "proportion", "proporcion",
      "poisson", "lambda", "fruta", "infestada", "conductores", "reaccion", "moneda", "coin",
      "sesgada", "biased", "95%", "90%", "99%", "one sample", "una muestra"
    ),
    use_when = "Building a confidence interval for ONE population parameter: mean mu, variance sigma^2 (or SD), proportion p, or Poisson lambda.",
    not_when = "Comparing TWO groups (diff of means, ratio of variances, diff of proportions) -> ch6_ci_2sample | Hypothesis test -> ch6_ht_1sample.",
    examples = c(
      "Raw data vector x (n=25), 95% CI for mean -> pipsa_ci_mean(x = x, conf = 0.95) [uses t_{24}].",
      "n = 144, xbar = 160, known sigma^2 = 100, 95% and 90% CI -> pipsa_ci_mean(xbar = 160, n = 144, sigma_sq = 100, conf = 0.95).",
      "15 drivers, quasivariance s^2 = 0.36, 95% CI for variance -> pipsa_ci_variance(s_sq = 0.36, n = 15, conf = 0.95).",
      "27 infested out of 150 fruits, 95% CI for proportion -> pipsa_ci_proportion(successes = 27, n = 150, conf = 0.95)."
    ),
    procedure = c(
      "1. Mean: sigma known -> Z; sigma unknown & n > 30 -> Z; sigma unknown & n <= 30 -> Student t_{n-1}.",
      "2. Variance: [(n-1)*s^2 / qchisq(1-alpha/2, n-1), (n-1)*s^2 / qchisq(alpha/2, n-1)]. Take sqrt for SD.",
      "3. Proportion: p_hat +- z_{alpha/2} * sqrt(p_hat*(1-p_hat)/n). Poisson: lambda_hat +- z * sqrt(lambda_hat/n)."
    ),
    fns = c("pipsa_ci_mean", "pipsa_ci_variance", "pipsa_ci_proportion", "pipsa_ci_poisson")
  ),

  ch6_ci_2sample = list(
    ch = 6,
    title = "2-Sample Confidence Interval (Diff of Means, Paired, Ratio of Variances, Diff of Proportions)",
    keywords = c(
      "two samples", "dos muestras", "difference of means", "diferencia de medias",
      "mu1 - mu2", "mua - mub", "ratio of variances", "cociente de varianzas",
      "difference of proportions", "diferencia de proporciones", "p1 - p2", "pa - pb",
      "paired", "pareados", "emparejados", "before and after", "antes y despues",
      "welch", "pooled", "trabajadores", "grupo a", "grupo b", "maquinas", "linea a", "linea b",
      "confidence interval", "intervalo de confianza", "intervalo", "two means",
      "dos medias", "two variances", "dos varianzas", "two proportions",
      "dos proporciones"
    ),
    use_when = "Confidence interval comparing TWO populations: mu1 - mu2 (independent or paired), sigma1^2 / sigma2^2, or p1 - p2.",
    not_when = "Hypothesis test (p-value / reject H0) -> ch6_ht_2sample | Only 1 sample -> ch6_ci_1sample.",
    examples = c(
      "Workers A (n=10, xbar=35, s=4) vs B (n=12, xbar=32, s=5), equal variances, 95% CI for muA - muB.",
      "Group A: 120/200 in favour; Group B: 90/180 in favour. 95% CI for pA - pB.",
      "Machine 1 (n=14, s^2=25) vs Machine 2 (n=16, s^2=36). 95% CI for sigma1^2 / sigma2^2."
    ),
    procedure = c(
      "1. Two means: paired -> 1-sample t on d = x1 - x2; sigmas known or n1+n2 > 30 -> Z; else F-test of variances -> pooled t (equal) or Welch t (unequal).",
      "2. Ratio of variances: [(s1^2/s2^2)/qf(1-a/2, n1-1, n2-1), (s1^2/s2^2)/qf(a/2, n1-1, n2-1)].",
      "3. Diff of proportions: (p1 - p2) +- z * sqrt(p1(1-p1)/n1 + p2(1-p2)/n2)."
    ),
    fns = c("pipsa_ci_diff_means", "pipsa_ci_ratio_variances", "pipsa_ci_diff_proportions")
  ),

  ch6_ht_1sample = list(
    ch = 6,
    title = "1-Sample Hypothesis Test (Mean, Variance, Proportion, Exact Binomial, Poisson)",
    keywords = c(
      "hypothesis test", "contraste", "contraste de hipotesis", "test", "p-value", "p-valor",
      "reject", "rechazar", "h0", "h1", "null", "nula", "alternative", "alternativa",
      "evidence", "evidencia", "can we conclude", "podemos concluir", "afirmar", "claim",
      "envases", "bateria", "resistencia", "satisfechos", "auditor", "exact binomial",
      "region critica", "critical region", "significance", "significacion",
      "mean", "media", "variance", "varianza", "cuasivarianza", "proportion",
      "proporcion", "poisson", "lambda", "one sample", "una muestra"
    ),
    use_when = "Testing a hypothesis about ONE parameter (mean mu, variance sigma^2, proportion p, or Poisson lambda) against a null value at significance level alpha.",
    not_when = "Comparing TWO populations -> ch6_ht_2sample | Contingency table -> ch6_chisq_indep | Goodness of fit -> ch6_chisq_gof.",
    examples = c(
      "Filling machine: sigma = 8 known, n = 36, xbar = 497, H0: mu = 500 vs H1: mu != 500, alpha = 0.05.",
      "Batteries: n = 10, xbar = 9.4, s = 1.2, H1: mu < 10, alpha = 0.05 (uses Student t_{9}).",
      "Material resistance: n = 20, s^2 = 36, H1: sigma^2 > 25, alpha = 0.05 (uses Chi-square_{19}).",
      "Customers: 116/200 satisfied, H1: p > 0.50, alpha = 0.05."
    ),
    procedure = c(
      "1. State H0 and H1 (!=, <, >). Choose alpha (default 0.05).",
      "2. Mean: sigma known or n > 30 -> Z; unknown & n <= 30 -> t_{n-1}. Variance -> chi-square_{n-1}. Proportion -> Z (or exact binomial if small n).",
      "3. Reject H0 iff p-value < alpha (equivalently statistic falls in critical region)."
    ),
    fns = "pipsa_ht"
  ),

  ch6_ht_2sample = list(
    ch = 6,
    title = "2-Sample Hypothesis Test (Two Means, Paired Before/After, Two Variances, Two Proportions)",
    keywords = c(
      "two means", "dos medias", "two variances", "dos varianzas", "equal variances",
      "varianzas iguales", "f test", "test f", "welch", "pooled", "two proportions",
      "dos proporciones", "paired", "pareados", "antes y despues", "before and after",
      "programa de formacion", "rendimiento", "metodo a", "metodo b", "proceso a", "proceso b",
      "zona a", "zona b", "variabilidad", "configuracion a", "configuration",
      "contraste", "hypothesis test", "two samples", "dos muestras",
      "difference of means", "diferencia de medias", "ratio of variances",
      "cociente de varianzas", "difference of proportions",
      "diferencia de proporciones"
    ),
    use_when = "Hypothesis test comparing TWO populations: mu1 vs mu2 (independent or paired), sigma1^2 vs sigma2^2 (F test), or p1 vs p2.",
    not_when = "Only 1 sample -> ch6_ht_1sample | Contingency table -> ch6_chisq_indep.",
    examples = c(
      "Method A (n=12, xbar=18.4, s=3.2) vs B (n=10, xbar=21.1, s=4.1): (a) F-test for equal variances, (b) 95% CI, (c) test muA < muB.",
      "Paired: 8 people before/after training, differences d = c(1.2, 0.8, 1.1, 0.5, 0.9, 1.3, 0.7, 1.0), test mu_d > 0.",
      "Zone A (75/150) vs Zone B (54/120): test pA != pB at alpha = 0.05.",
      "Machine 1 (n=12, s1^2=16) vs Machine 2 (n=15, s2^2=25): test sigma1^2 != sigma2^2."
    ),
    procedure = c(
      "1. Two variances: F = s1^2 / s2^2 ~ F(n1-1, n2-1).",
      "2. Two means: if sigmas unknown & n1+n2 <= 30, run F-test first! Equal -> pooled t; unequal -> Welch t.",
      "3. Paired: compute d = x1 - x2 (or pass d as 1-sample x with null_value = 0!).",
      "4. Two proportions: Z = (p1 - p2) / sqrt(p1(1-p1)/n1 + p2(1-p2)/n2)."
    ),
    fns = "pipsa_ht"
  ),

  ch6_chisq_indep = list(
    ch = 6,
    title = "Chi-Square Test of Independence / Homogeneity (Contingency Table)",
    keywords = c(
      "independence", "independencia", "homogeneity", "homogeneidad", "contingency",
      "contingencia", "association", "asociacion", "relationship", "relacion",
      "influence", "influye", "depends on", "depende de", "chi-square", "chi cuadrado",
      "ji cuadrado", "tabla", "builds", "language", "python", "java", "pass", "fail"
    ),
    use_when = "A 2-way table of observed counts is given, asking whether two categorical variables are independent / related / homogeneous.",
    not_when = "Testing fit to a theoretical distribution (1D counts) -> ch6_chisq_gof | Asking only for probabilities, not a test -> ch4_table.",
    examples = c(
      "250 builds: Python (90 pass, 10 fail), Java (70, 20), C++ (40, 20). Test at alpha = 0.05 if build result is independent of language (df=2, stat=10.9375, reject H0 -> DEPENDENT!).",
      "3x3 table of shift vs defect type: test at alpha = 0.05 if defect type depends on shift."
    ),
    procedure = c(
      "1. Expected count E_ij = (row_i_total * col_j_total) / N.",
      "2. Stat = sum((O - E)^2 / E) ~ chi-square((r - 1)*(c - 1)).",
      "3. Reject H0 iff Stat >= qchisq(1 - alpha, df) (or p-value < alpha). TRAP: Reject H0 means variables are DEPENDENT (NOT independent)!"
    ),
    fns = "pipsa_chisq_independence"
  ),

  ch6_chisq_gof = list(
    ch = 6,
    title = "Chi-Square Goodness-of-Fit Test (Normal, Poisson, Binomial, Uniform, Exp, Probs)",
    keywords = c(
      "goodness of fit", "bondad de ajuste", "ajuste", "follows a", "sigue una distribucion",
      "es normal", "is normal", "fair die", "dado justo", "equiprobable", "mendel",
      "calificaciones", "grades", "frecuencia", "intervalos", "chi-square", "chi cuadrado",
      "bugs", "modules", "code review", "4 or more", "4 o mas"
    ),
    use_when = "1D vector of observed counts (per category, discrete value, or continuous interval) testing if the data follows a specified distribution or percentages.",
    not_when = "2D contingency table -> ch6_chisq_indep | Computing normal probabilities without sample data -> ch5_normal_prob.",
    examples = c(
      "100 modules, bugs 0,1,2,3,'4 or more' with counts c(22,35,25,12,6), total bugs = 150 (xbar = 1.5): dist = 'poisson', values = 0:4, params = c(lambda = 1.5), m = 1, alpha = 0.05!",
      "Exam scores in 10-point intervals 0-10, 10-20, ..., 90-100 with counts 2, 30, 80, ..., 5: dist = 'normal', breaks = seq(0, 100, 10).",
      "Fair die rolled 120 times with observed counts c(18, 22, 19, 21, 17, 23): dist = 'uniform'."
    ),
    procedure = c(
      "1. Compute expected counts e_i = n * p_i (if a grouped tail like '4 or more' has sample xbar given, pass params = c(lambda = xbar) AND m = 1!).",
      "2. Merge adjacent classes with e_i < 5 until all e_i >= 5.",
      "3. df = k_merged - m - 1. Reject H0 iff Stat >= qchisq(1 - alpha, df)."
    ),
    fns = "pipsa_chisq_gof"
  ),

  ch6_power = list(
    ch = 6,
    title = "Hypothesis Test Power, Type I Error (alpha) & Type II Error (beta)",
    keywords = c(
      "power", "potencia", "type i", "type ii", "tipo i", "tipo ii", "error tipo",
      "beta", "alpha", "rejection region", "region de rechazo", "region critica"
    ),
    use_when = "Computing Type I error (alpha), Type II error (beta), or Power (1 - beta) for a test of a mean (known sigma), proportion, or exact binomial.",
    not_when = "Running a standard hypothesis test on sample data -> ch6_ht_1sample.",
    examples = c(
      "Mean test H0: mu = 100 vs H1: mu > 100 (sigma = 15, n = 25, alpha = 0.05). Find power and beta when true mu1 = 105.",
      "Binomial test n = 10, p0 = 0.2, reject if X >= 5. Find alpha and beta when p1 = 0.4."
    ),
    procedure = c(
      "1. Find critical boundary from H0 and alpha.",
      "2. Power = P(reject H0 | H1 is true). Type II error beta = 1 - Power."
    ),
    fns = "pipsa_ht_power"
  )
)

#' Score the exam topics against words from the statement
#'
#' A topic scores for the whole phrase found in its keywords (10) or text
#' (4), and for each word: a keyword (6), part of a keyword (3) or its text
#' (1). Spanish accents are ignored.
#'
#' @return Named scores (topic id = score) above 0, best first.
#' @noRd
.pipsa_wiz_search <- function(query, topics = .pipsa_wiz_topics) {
  if (is.null(query) || !nzchar(trimws(query))) return(numeric())
  q <- tolower(trimws(query))
  # Normalize common Spanish accents for forgiving matching
  q <- chartr("\u00e1\u00e9\u00ed\u00f3\u00fa\u00f1\u00fc", "aeiounu", q)
  tokens <- unique(strsplit(gsub("[,;]+", " ", q), "\\s+")[[1]])
  tokens <- tokens[nzchar(tokens)]

  scores <- vapply(names(topics), function(id) {
    entry <- topics[[id]]
    kws <- tolower(entry$keywords)
    hay <- tolower(paste(entry$title, entry$use_when, paste(entry$examples, collapse = " ")))
    sc <- 0
    # Full phrase match gets big boost
    if (any(grepl(q, kws, fixed = TRUE))) sc <- sc + 10
    if (grepl(q, hay, fixed = TRUE)) sc <- sc + 4
    for (tk in tokens) {
      if (nchar(tk) < 2) next
      if (any(kws == tk)) {
        sc <- sc + 6
      } else if (any(grepl(tk, kws, fixed = TRUE))) {
        sc <- sc + 3
      } else if (grepl(tk, hay, fixed = TRUE)) {
        sc <- sc + 1
      }
    }
    sc
  }, numeric(1))
  scores <- sort(scores[scores > 0], decreasing = TRUE)
  scores
}

#' Print the whole exam briefing of a topic
#' @noRd
.pipsa_wiz_briefing <- function(id) {
  e <- .pipsa_wiz_topics[[id]]
  cat("\n========================================================================\n")
  cat(sprintf(" [Ch. %d | %s] %s\n", e$ch, id, e$title))
  cat("========================================================================\n")
  cat(" USE IT WHEN : ", e$use_when, "\n", sep = "")
  cat(" NOT THIS IF : ", e$not_when, "\n", sep = "")
  cat(" FORMULAS    : ", paste(paste0(e$fns, "()"), collapse = ", "), "\n", sep = "")
  cat(" KEYWORDS    : ", paste(utils::head(e$keywords, 14), collapse = ", "), "\n", sep = "")
  cat("\n EXAM EXAMPLES:\n")
  for (i in seq_along(e$examples)) {
    cat(sprintf("   %d) %s\n", i, e$examples[i]))
  }
  cat("\n PROCEDURE (BY HAND / WRITTEN PART):\n")
  for (step in e$procedure) {
    cat("   ", step, "\n", sep = "")
  }
  cat("========================================================================\n")
  cat(" In pipsa_wizard(), type ? at a value prompt for exam examples of that\n")
  cat(" value (here: pipsa_exam_examples(\"<name>\"), e.g. \"E\").\n\n")
}

#' Print the exam examples of one value
#' @noRd
.pipsa_wiz_value_help <- function(nm) {
  p <- .pipsa_wiz_examples[[nm]]
  if (is.null(p)) {
    cat("  (No extra examples for '", nm, "'. Type an R expression or press Enter to skip.)\n", sep = "")
    return(invisible())
  }
  cat("\n  --- EXAMPLES FOR '", nm, "' (", p$label, ") ---\n", sep = "")
  for (ex in p$examples) cat("    * ", ex, "\n", sep = "")
  cat("  ----------------------------------------------------------------\n")
}

#' Exam examples and search keywords for Chapter 4-6 exercises & parameters
#'
#' Prints detailed exam phrasing examples, search keywords, traps, and hand
#' procedures for any exercise type or parameter in Chapters 4, 5, and 6.
#' It only looks things up: to get the function for an exercise, use
#' [pipsa_wizard()], which shows the same guide as you go.
#'
#' @param topic Optional character string: an exercise ID (e.g. `"ch4_bayes"`),
#'   a parameter name (e.g. `"E"`, `"sigma"`, `"alt"`), or free-text keywords
#'   (e.g. `"welch"`, `"defectuoso"`, `"median"`). If `NULL`, lists all the
#'   exercise types.
#' @return Invisibly, the matched exercise IDs or parameter info.
#' @examples
#' pipsa_exam_examples()
#' pipsa_exam_examples("bayes")
#' pipsa_exam_examples("E")
#' @export
pipsa_exam_examples <- function(topic = NULL) {
  cat_all <- .pipsa_wiz_topics
  if (is.null(topic) || !nzchar(trimws(topic))) {
    cat(
      "\n[Exam Examples] ", length(cat_all), " exercise types (Chapters 4-6).",
      " Call pipsa_exam_examples(\"<id or keyword>\"):\n", sep = ""
    )
    for (ch in 4:6) {
      cat("\n  --- Chapter", ch, "---\n")
      ids <- names(cat_all)[vapply(cat_all, `[[`, numeric(1), "ch") == ch]
      for (id in ids) {
        cat(sprintf("    %-18s %s\n", id, cat_all[[id]]$title))
      }
    }
    cat("\n  Or pass any parameter name (e.g. pipsa_exam_examples(\"E\"), pipsa_exam_examples(\"sigma\")).\n\n")
    return(invisible(names(cat_all)))
  }
  if (topic %in% names(cat_all)) {
    .pipsa_wiz_briefing(topic)
    return(invisible(topic))
  }
  if (topic %in% names(.pipsa_wiz_examples)) {
    .pipsa_wiz_value_help(topic)
    return(invisible(.pipsa_wiz_examples[[topic]]))
  }
  hits <- names(.pipsa_wiz_search(topic, cat_all))
  if (!length(hits)) {
    cat("\nNo matches for '", topic, "'. Run pipsa_exam_examples() to see all topics.\n", sep = "")
    return(invisible(character()))
  }
  cat("\nFound ", length(hits), " matching exercise type(s) for '", topic, "':\n", sep = "")
  for (id in utils::head(hits, 4)) .pipsa_wiz_briefing(id)
  invisible(hits)
}
