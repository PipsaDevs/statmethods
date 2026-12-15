# ==============================================================================
# EXAM WIZARD v2 (Chapters 4, 5, and 6) — Keyword-Driven + Full Exam Guide
#
# Built on top of R/wizard.R and enriched with the complete exam-pattern
# knowledge base (all training PDFs + Final_Avian exam sheets).
#
# Features:
#   1. Starts by asking for KEYWORDS (English or Spanish) from the exam
#      statement, ranks matching exercise types, and narrows down if multiple
#      exercises match.
#   2. Every exercise type AND every parameter has rich EXAM EXAMPLES (`?` at
#      any prompt, or `pipsa_exam_examples("topic")` in the console).
#   3. Once an exercise type is chosen, prints a full exam briefing:
#      USE IT WHEN, NOT THIS ONE IF (traps), EXAM EXAMPLES, HAND PROCEDURE,
#      and COURSE RULES.
#   4. Solves using the statmethods R/ formulas (chapter4/5/6_formulas.R &
#      utils.R) and outputs a clearly marked COPY-PASTE code block ready for
#      your activity file, plus the `bundle(...)` line for exam submission.
#
# Standalone: depends on no other file at load time (like R/wizard.R).
# ==============================================================================

# ------------------------------------------------------------------------------
# 1. PARAMETER DICTIONARY WITH EXAM PHRASING EXAMPLES
# ------------------------------------------------------------------------------
#' Parameter help & exam phrasing examples
#' @noRd
.pipsa_ew_params <- list(
  # --- Chapter 4 ---
  pA = list(
    label = "P(A) — probability of event A",
    examples = c(
      "\"60% of students study English (A)\" -> pA = 0.60",
      "\"La probabilidad de aprobar el primer examen es 0.65\" -> pA = 0.65",
      "Leave blank (Enter) if P(A) is unknown"
    )
  ),
  pB = list(
    label = "P(B) — probability of event B",
    examples = c(
      "\"50% study French (B)\" -> pB = 0.50",
      "\"P(B) = 1/3\" -> pB = 1/3",
      "Leave blank if P(B) is not given directly"
    )
  ),
  pAB = list(
    label = "P(A and B) — intersection",
    examples = c(
      "\"30% do both A and B\" -> pAB = 0.30",
      "\"P(A n B) = 0.3\" -> pAB = 0.3"
    )
  ),
  p_union = list(
    label = "P(A or B) — union (at least one of A, B)",
    examples = c(
      "\"80% study at least one of the two\" -> p_union = 0.80",
      "\"P(A U B) = 0.8\" -> p_union = 0.8"
    )
  ),
  pA_given_B = list(
    label = "P(A | B) — conditional probability of A given B",
    examples = c(
      "\"70% of those who study French also study English\" -> pA_given_B = 0.70",
      "\"Sabiendo que ocurre B, la probabilidad de A es 0.7\" -> pA_given_B = 0.7"
    )
  ),
  pB_given_A = list(
    label = "P(B | A) — conditional probability of B given A",
    examples = c(
      "\"Si aprueba el 1er examen, la prob. de aprobar el 2o es 0.85\" -> pB_given_A = 0.85",
      "\"Among A, 40% also have B\" -> pB_given_A = 0.40"
    )
  ),
  pB_given_notA = list(
    label = "P(B | not A) — conditional probability of B given NOT A",
    examples = c(
      "\"Si suspende el 1er examen, la prob. de aprobar el 2o es 0.40\" -> pB_given_notA = 0.40",
      "\"For those without A, 20% have B\" -> pB_given_notA = 0.20"
    )
  ),
  p_only_A = list(
    label = "P(A - B) = P(A and not B) — only A",
    examples = c(
      "\"P(A - B) = 0.2\" -> p_only_A = 0.2",
      "\"25% study English but not French\" -> p_only_A = 0.25"
    )
  ),
  p_only_B = list(
    label = "P(B - A) = P(B and not A) — only B",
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
      "c(lambda = 1.5) (when sample xbar = 1.5 is given with a '4 or more' class — also set m = 1!)",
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

# ------------------------------------------------------------------------------
# 2. MASTER EXERCISE CATALOG (CHAPTERS 4, 5, 6)
# ------------------------------------------------------------------------------
#' Complete catalog of Chapter 4-6 exam exercise types
#' @noRd
.pipsa_ew_catalog <- list(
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
    fns = c("pipsa_events_solve", "pipsa_events"),
    fields = c("pA", "pB", "pAB", "p_union", "pA_given_B", "pB_given_A", "pB_given_notA", "p_only_A", "p_only_B", "indep", "incomp")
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
    fns = "pipsa_events3",
    fields = c("pA", "pB", "pC", "pAB", "pAC", "pBC", "pABC", "total", "indep")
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
    fns = c("pipsa_bayes", "pipsa_solve_missing_cond"),
    fields = c("priors", "conds", "names", "known_priors", "known_conds", "missing_prior", "total_p")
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
    fns = "pipsa_bayes_binomial",
    fields = c("priors", "rates", "n", "k_min", "k_max", "names")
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
    fns = "pipsa_diagnostic_test",
    fields = c("prevalence", "sensitivity", "specificity")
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
    fns = c("pipsa_counting", "pipsa_perm", "pipsa_combination"),
    fields = c("n", "k", "order", "repetition", "reps")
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
    fns = c("pipsa_hypergeom", "pipsa_combination"),
    fields = c("N", "K", "n", "k")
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
    fns = c("pipsa_urn_draws", "pipsa_urn_transfer"),
    fields = c("fav", "other", "replace", "a_fav", "a_other", "b_fav", "b_other")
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
    fns = c("pipsa_system_reliability", "pipsa_min_trials"),
    fields = c("p", "k", "target")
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
    fns = "pipsa_table_prob",
    fields = c("tab", "row", "col")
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
    fns = c("pipsa_gen_prob_dist", "pipsa_discrete_popstats", "pipsa_discrete_interval_prob"),
    fields = c("x", "p", "a", "b", "include_a", "include_b")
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
    fns = "pipsa_discrete_find_k",
    fields = c("x", "const", "coef")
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
    fns = c("pipsa_disc_dist", "pipsa_negbinom"),
    fields = c("model", "n", "p", "lambda", "r", "a", "b", "include_a", "include_b")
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
    fns = c("pipsa_approx_binomial", "pipsa_approx_poisson"),
    fields = c("n", "p", "lambda", "a", "b", "include_a", "include_b")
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
    fns = "pipsa_linear_rv",
    fields = c("a", "b", "mean_x", "var_x", "coef", "means", "vars")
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
    ),
    fields = c("pdf", "cdf", "g", "lower", "upper", "breaks", "a", "b", "q", "ev_a", "ev_b", "cond_a", "cond_b", "lin_a", "lin_b")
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
    fns = "pipsa_cont_find_2k",
    fields = c("g1", "g2", "lower", "upper", "cond_type", "cond_val", "breaks")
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
    fns = c("pipsa_cont_uniform", "pipsa_cont_exponential"),
    fields = c("a", "b", "rate", "mean", "q")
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
    fns = "pipsa_normal_prob",
    fields = c("mu", "sigma", "sigma_sq", "a", "b", "q", "N")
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
    fns = "pipsa_normal_cutoff",
    fields = c("mu", "sigma", "sigma_sq", "bottom", "top", "value", "N")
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
    fns = c("pipsa_normal_find_sigma", "pipsa_normal_find_params"),
    fields = c("mu", "a", "b", "central_prob", "x1", "p1", "x2", "p2")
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
    fns = "pipsa_clt_prob",
    fields = c("mu", "sigma", "sigma_sq", "n", "mode", "a", "b")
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
    fns = c("pipsa_point_estimators", "pipsa_compare_estimators"),
    fields = c("x", "ni")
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
    fns = c("pipsa_sampling_mean_prob", "pipsa_sampling_var_prob", "pipsa_sampling_prop_prob"),
    fields = c("mu", "n", "sigma", "sigma_sq", "s", "s_sq", "p", "a", "b", "N")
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
    fns = c("pipsa_sample_size_mean", "pipsa_sample_size_prop"),
    fields = c("E", "conf", "alpha", "sigma", "sigma_sq", "p", "N", "current_n")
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
    fns = c("pipsa_ci_mean", "pipsa_ci_variance", "pipsa_ci_proportion", "pipsa_ci_poisson"),
    fields = c("conf", "alpha", "x", "xbar", "n", "sigma", "sigma_sq", "s", "s_sq", "s_biased", "successes", "p_hat", "lambda_hat", "N")
  ),

  ch6_ci_2sample = list(
    ch = 6,
    title = "2-Sample Confidence Interval (Diff of Means, Paired, Ratio of Variances, Diff of Proportions)",
    keywords = c(
      "two samples", "dos muestras", "difference of means", "diferencia de medias",
      "mu1 - mu2", "mua - mub", "ratio of variances", "cociente de varianzas",
      "difference of proportions", "diferencia de proporciones", "p1 - p2", "pa - pb",
      "paired", "pareados", "emparejados", "before and after", "antes y despues",
      "welch", "pooled", "trabajadores", "grupo a", "grupo b", "maquinas", "linea a", "linea b"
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
    fns = c("pipsa_ci_diff_means", "pipsa_ci_ratio_variances", "pipsa_ci_diff_proportions"),
    fields = c("conf", "alpha", "x1", "x2", "xbar1", "xbar2", "n1", "n2", "s1", "s2", "s1_sq", "s2_sq", "sigma1", "sigma2", "succ1", "succ2", "p1", "p2", "paired", "equal_var")
  ),

  ch6_ht_1sample = list(
    ch = 6,
    title = "1-Sample Hypothesis Test (Mean, Variance, Proportion, Exact Binomial, Poisson)",
    keywords = c(
      "hypothesis test", "contraste", "contraste de hipotesis", "test", "p-value", "p-valor",
      "reject", "rechazar", "h0", "h1", "null", "nula", "alternative", "alternativa",
      "evidence", "evidencia", "can we conclude", "podemos concluir", "afirmar", "claim",
      "envases", "bateria", "resistencia", "satisfechos", "auditor", "exact binomial",
      "region critica", "critical region", "significance", "significacion"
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
    fns = "pipsa_ht",
    fields = c("alpha", "alt", "null_value", "x", "xbar", "n", "sigma", "sigma_sq", "s", "s_sq", "s_biased", "successes", "p_hat", "lambda_hat")
  ),

  ch6_ht_2sample = list(
    ch = 6,
    title = "2-Sample Hypothesis Test (Two Means, Paired Before/After, Two Variances, Two Proportions)",
    keywords = c(
      "two means", "dos medias", "two variances", "dos varianzas", "equal variances",
      "varianzas iguales", "f test", "test f", "welch", "pooled", "two proportions",
      "dos proporciones", "paired", "pareados", "antes y despues", "before and after",
      "programa de formacion", "rendimiento", "metodo a", "metodo b", "proceso a", "proceso b",
      "zona a", "zona b", "variabilidad", "configuracion a", "configuration"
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
    fns = "pipsa_ht",
    fields = c("alpha", "alt", "x1", "x2", "xbar1", "xbar2", "n1", "n2", "s1", "s2", "s1_sq", "s2_sq", "sigma1", "sigma2", "succ1", "succ2", "p1", "p2", "paired", "equal_var")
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
    fns = "pipsa_chisq_independence",
    fields = c("tab", "alpha", "conf")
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
    fns = "pipsa_chisq_gof",
    fields = c("observed", "alpha", "conf", "dist", "probs", "expected", "values", "breaks", "params", "m")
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
    fns = "pipsa_ht_power",
    fields = c("null_value", "alt_value", "n", "alpha", "alt", "sigma")
  )
)

# ------------------------------------------------------------------------------
# 3. KEYWORD MATCHING & HELPER UTILITIES
# ------------------------------------------------------------------------------
#' Score catalog entries against user keywords
#' @noRd
.pipsa_ew_search <- function(query, catalog = .pipsa_ew_catalog) {
  if (is.null(query) || !nzchar(trimws(query))) return(character())
  q <- tolower(trimws(query))
  # Normalize common Spanish accents for forgiving matching
  q <- chartr("\u00e1\u00e9\u00ed\u00f3\u00fa\u00f1\u00fc", "aeiounu", q)
  tokens <- unique(strsplit(gsub("[,;]+", " ", q), "\\s+")[[1]])
  tokens <- tokens[nzchar(tokens)]

  scores <- vapply(names(catalog), function(id) {
    entry <- catalog[[id]]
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

  ord <- order(-scores)
  hits <- names(catalog)[ord[scores[ord] > 0]]
  hits
}

#' Read one line from console
#' @noRd
.pipsa_ew_read <- function(prompt) trimws(readline(prompt))

#' Format a value for R code output
#' @noRd
.pipsa_ew_fmt <- function(val) {
  if (is.null(val)) return("NULL")
  if (is.language(val)) return(paste(deparse(val, width.cutoff = 500L), collapse = " "))
  paste(deparse(val, width.cutoff = 500L), collapse = " ")
}

#' Print detailed exam guide for an exercise type
#' @noRd
.pipsa_ew_briefing <- function(id) {
  e <- .pipsa_ew_catalog[[id]]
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
  cat(" Tip: At ANY parameter prompt, type '?' for exam examples of that parameter,\n")
  cat("      or press Enter to skip / leave default.\n\n")
}

#' Print examples for a single parameter
#' @noRd
.pipsa_ew_param_help <- function(nm) {
  p <- .pipsa_ew_params[[nm]]
  if (is.null(p)) {
    cat("  (No extra examples for '", nm, "'. Type an R expression or press Enter to skip.)\n", sep = "")
    return(invisible())
  }
  cat("\n  --- EXAMPLES FOR PARAMETER '", nm, "' (", p$label, ") ---\n", sep = "")
  for (ex in p$examples) cat("    * ", ex, "\n", sep = "")
  cat("  ----------------------------------------------------------------\n")
}

#' Ask user for a single parameter, supporting '?' for exam examples
#' @noRd
.pipsa_ew_ask_param <- function(nm, env = parent.frame()) {
  p <- .pipsa_ew_params[[nm]]
  lab <- if (!is.null(p)) p$label else nm
  repeat {
    ans <- .pipsa_ew_read(sprintf("  %s [%s] (? = examples, Enter = skip): ", lab, nm))
    if (!nzchar(ans)) return(list(given = FALSE))
    if (ans %in% c("?", "help", "ex", "examples")) {
      .pipsa_ew_param_help(nm)
      next
    }
    parsed <- tryCatch(str2lang(ans), error = function(e) e)
    if (inherits(parsed, "error")) {
      cat("  [!] Could not parse R expression: ", conditionMessage(parsed), "\n", sep = "")
      next
    }
    val <- tryCatch(eval(parsed, envir = env), error = function(e) NULL)
    return(list(given = TRUE, expr = parsed, val = val))
  }
}

#' Ask a numbered choice, supporting '?N' to preview exam examples of option N
#' @noRd
.pipsa_ew_choose_type <- function(ids, prompt = "Pick the matching exercise:") {
  cat("\n", prompt, "\n", sep = "")
  for (i in seq_along(ids)) {
    e <- .pipsa_ew_catalog[[ids[i]]]
    cat(sprintf("  %2d) [Ch.%d] %s\n", i, e$ch, e$title))
  }
  cat("   0) Show all / search again\n")
  cat("  (Type '?2' to see exam examples for option 2 before choosing)\n")
  repeat {
    ans <- .pipsa_ew_read("> ")
    if (!nzchar(ans) || ans == "0") return(NULL)
    if (startsWith(ans, "?")) {
      idx <- suppressWarnings(as.integer(sub("^\\?", "", ans)))
      if (!is.na(idx) && idx >= 1 && idx <= length(ids)) {
        .pipsa_ew_briefing(ids[idx])
      } else {
        cat("  Type ?1 .. ?", length(ids), " to preview an option.\n", sep = "")
      }
      next
    }
    idx <- suppressWarnings(as.integer(ans))
    if (!is.na(idx) && idx >= 1 && idx <= length(ids)) return(ids[idx])
    if (ans %in% ids) return(ans)
    cat("  Enter a number 0..", length(ids), " (or ?N for examples).\n", sep = "")
  }
}

# ------------------------------------------------------------------------------
# 4. CODE GENERATOR (MAPS EXERCISE + DATA -> COPY-PASTE R CODE USING R/ FORMULAS)
# ------------------------------------------------------------------------------
#' Build copy-paste R code block for any exercise type and collected arguments
#' @noRd
.pipsa_ew_build_code <- function(id, ex, d, subtype = NULL) {
  has <- function(nm) !is.null(ex[[nm]])
  arg_str <- function(nms) {
    parts <- character()
    for (nm in nms) {
      if (has(nm)) parts <- c(parts, paste0(nm, " = ", .pipsa_ew_fmt(ex[[nm]])))
    }
    paste(parts, collapse = ", ")
  }
  val_or_q <- function(nm) if (has(nm)) .pipsa_ew_fmt(ex[[nm]]) else "?"
  why <- character()
  fns_used <- character()
  lines <- c("options(digits = 15)")

  if (id == "ch4_events2") {
    fns_used <- "pipsa_events_solve"
    why <- "Solves any 2-event system (union, intersection, conditionals, 2-stage tree, independence)."
    lines <- c(lines, paste0("res <- pipsa_events_solve(", arg_str(names(ex)), ")"), "pipsa_show(res)")
  } else if (id == "ch4_events3") {
    fns_used <- "pipsa_events3"
    why <- "Inclusion-exclusion for 3 events A, B, C."
    lines <- c(lines, paste0("res <- pipsa_events3(", arg_str(names(ex)), ")"), "pipsa_show(res)")
  } else if (id == "ch4_bayes") {
    if (has("missing_prior") || has("total_p")) {
      fns_used <- "pipsa_solve_missing_cond"
      why <- "Total probability is given; solving for the unknown conditional P(D | A_k)."
      lines <- c(lines, paste0("res <- pipsa_solve_missing_cond(", arg_str(c("known_priors", "known_conds", "missing_prior", "total_p")), ")"), "pipsa_show(res)")
    } else {
      fns_used <- "pipsa_bayes"
      why <- "Partition of causes with priors and conditional rates -> Total Probability + Bayes."
      lines <- c(lines, paste0("res <- pipsa_bayes(", arg_str(c("priors", "conds", "names")), ")"), "pipsa_show(res)")
    }
  } else if (id == "ch4_bayes_binom") {
    fns_used <- "pipsa_bayes_binomial"
    why <- "Repeated independent trials from the SAME unknown source -> Binomial likelihood inside Bayes."
    lines <- c(lines, paste0("res <- pipsa_bayes_binomial(", arg_str(c("priors", "rates", "n", "k_min", "k_max", "names")), ")"), "pipsa_show(res)")
  } else if (id == "ch4_diagnostic") {
    fns_used <- "pipsa_diagnostic_test"
    why <- "Diagnostic test: P(+), P(-), PPV = P(Sick|+), NPV = P(Healthy|-)."
    lines <- c(lines, paste0("res <- pipsa_diagnostic_test(", arg_str(c("prevalence", "sensitivity", "specificity")), ")"), "pipsa_show(res)")
  } else if (id == "ch4_counting") {
    fns_used <- "pipsa_counting"
    why <- "General counting formula (variations, permutations, anagrams, combinations)."
    lines <- c(lines, paste0("res <- pipsa_counting(", arg_str(c("n", "k", "order", "repetition", "reps")), ")"), "pipsa_show(res)")
  } else if (id == "ch4_hypergeom") {
    fns_used <- c("pipsa_hypergeom", "pipsa_combination")
    why <- "Sampling WITHOUT replacement from a finite population -> Hypergeometric (+ Laplace possible cases)."
    lines <- c(
      lines,
      paste0("possible_cases <- pipsa_combination(", val_or_q("N"), ", ", val_or_q("n"), ")"),
      paste0("p_exact <- pipsa_hypergeom(N = ", val_or_q("N"), ", K = ", val_or_q("K"), ", n = ", val_or_q("n"), ", k = ", val_or_q("k"), ")"),
      paste0("p_none <- pipsa_hypergeom(N = ", val_or_q("N"), ", K = ", val_or_q("K"), ", n = ", val_or_q("n"), ", k = 0)"),
      "p_at_least_1 <- 1 - p_none",
      paste0("p_2nd_given_1st <- (", val_or_q("K"), " - 1) / (", val_or_q("N"), " - 1)"),
      "pipsa_show(list(possible_cases = possible_cases, p_exact = p_exact, p_none = p_none, p_at_least_1 = p_at_least_1, p_2nd_given_1st = p_2nd_given_1st))"
    )
  } else if (id == "ch4_urn_draws") {
    if (has("a_fav") || has("b_fav")) {
      fns_used <- "pipsa_urn_transfer"
      why <- "Transferring 1 ball from Urn A to Urn B, then drawing from Urn B."
      lines <- c(lines, paste0("res <- pipsa_urn_transfer(", arg_str(c("a_fav", "a_other", "b_fav", "b_other")), ")"), "pipsa_show(res)")
    } else {
      fns_used <- "pipsa_urn_draws"
      why <- "Two consecutive draws from an urn (with or without replacement)."
      lines <- c(lines, paste0("res <- pipsa_urn_draws(", arg_str(c("fav", "other", "replace")), ")"), "pipsa_show(res)")
    }
  } else if (id == "ch4_reliability") {
    if (has("target")) {
      fns_used <- "pipsa_min_trials"
      why <- "Smallest n such that P(X >= k) >= target."
      lines <- c(lines, paste0("res <- pipsa_min_trials(", arg_str(c("p", "target", "k")), ")"), "pipsa_show(res)")
    } else {
      fns_used <- "pipsa_system_reliability"
      why <- "Independent components in series, parallel, and k-of-n."
      lines <- c(lines, paste0("res <- pipsa_system_reliability(", arg_str(c("p", "k")), ")"), "pipsa_show(res)")
    }
  } else if (id == "ch4_table") {
    fns_used <- "pipsa_table_prob"
    why <- "Joint, marginal, union, and conditional probabilities from a 2-way table."
    lines <- c(lines, paste0("res <- pipsa_table_prob(", arg_str(c("tab", "row", "col")), ")"), "pipsa_show(res)")
  } else if (id == "ch5_disc_table") {
    fns_used <- c("pipsa_gen_prob_dist", "pipsa_discrete_popstats", "pipsa_discrete_interval_prob")
    why <- "Builds discrete distribution table + F(x), computes all moments/quantiles, and interval probability."
    lines <- c(
      lines,
      paste0("tbl <- pipsa_gen_prob_dist(x = ", val_or_q("x"), ", p = ", val_or_q("p"), ", cumulative = TRUE)"),
      "print(tbl)",
      "stats <- pipsa_discrete_popstats(tbl)",
      "pipsa_show(stats)"
    )
    if (has("a") || has("b")) {
      lines <- c(
        lines,
        paste0("p_int <- pipsa_discrete_interval_prob(tbl, ", arg_str(c("a", "b", "include_a", "include_b")), ")"),
        "pipsa_show(p_int, 'Interval probability:')"
      )
    }
  } else if (id == "ch5_disc_find_k") {
    fns_used <- "pipsa_discrete_find_k"
    why <- "Solves sum(const + coef * k) = 1 and computes full discrete popstats."
    lines <- c(lines, paste0("res <- pipsa_discrete_find_k(", arg_str(c("x", "const", "coef")), ")"), "pipsa_show(res$k, 'k:')", "print(res$table)", "pipsa_show(res$stats)")
  } else if (id == "ch5_disc_model") {
    mod <- if (has("model") && is.character(d$model)) tolower(d$model) else if (has("lambda")) "poisson" else if (has("r")) "negbinom" else if (has("n") && has("p")) "binomial" else if (has("p")) "geometric" else "uniform"
    if (mod == "negbinom") {
      fns_used <- "pipsa_negbinom"
      why <- "Negative Binomial (Pascal): trial number of the r-th success."
      lines <- c(lines, paste0("res <- pipsa_negbinom(", arg_str(c("r", "p", "n")), ")"), "pipsa_show(res)")
    } else {
      fns_used <- "pipsa_disc_dist"
      why <- paste0("Discrete model '", mod, "' via pipsa_disc_dist() (returns moments, PMF, and $prob_interval).")
      m_args <- switch(mod,
        binomial = arg_str(c("n", "p")),
        poisson = arg_str("lambda"),
        geometric = arg_str("p"),
        bernoulli = arg_str("p"),
        uniform = arg_str(c("a", "b")),
        ""
      )
      lines <- c(
        lines,
        paste0("m <- pipsa_disc_dist(\"", mod, "\"", if (nzchar(m_args)) paste0(", ", m_args) else "", ")"),
        "pipsa_show(m$metrics)"
      )
      if ((has("a") || has("b")) && mod != "uniform") {
        lines <- c(
          lines,
          paste0("p_int <- m$prob_interval(", arg_str(c("a", "b", "include_a", "include_b")), ")"),
          "pipsa_show(p_int, 'Interval probability:')"
        )
      }
    }
  } else if (id == "ch5_disc_approx") {
    if (has("lambda") && !has("n")) {
      fns_used <- "pipsa_approx_poisson"
      why <- "Poisson approximated by Normal N(lambda, sqrt(lambda)) + continuity correction (valid when lambda > 10)."
      lines <- c(lines, paste0("res <- pipsa_approx_poisson(", arg_str(c("lambda", "a", "b", "include_a", "include_b")), ")"), "pipsa_show(res)")
    } else {
      fns_used <- "pipsa_approx_binomial"
      why <- "Binomial with n > 30: Normal + continuity correction if np >= 5 and nq >= 5, else Poisson (course rule, as in pipsa_approx_binomial())."
      lines <- c(lines, paste0("res <- pipsa_approx_binomial(", arg_str(c("n", "p", "a", "b", "include_a", "include_b")), ")"), "pipsa_show(res)")
    }
  } else if (id == "ch5_linear_rv") {
    fns_used <- "pipsa_linear_rv"
    why <- "Mean, variance, SD (and Normal probability if bounds given) of Y = aX + b or sum(c_i X_i) + b."
    lines <- c(lines, paste0("res <- pipsa_linear_rv(", arg_str(names(ex)), ")"), "pipsa_show(res)")
  } else if (id == "ch5_cont_pdf_cdf") {
    if (has("g")) {
      fns_used <- c("pipsa_find_k_scale", "pipsa_cont_cdf", "pipsa_cont_popstats")
      why <- "Density has unknown scale constant k: first solve k = 1/integral(g), then build f, F, moments, and probabilities."
      lines <- c(
        lines,
        paste0("g <- ", val_or_q("g")),
        paste0("k <- pipsa_find_k_scale(g, lower = ", val_or_q("lower"), ", upper = ", val_or_q("upper"),
               if (has("breaks")) paste0(", breaks = ", .pipsa_ew_fmt(ex$breaks)) else "", ")"),
        "pipsa_show(k, 'Constant k:')",
        "f <- function(x) k * g(x)",
        paste0("F_cdf <- pipsa_cont_cdf(f, lower = ", val_or_q("lower"), ", upper = ", val_or_q("upper"),
               if (has("breaks")) paste0(", breaks = ", .pipsa_ew_fmt(ex$breaks)) else "", ")"),
        paste0("stats <- pipsa_cont_popstats(f, lower = ", val_or_q("lower"), ", upper = ", val_or_q("upper"),
               if (has("breaks")) paste0(", breaks = ", .pipsa_ew_fmt(ex$breaks)) else "", ")"),
        "pipsa_show(stats)"
      )
    } else if (has("cdf") && !has("pdf")) {
      fns_used <- c("pipsa_cont_pdf_from_cdf", "pipsa_cont_popstats", "pipsa_cont_prob", "pipsa_cont_quantile")
      why <- "CDF F(x) is given: differentiate numerically for f(x), then compute moments, probabilities, and quantiles."
      lines <- c(
        lines,
        paste0("F_cdf <- ", val_or_q("cdf")),
        paste0("f <- pipsa_cont_pdf_from_cdf(F_cdf, lower = ", val_or_q("lower"), ", upper = ", val_or_q("upper"), ")"),
        paste0("stats <- pipsa_cont_popstats(f, lower = ", val_or_q("lower"), ", upper = ", val_or_q("upper"), ")"),
        "pipsa_show(stats)"
      )
    } else {
      fns_used <- c("pipsa_cont_cdf", "pipsa_cont_popstats", "pipsa_cont_prob", "pipsa_cont_quantile")
      why <- "Density f(x) is fully given: build F(x) and compute moments, probabilities, and quantiles."
      lines <- c(
        lines,
        paste0("f <- ", val_or_q("pdf")),
        paste0("F_cdf <- pipsa_cont_cdf(f, lower = ", val_or_q("lower"), ", upper = ", val_or_q("upper"),
               if (has("breaks")) paste0(", breaks = ", .pipsa_ew_fmt(ex$breaks)) else "", ")"),
        paste0("stats <- pipsa_cont_popstats(f, lower = ", val_or_q("lower"), ", upper = ", val_or_q("upper"),
               if (has("breaks")) paste0(", breaks = ", .pipsa_ew_fmt(ex$breaks)) else "", ")"),
        "pipsa_show(stats)"
      )
    }
    if (has("a") || has("b")) {
      fns_used <- unique(c(fns_used, "pipsa_cont_prob"))
      lines <- c(lines, paste0("p_ab <- pipsa_cont_prob(F_cdf, a = ", if (has("a")) .pipsa_ew_fmt(ex$a) else "-Inf", ", b = ", if (has("b")) .pipsa_ew_fmt(ex$b) else "Inf", ")"), "pipsa_show(p_ab, 'P(a <= X <= b):')")
    }
    if (has("q")) {
      fns_used <- unique(c(fns_used, "pipsa_cont_quantile"))
      lines <- c(lines, paste0("q_val <- pipsa_cont_quantile(F_cdf, p = ", .pipsa_ew_fmt(ex$q), ", lower = ", val_or_q("lower"), ", upper = ", val_or_q("upper"), ")"), "pipsa_show(q_val, 'Quantile:')")
    }
    if (has("ev_a") || has("ev_b") || has("cond_a") || has("cond_b")) {
      fns_used <- unique(c(fns_used, "pipsa_cont_cond_prob"))
      lines <- c(
        lines,
        paste0("p_cond <- pipsa_cont_cond_prob(F_cdf, ev_a = ", if (has("ev_a")) .pipsa_ew_fmt(ex$ev_a) else "-Inf",
               ", ev_b = ", if (has("ev_b")) .pipsa_ew_fmt(ex$ev_b) else "Inf",
               ", cond_a = ", if (has("cond_a")) .pipsa_ew_fmt(ex$cond_a) else "-Inf",
               ", cond_b = ", if (has("cond_b")) .pipsa_ew_fmt(ex$cond_b) else "Inf", ")"),
        "pipsa_show(p_cond, 'Conditional P(A | B):')"
      )
    }
    if (has("lin_a") || has("lin_b")) {
      fns_used <- unique(c(fns_used, "pipsa_linear_rv"))
      lines <- c(
        lines,
        paste0("lin_Y <- pipsa_linear_rv(a = ", if (has("lin_a")) .pipsa_ew_fmt(ex$lin_a) else "1",
               ", b = ", if (has("lin_b")) .pipsa_ew_fmt(ex$lin_b) else "0",
               ", mean_x = stats$expectedval, var_x = stats$variance)"),
        "pipsa_show(lin_Y, 'Linear transform Y = aX + b:')"
      )
    }
  } else if (id == "ch5_cont_2k") {
    fns_used <- c("pipsa_cont_find_2k", "pipsa_cont_popstats")
    why <- "2x2 linear system for (k1, k2) in f(x) = k1*g1(x) + k2*g2(x)."
    lines <- c(
      lines,
      paste0("sol <- pipsa_cont_find_2k(", arg_str(names(ex)), ")"),
      "pipsa_show(list(k1 = sol$k1, k2 = sol$k2))",
      paste0("stats <- pipsa_cont_popstats(sol$pdf, lower = ", val_or_q("lower"), ", upper = ", val_or_q("upper"), ")"),
      "pipsa_show(stats)"
    )
  } else if (id == "ch5_cont_unif_exp") {
    if (has("rate") || has("mean")) {
      fns_used <- "pipsa_cont_exponential"
      why <- "Exponential distribution Exp(lambda) with rate or mean."
      lines <- c(lines, paste0("res <- pipsa_cont_exponential(", arg_str(c("rate", "mean", "lo", "hi", "q")), ")"), "pipsa_show(res)")
    } else {
      fns_used <- "pipsa_cont_uniform"
      why <- "Continuous Uniform U(a, b)."
      lines <- c(lines, paste0("res <- pipsa_cont_uniform(", arg_str(c("a", "b", "lo", "hi", "q")), ")"), "pipsa_show(res)")
    }
  } else if (id == "ch5_normal_prob") {
    fns_used <- "pipsa_normal_prob"
    sig_expr <- if (has("sigma")) .pipsa_ew_fmt(ex$sigma) else if (has("sigma_sq")) paste0("sqrt(", .pipsa_ew_fmt(ex$sigma_sq), ")") else "?"
    why <- "Normal probability P(a <= X <= b) with sigma (remember: sqrt(variance) if variance given!)."
    lines <- c(
      lines,
      paste0("p_val <- pipsa_normal_prob(mu = ", val_or_q("mu"), ", sigma = ", sig_expr,
             if (has("a")) paste0(", a = ", .pipsa_ew_fmt(ex$a)) else "",
             if (has("b")) paste0(", b = ", .pipsa_ew_fmt(ex$b)) else "", ")"),
      "pipsa_show(list(prob = p_val, percent = 100 * p_val))"
    )
    if (has("q")) {
      lines <- c(lines, paste0("q_val <- qnorm(", .pipsa_ew_fmt(ex$q), ", mean = ", val_or_q("mu"), ", sd = ", sig_expr, ")"), "pipsa_show(q_val, 'Percentile:')")
    }
    if (has("N")) {
      lines <- c(lines, paste0("pipsa_show(", .pipsa_ew_fmt(ex$N), " * p_val, 'Expected count out of N:')"))
    }
  } else if (id == "ch5_normal_cutoff") {
    fns_used <- "pipsa_normal_cutoff"
    sig_expr <- if (has("sigma")) .pipsa_ew_fmt(ex$sigma) else if (has("sigma_sq")) paste0("sqrt(", .pipsa_ew_fmt(ex$sigma_sq), ")") else "?"
    why <- "Normal cut-off limits, admitted band, and conditional probability inside the band."
    rest <- arg_str(c("bottom", "top", "value", "N"))
    lines <- c(
      lines,
      paste0("res <- pipsa_normal_cutoff(mu = ", val_or_q("mu"), ", sigma = ", sig_expr, if (nzchar(rest)) paste0(", ", rest) else "", ")"),
      "pipsa_show(res)"
    )
  } else if (id == "ch5_normal_params") {
    if (has("x1") || has("x2")) {
      fns_used <- "pipsa_normal_find_params"
      why <- "Solving for both mu and sigma from two Normal cumulative probabilities."
      lines <- c(lines, paste0("res <- pipsa_normal_find_params(", arg_str(c("x1", "p1", "x2", "p2")), ")"), "pipsa_show(res)")
    } else {
      fns_used <- "pipsa_normal_find_sigma"
      why <- "Solving for sigma from mu and a central interval probability."
      lines <- c(lines, paste0("res <- pipsa_normal_find_sigma(", arg_str(c("mu", "a", "b", "central_prob")), ")"), "pipsa_show(res)")
    }
  } else if (id == "ch5_clt") {
    fns_used <- "pipsa_clt_prob"
    sig_expr <- if (has("sigma")) .pipsa_ew_fmt(ex$sigma) else if (has("sigma_sq")) paste0("sqrt(", .pipsa_ew_fmt(ex$sigma_sq), ")") else "?"
    why <- "Central Limit Theorem for sum or mean of n i.i.d. variables."
    rest <- arg_str(c("n", "mode", "a", "b"))
    lines <- c(
      lines,
      paste0("res <- pipsa_clt_prob(mu = ", val_or_q("mu"), ", sigma = ", sig_expr, if (nzchar(rest)) paste0(", ", rest) else "", ")"),
      "pipsa_show(res)"
    )
  } else if (id == "ch6_estimators") {
    fns_used <- "pipsa_point_estimators"
    why <- "Computes sample mean, quasivariance, biased variance, and optional proportion."
    lines <- c(lines, paste0("res <- pipsa_point_estimators(", arg_str(c("x", "ni")), ")"), "pipsa_show(res)")
  } else if (id == "ch6_sampling") {
    if (has("p") && !has("mu") && !has("sigma") && !has("sigma_sq") && !has("s") && !has("s_sq")) {
      fns_used <- "pipsa_sampling_prop_prob"
      why <- "Sampling distribution of sample proportion p_hat ~ N(p, sqrt(p*(1-p)/n))."
      lines <- c(lines, paste0("res <- pipsa_sampling_prop_prob(", arg_str(c("p", "n", "a", "b")), ")"), "pipsa_show(res)")
    } else if (!has("mu") && (has("sigma_sq") || has("sigma")) && !has("s") && !has("s_sq")) {
      fns_used <- "pipsa_sampling_var_prob"
      why <- "Sampling distribution of sample variance S^2 via Chi-square(n - 1)."
      lines <- c(
        lines,
        paste0("res <- pipsa_sampling_var_prob(", arg_str(c("sigma_sq", "sigma", "n")),
               if (has("a")) paste0(", s2_low = ", .pipsa_ew_fmt(ex$a)) else "",
               if (has("b")) paste0(", s2_high = ", .pipsa_ew_fmt(ex$b)) else "", ")"),
        "pipsa_show(res)"
      )
    } else {
      fns_used <- "pipsa_sampling_mean_prob"
      why <- "Sampling distribution of Xbar (Z if sigma known or n > 30, else Student t_{n-1}). Tip: for P(|Xbar - mu| <= d), pass mu = 0, a = -d, b = d."
      lines <- c(lines, paste0("res <- pipsa_sampling_mean_prob(", arg_str(c("mu", "n", "sigma", "sigma_sq", "s", "s_sq", "a", "b", "N")), ")"), "pipsa_show(res)")
    }
  } else if (id == "ch6_sample_size") {
    if (has("sigma") || has("sigma_sq")) {
      fns_used <- "pipsa_sample_size_mean"
      sig_expr <- if (has("sigma")) .pipsa_ew_fmt(ex$sigma) else paste0("sqrt(", .pipsa_ew_fmt(ex$sigma_sq), ")")
      why <- "Sample size for a population mean CI with margin of error E."
      rest <- arg_str(c("E", "conf", "alpha", "N", "current_n"))
      lines <- c(lines, paste0("res <- pipsa_sample_size_mean(", rest, ", sigma = ", sig_expr, ")"), "pipsa_show(res)")
    } else {
      fns_used <- "pipsa_sample_size_prop"
      why <- "Sample size for a population proportion CI (uses p = 0.5 worst-case if p omitted)."
      lines <- c(lines, paste0("res <- pipsa_sample_size_prop(", arg_str(c("E", "conf", "alpha", "p", "N", "current_n")), ")"), "pipsa_show(res)")
    }
  } else if (id == "ch6_ci_1sample") {
    if (has("successes") || has("p_hat")) {
      fns_used <- "pipsa_ci_proportion"
      why <- "1-sample CI for a population proportion (normal approx)."
      lines <- c(lines, paste0("res <- pipsa_ci_proportion(", arg_str(c("conf", "alpha", "n", "successes", "p_hat")), ")"), "pipsa_show(res)")
    } else if (has("lambda_hat")) {
      fns_used <- "pipsa_ci_poisson"
      why <- "1-sample CI for a Poisson parameter lambda."
      lines <- c(lines, paste0("res <- pipsa_ci_poisson(", arg_str(c("conf", "alpha", "lambda_hat", "n", "x")), ")"), "pipsa_show(res)")
    } else if (identical(subtype, "variance") || (!has("xbar") && !has("x") && (has("s_sq") || has("s")))) {
      fns_used <- "pipsa_ci_variance"
      why <- "1-sample CI for population variance (and SD) via Chi-square(n - 1)."
      lines <- c(lines, paste0("res <- pipsa_ci_variance(", arg_str(c("conf", "alpha", "x", "s", "s_sq", "n", "s_biased")), ")"), "pipsa_show(res)")
    } else {
      fns_used <- "pipsa_ci_mean"
      why <- "1-sample CI for population mean (auto-selects Z if sigma known or n > 30, else Student t_{n-1})."
      lines <- c(lines, paste0("res <- pipsa_ci_mean(", arg_str(c("conf", "alpha", "x", "xbar", "n", "sigma", "sigma_sq", "s", "s_sq", "s_biased", "N")), ")"), "pipsa_show(res)")
      if (has("x")) lines <- c(lines, paste0("pipsa_show(sd(", .pipsa_ew_fmt(ex$x), "), 'Quasi-SD s:')"))
    }
  } else if (id == "ch6_ci_2sample") {
    if (has("succ1") || has("p1")) {
      fns_used <- "pipsa_ci_diff_proportions"
      why <- "CI for difference of two proportions p1 - p2."
      lines <- c(lines, paste0("res <- pipsa_ci_diff_proportions(", arg_str(c("conf", "alpha", "n1", "n2", "p1", "p2", "succ1", "succ2")), ")"), "pipsa_show(res)")
    } else if (identical(subtype, "ratio_var") || (!has("xbar1") && !has("x1") && (has("s1_sq") || has("s1")))) {
      fns_used <- "pipsa_ci_ratio_variances"
      why <- "CI for ratio of two variances sigma1^2 / sigma2^2 via Snedecor F."
      lines <- c(lines, paste0("res <- pipsa_ci_ratio_variances(", arg_str(c("conf", "alpha", "x1", "x2", "s1", "s2", "s1_sq", "s2_sq", "n1", "n2", "s_biased")), ")"), "pipsa_show(res)")
    } else {
      fns_used <- "pipsa_ci_diff_means"
      why <- "CI for difference of two means (auto-selects paired t, Z, pooled t, or Welch t via F-test)."
      lines <- c(lines, paste0("res <- pipsa_ci_diff_means(", arg_str(c("conf", "alpha", "x1", "x2", "xbar1", "xbar2", "n1", "n2", "sigma1", "sigma2", "s1", "s2", "s1_sq", "s2_sq", "paired", "equal_var")), ")"), "pipsa_show(res)")
    }
  } else if (id == "ch6_ht_1sample") {
    fns_used <- "pipsa_ht"
    ht_type <- if (has("successes") || has("p_hat")) "proportion" else if (has("lambda_hat")) "poisson" else if (identical(subtype, "variance") || (!has("xbar") && !has("x") && (has("s_sq") || has("s")))) "variance" else "mean"
    why <- paste0("1-sample hypothesis test for '", ht_type, "' via pipsa_ht() (prints statistic, critical region, p-value, CI, and decision).")
    rest <- arg_str(c("alpha", "alt", "null_value", "x", "xbar", "n", "sigma", "sigma_sq", "s", "s_sq", "s_biased", "successes", "p_hat", "lambda_hat"))
    lines <- c(lines, paste0("res <- pipsa_ht(type = \"", ht_type, "\"", if (nzchar(rest)) paste0(", ", rest) else "", ")"))
  } else if (id == "ch6_ht_2sample") {
    fns_used <- "pipsa_ht"
    ht_type <- if (has("succ1") || has("p1")) "diff_prop" else if (identical(subtype, "ratio_var") || (!has("xbar1") && !has("x1") && (has("s1_sq") || has("s1")))) "ratio_var" else "diff_means"
    why <- paste0("2-sample hypothesis test for '", ht_type, "' via pipsa_ht() (auto F-test for pooled vs Welch when testing diff_means).")
    rest <- arg_str(c("alpha", "alt", "x1", "x2", "xbar1", "xbar2", "n1", "n2", "sigma1", "sigma2", "s1", "s2", "s1_sq", "s2_sq", "succ1", "succ2", "p1", "p2", "paired", "equal_var"))
    lines <- c(lines, paste0("res <- pipsa_ht(type = \"", ht_type, "\"", if (nzchar(rest)) paste0(", ", rest) else "", ")"))
  } else if (id == "ch6_chisq_indep") {
    fns_used <- "pipsa_chisq_independence"
    why <- "Chi-square test of independence / homogeneity on a contingency table."
    lines <- c(lines, paste0("res <- pipsa_chisq_independence(", arg_str(c("tab", "alpha", "conf")), ")"), "print(pipsa_trunc4(res$expected))")
  } else if (id == "ch6_chisq_gof") {
    fns_used <- "pipsa_chisq_gof"
    why <- "Chi-square goodness-of-fit test (auto-merges classes with expected < 5 and adjusts df = k - m - 1)."
    lines <- c(lines, paste0("res <- pipsa_chisq_gof(", arg_str(c("observed", "alpha", "conf", "dist", "probs", "expected", "values", "breaks", "params", "m")), ")"))
  } else if (id == "ch6_power") {
    fns_used <- "pipsa_ht_power"
    p_type <- if (has("sigma")) "mean" else "proportion"
    why <- paste0("Type I error (alpha), Type II error (beta), and Power (1 - beta) for a ", p_type, " test.")
    lines <- c(lines, paste0("res <- pipsa_ht_power(type = \"", p_type, "\", ", arg_str(c("null_value", "alt_value", "n", "alpha", "alt", "sigma")), ")"), "pipsa_show(res)")
  }

  list(id = id, fns = fns_used, why = why, code = lines)
}

#' Print the final copy-paste output block
#' @noRd
.pipsa_ew_print_result <- function(res) {
  cat("\n")
  cat("########################################################################\n")
  cat("# RECOMMENDATION: ", paste(paste0(res$fns, "()"), collapse = " + "), "\n", sep = "")
  cat("# WHY: ", res$why, "\n", sep = "")
  cat("########################################################################\n")
  cat("\n# ============ COPY-PASTE INTO YOUR ACTIVITY FILE ============\n")
  for (ln in res$code) cat(ln, "\n", sep = "")
  cat("# ============================================================\n")
  bundle_fns <- unique(c(res$fns, "pipsa_show"))
  cat("\n# Before submitting your exam file (if not using library(statmethods)):\n")
  cat(paste0("#   bundle(", bundle_fns, ")\n"), "\n", sep = "")
}

# ------------------------------------------------------------------------------
# 5. EXPORTED FUNCTIONS: pipsa_exam_examples() & pipsa_exam_wizard()
# ------------------------------------------------------------------------------

#' Exam examples and search keywords for Chapter 4-6 exercises & parameters
#'
#' Prints detailed exam phrasing examples, search keywords, traps, and hand
#' procedures for any exercise type or parameter in Chapters 4, 5, and 6.
#'
#' @param topic Optional character string: an exercise ID (e.g. `"ch4_bayes"`),
#'   a parameter name (e.g. `"E"`, `"sigma"`, `"alt"`), or free-text keywords
#'   (e.g. `"welch"`, `"defectuoso"`, `"median"`). If `NULL`, lists all 32
#'   exercise types.
#' @return Invisibly, the matched exercise IDs or parameter info.
#' @examples
#' pipsa_exam_examples()
#' pipsa_exam_examples("bayes")
#' pipsa_exam_examples("E")
#' @export
pipsa_exam_examples <- function(topic = NULL) {
  cat_all <- .pipsa_ew_catalog
  if (is.null(topic) || !nzchar(trimws(topic))) {
    cat("\n[Exam Examples] 32 exercise types (Chapters 4-6). Call pipsa_exam_examples(\"<id or keyword>\"):\n")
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
    .pipsa_ew_briefing(topic)
    return(invisible(topic))
  }
  if (topic %in% names(.pipsa_ew_params)) {
    .pipsa_ew_param_help(topic)
    return(invisible(.pipsa_ew_params[[topic]]))
  }
  hits <- .pipsa_ew_search(topic, cat_all)
  if (!length(hits)) {
    cat("\nNo matches for '", topic, "'. Run pipsa_exam_examples() to see all topics.\n", sep = "")
    return(invisible(character()))
  }
  cat("\nFound ", length(hits), " matching exercise type(s) for '", topic, "':\n", sep = "")
  for (id in utils::head(hits, 4)) .pipsa_ew_briefing(id)
  invisible(hits)
}

#' Keyword-Driven Exam Wizard (Chapters 4, 5, and 6)
#'
#' Interactive and one-line exam assistant for Chapters 4, 5, and 6 of
#' Statistical Methods. Starts by asking for **keywords** from the exam
#' statement (English or Spanish), narrows down if multiple exercise types
#' match, prints a complete exam briefing (examples, traps, hand procedure),
#' guides you through the parameters (type `?` at ANY prompt for exam phrasing
#' examples!), and outputs a ready-to-paste R code block using the
#' `statmethods` chapter 4-6 formulas.
#'
#' @param exercise Optional character string: either an exact exercise ID (e.g.
#'   `"ch4_bayes"`, `"ch6_ci_1sample"`) or free-text keywords (e.g.
#'   `"two means welch"`, `"seguro 6 meses"`, `"goodness of fit normal"`).
#'   Leave `NULL` in an interactive session to start the keyword prompt.
#' @param ... Optional named data arguments (e.g. `mu = 40, sigma = 6, a = 38, b = 45`)
#'   for non-interactive / one-line code generation.
#' @param subtype Optional disambiguator when needed (e.g. `"variance"` or
#'   `"ratio_var"`).
#' @return Invisibly, a list with `$id`, `$fns`, `$why`, and `$code` (character
#'   vector of copy-pasteable R lines).
#' @examples
#' # Interactive keyword-driven mode:
#' # pipsa_exam_wizard()
#'
#' # One-line mode with keywords + data:
#' pipsa_exam_wizard("ch5_normal_prob", mu = 40, sigma = 6, a = 38, b = 45, N = 300)
#' pipsa_exam_wizard("ch4_bayes_binom", priors = c(0.4, 0.6), rates = c(0.02, 0.01), n = 6, k_min = 1, k_max = 6)
#' pipsa_exam_wizard("ch6_sample_size", E = 2, conf = 0.95, sigma = 7)
#' @export
pipsa_exam_wizard <- function(exercise = NULL, ..., subtype = NULL) {
  cat_all <- .pipsa_ew_catalog
  env <- parent.frame()

  # ---- One-line / non-interactive mode when data (...) is supplied ----
  if (...length() > 0) {
    if (is.null(exercise) || !nzchar(trimws(exercise))) {
      stop("Provide an exercise ID or keywords as the first argument, e.g. pipsa_exam_wizard(\"ci mean\", xbar = 5, n = 20, s = 2)", call. = FALSE)
    }
    id <- if (exercise %in% names(cat_all)) {
      exercise
    } else {
      hits <- .pipsa_ew_search(exercise, cat_all)
      if (!length(hits)) stop("No exercise matched '", exercise, "'. Run pipsa_exam_examples() to see all IDs.", call. = FALSE)
      if (length(hits) > 1) {
        stop(
          "'", exercise, "' matches several exercises: ",
          paste(utils::head(hits, 4), collapse = ", "),
          ". Pass the exact ID as the first argument.",
          call. = FALSE
        )
      }
      hits[1]
    }
    d <- list(...)
    ex <- as.list(substitute(list(...)))[-1]
    .pipsa_ew_briefing(id)
    res <- .pipsa_ew_build_code(id, ex, d, subtype = subtype)
    .pipsa_ew_print_result(res)
    return(invisible(res))
  }

  # ---- Non-interactive with no data: print briefing / search results ----
  if (!interactive()) {
    if (is.null(exercise)) {
      return(pipsa_exam_examples())
    }
    return(pipsa_exam_examples(exercise))
  }

  # ---- Interactive keyword-driven mode ----
  cat("\n========================================================================\n")
  cat(" STATMETHODS EXAM WIZARD (Chapters 4, 5, and 6)\n")
  cat("========================================================================\n")
  cat(" Enter keywords from your exam question (English OR Spanish),\n")
  cat(" e.g. 'bayes defective', 'seguro 6 meses', 'welch', 'normal limits'.\n")
  cat(" Leave blank to browse by chapter; type 'q' to quit.\n")

  id <- NULL
  repeat {
    if (is.null(exercise)) {
      q_in <- .pipsa_ew_read("\nKeywords (or Enter to browse by chapter): ")
    } else {
      q_in <- exercise
      exercise <- NULL
    }
    if (tolower(q_in) %in% c("q", "quit", "exit")) return(invisible(NULL))

    if (!nzchar(q_in)) {
      ch_in <- .pipsa_ew_read("Chapter (4, 5, 6, or Enter for all): ")
      chs <- if (ch_in %in% c("4", "5", "6")) as.integer(ch_in) else 4:6
      cand <- names(cat_all)[vapply(cat_all, `[[`, numeric(1), "ch") %in% chs]
      id <- .pipsa_ew_choose_type(cand, "Select an exercise type:")
      if (!is.null(id)) break
      next
    }

    if (q_in %in% names(cat_all)) {
      id <- q_in
      break
    }

    hits <- .pipsa_ew_search(q_in, cat_all)
    if (!length(hits)) {
      cat("  No direct match for '", q_in, "'. Try another word (e.g. machine, normal, interval, test, table).\n", sep = "")
      next
    }
    if (length(hits) == 1) {
      cat("  Matched: [Ch.", cat_all[[hits[1]]]$ch, "] ", cat_all[[hits[1]]]$title, "\n", sep = "")
      ok <- .pipsa_ew_read("  Use this one? (Enter = yes, n = search again): ")
      if (!tolower(ok) %in% c("n", "no")) {
        id <- hits[1]
        break
      }
      next
    }
    # Multiple matches: let the user narrow down (with ?N preview!)
    id <- .pipsa_ew_choose_type(
      utils::head(hits, 8),
      sprintf("Found %d matches for '%s' (best first). Pick one:", length(hits), q_in)
    )
    if (!is.null(id)) break
  }

  # ---- Show full exam briefing for the chosen exercise ----
  .pipsa_ew_briefing(id)

  # ---- Collect parameters (every prompt supports '?' for exam examples) ----
  e <- cat_all[[id]]
  ex <- list()
  d <- list()
  cat("Enter the values from your statement (type '?' at any prompt for examples):\n")
  for (nm in e$fields) {
    ans <- .pipsa_ew_ask_param(nm, env = env)
    if (ans$given) {
      ex[[nm]] <- ans$expr
      d[[nm]] <- ans$val
    }
  }

  # ---- Build & print copy-pasteable R code ----
  res <- .pipsa_ew_build_code(id, ex, d, subtype = subtype)
  .pipsa_ew_print_result(res)
  invisible(res)
}
