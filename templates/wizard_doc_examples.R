# ==============================================================================
# Invented exam scenarios & exact pipsa_wizard() inputs for all 74 statements
# in R/wizard.R (.pipsa_wiz_goals).
#
# Loaded by make_pendrive.R when building the dedicated Wizard Guide section
# of documentation.html. Every call here is valid R and tested against
# pipsa_wizard().
# ==============================================================================

wizard_doc_examples <- list(
  # ---- CHAPTER 4 (1..15) ----
  "1" = list(
    question = "A DevOps team creates 4-character deployment tags using the 26 uppercase letters without repeating any letter. How many distinct tags are possible?",
    keywords = "counting arrangements password",
    call = "pipsa_wizard(\"counting\", n = 26, k = 4, order = TRUE, repetition = FALSE)"
  ),
  "2" = list(
    question = "How many distinct 8-character strings can be formed by rearranging all letters of the word 'DATABASE' (3 A's, 1 D, 1 T, 1 B, 1 S, 1 E)?",
    keywords = "anagram permutations repetition",
    call = "pipsa_wizard(\"counting\", n = 8, reps = c(3, 1, 1, 1, 1, 1))"
  ),
  "3" = list(
    question = "A rack holds 15 SSD drives, of which 4 have worn-out sectors. A technician pulls 3 drives at random without replacement. What is the probability that exactly 2 are worn out?",
    keywords = "without replacement hypergeometric faulty",
    call = "pipsa_wizard(\"hypergeometric\", N = 15, K = 4, n = 3, k = 2)"
  ),
  "4" = list(
    question = "A box contains 8 USB-C cables and 5 HDMI cables. Two cables are picked one after another without replacement. Find P(both USB-C), P(second is USB-C), and P(first USB-C | second USB-C).",
    keywords = "two draws urn without replacement",
    call = "pipsa_wizard(\"urn\", fav = 8, other = 5, replace = FALSE)"
  ),
  "5" = list(
    question = "Tray A has 6 working and 4 faulty sensors; Tray B has 5 working and 7 faulty sensors. One random sensor is moved from Tray A to Tray B, then one is drawn from Tray B. What is P(working)?",
    keywords = "transfer urn A urn B",
    call = "pipsa_wizard(\"urn\", a_fav = 6, a_other = 4, b_fav = 5, b_other = 7)"
  ),
  "6" = list(
    question = "In a CS degree, 70% of students use Linux (A), 45% use Docker (B), and 35% use both. Find P(at least one), P(Docker | Linux), and check if A and B are independent.",
    keywords = "two events union independent",
    call = "pipsa_wizard(\"events\", pA = 0.70, pB = 0.45, pAB = 0.35)"
  ),
  "7" = list(
    question = "A CI build passes stage 1 with probability 0.80. If stage 1 passes, stage 2 passes with probability 0.90; if stage 1 fails, stage 2 still passes (fallback) with probability 0.25. Find P(both pass) and P(stage 1 passed | stage 2 passed).",
    keywords = "two-stage tree conditional events",
    call = "pipsa_wizard(\"events\", pA = 0.80, pB_given_A = 0.90, pB_given_notA = 0.25)"
  ),
  "8" = list(
    question = "Among 200 developers surveyed: 110 know Python (A), 95 know Java (B), 80 know C++ (C); 50 know A&B, 40 know A&C, 35 know B&C, and 20 know all three. How many know none of the three?",
    keywords = "three events inclusion exclusion",
    call = "pipsa_wizard(\"three_events\", pA = 110, pB = 95, pC = 80, pAB = 50, pAC = 40, pBC = 35, pABC = 20, total = 200)"
  ),
  "9" = list(
    question = "A 2x2 table records OS (row 1 = Linux, row 2 = Windows) vs Bug severity (col 1 = Critical, col 2 = Minor): counts are (18, 82) for Linux and (25, 75) for Windows. Find P(Linux and Critical) and P(Critical | Linux).",
    keywords = "two-way table marginal conditional",
    call = "pipsa_wizard(\"table\", tab = matrix(c(18, 82, 25, 75), nrow = 2, byrow = TRUE), row = 1, col = 1)"
  ),
  "10" = list(
    question = "Three microservices handle 50%, 35%, and 15% of traffic, with timeout rates of 1%, 3%, and 6% respectively. Find overall P(timeout) and P(Microservice 3 | timeout).",
    keywords = "bayes total probability microservice",
    call = "pipsa_wizard(\"bayes\", priors = c(0.50, 0.35, 0.15), conds = c(0.01, 0.03, 0.06), names = c(\"M1\", \"M2\", \"M3\"))"
  ),
  "11" = list(
    question = "A malware scanner screens emails where 4% are malicious. It flags 96% of malicious emails (sensitivity) and clears 92% of clean emails (specificity). Find P(malicious | flagged).",
    keywords = "diagnostic sensitivity specificity prevalence",
    call = "pipsa_wizard(\"bayes\", prevalence = 0.04, sensitivity = 0.96, specificity = 0.92)"
  ),
  "12" = list(
    question = "Three factories supply 40%, 35%, and 25% of keyboards. Factories 1 and 2 have defect rates of 2% and 4%. Overall 3.7% of keyboards are defective. What is Factory 3's defect rate?",
    keywords = "bayes missing conditional rate",
    call = "pipsa_wizard(\"bayes\", known_priors = c(0.40, 0.35), known_conds = c(0.02, 0.04), missing_prior = 0.25, total_p = 0.037)"
  ),
  "13" = list(
    question = "A cloud region has 70% Standard nodes (1% hourly crash) and 30% Spot nodes (5% hourly crash). One node is monitored for 8 hours and crashes at least once. Find P(at least 1 crash) and P(Spot | >= 1 crash).",
    keywords = "bayes binomial repeated same source",
    call = "pipsa_wizard(\"bayes\", priors = c(0.70, 0.30), rates = c(0.01, 0.05), n = 8, k_min = 1, k_max = 8, names = c(\"Standard\", \"Spot\"))"
  ),
  "14" = list(
    question = "A backup cluster has 4 independent disks with survival probabilities 0.95, 0.92, 0.90, and 0.88. Find P(all work), P(at least 1 works), and P(at least 3 work).",
    keywords = "system reliability series parallel",
    call = "pipsa_wizard(\"reliability\", p = c(0.95, 0.92, 0.90, 0.88), k = 3)"
  ),
  "15" = list(
    question = "Each automated security probe has a 6% chance of detecting a hidden vulnerability. How many independent probes are needed so the probability of detecting it at least once is >= 0.99?",
    keywords = "minimum trials target probability",
    call = "pipsa_wizard(\"reliability\", p = 0.06, target = 0.99, k = 1)"
  ),

  # ---- CHAPTER 5: DISCRETE (16..25) ----
  "16" = list(
    question = "A batch of 25 IoT sensors is tested; each sensor independently passes with probability 0.92 (fails with 0.08). Find the probability that between 1 and 3 sensors fail.",
    keywords = "binomial successes n trials",
    call = "pipsa_wizard(\"discrete\", model = \"binomial\", n = 25, p = 0.08, a = 1, b = 3)"
  ),
  "17" = list(
    question = "An API gateway logs an average of 4.5 rate-limit violations per minute. What is the probability of seeing at least 6 violations in a 1-minute window?",
    keywords = "poisson rate per minute",
    call = "pipsa_wizard(\"discrete\", model = \"poisson\", lambda = 4.5, a = 6)"
  ),
  "18" = list(
    question = "A flaky integration test fails with probability 0.15 on each run. What is the expected number of runs until the first failure, and P(first failure on run 4)?",
    keywords = "geometric first success",
    call = "pipsa_wizard(\"discrete\", model = \"geometric\", p = 0.15, a = 4, b = 4)"
  ),
  "19" = list(
    question = "A single HTTP request has probability 0.03 of returning a 500 error. Find the mean and variance of the indicator variable X (1 = error, 0 = ok).",
    keywords = "bernoulli single trial",
    call = "pipsa_wizard(\"discrete\", model = \"bernoulli\", p = 0.03)"
  ),
  "20" = list(
    question = "A load balancer assigns an incoming session uniformly at random to server ID 1, 2, ..., 8. Find the mean, variance, and P(server ID <= 3).",
    keywords = "discrete uniform equally likely",
    call = "pipsa_wizard(\"discrete\", model = \"uniform\", a = 1, b = 8)"
  ),
  "21" = list(
    question = "Each cold call converts with probability 0.20. What is the probability that the 3rd conversion happens on the 12th call, and what is the expected number of calls?",
    keywords = "negative binomial pascal r-th success",
    call = "pipsa_wizard(\"discrete\", model = \"negbinom\", r = 3, p = 0.20, n = 12)"
  ),
  "22" = list(
    question = "The number of support tickets X per shift takes values 0, 1, 2, 3, 4 with probabilities 0.15, 0.25, 0.30, 0.20, 0.10. Find E[X], Var(X), median, and P(1 <= X <= 3).",
    keywords = "discrete table probability mass function",
    call = "pipsa_wizard(\"discrete\", x = 0:4, p = c(0.15, 0.25, 0.30, 0.20, 0.10), a = 1, b = 3)"
  ),
  "23" = list(
    question = "A discrete variable X on {1, 2, 3, 4} has P(X = x) = k * (2x - 1). Find k, the probability table, E[X], and Var(X).",
    keywords = "discrete find k constant",
    call = "pipsa_wizard(\"discrete\", x = 1:4, coef = c(1, 3, 5, 7), ask = \"find_k\")"
  ),
  "24" = list(
    question = "In 400 independent packet transmissions, each packet has probability 0.02 of being corrupted. Approximate P(X >= 12) using the appropriate limit law.",
    keywords = "approximate binomial large n",
    call = "pipsa_wizard(\"discrete\", n = 400, p = 0.02, a = 12, ask = \"approx\")"
  ),
  "25" = list(
    question = "A web server receives Poisson(lambda = 64) requests per second. Using the Normal approximation with continuity correction, find P(X >= 75).",
    keywords = "approximate poisson continuity correction",
    call = "pipsa_wizard(\"discrete\", lambda = 64, a = 75, ask = \"approx\")"
  ),

  # ---- CHAPTER 5: CONTINUOUS, NORMAL, LINEAR, CLT (26..46) ----
  "26" = list(
    question = "Given continuous density f(x) = 3x^2 on [0, 1], compute P(0.2 <= X <= 0.7).",
    keywords = "continuous density probability interval",
    call = "pipsa_wizard(\"continuous\", pdf = f, lower = 0, upper = 1, a = 0.2, b = 0.7, ask = \"prob\")"
  ),
  "27" = list(
    question = "Given f(x) = x/2 on [0, 2], compute the conditional probability P(X <= 1.5 | X >= 0.5).",
    keywords = "continuous conditional probability density",
    call = "pipsa_wizard(\"continuous\", pdf = f, lower = 0, upper = 2, ev_a = 0, ev_b = 1.5, cond_a = 0.5, cond_b = 2, ask = \"cond_prob\")"
  ),
  "28" = list(
    question = "Given f(x) = 3x^2 on [0, 1], find the 80th percentile (value exceeded by 20% of observations).",
    keywords = "continuous quantile percentile median",
    call = "pipsa_wizard(\"continuous\", pdf = f, lower = 0, upper = 1, p = 0.80, ask = \"quantile\")"
  ),
  "29" = list(
    question = "A task duration has density f(x) = 0.5*x on [0, 2]. Compute E[X], Var(X), SD, median, Q1, Q3, IQR, and mode.",
    keywords = "continuous mean variance median mode",
    call = "pipsa_wizard(\"continuous\", pdf = f, lower = 0, upper = 2, ask = \"stats\")"
  ),
  "30" = list(
    question = "A continuous variable on [0, 4] has density f(x) = k * (4x - x^2). Find the normalizing constant k.",
    keywords = "continuous find k normalizing constant",
    call = "pipsa_wizard(\"continuous\", g = g, lower = 0, upper = 4, ask = \"find_k\")"
  ),
  "31" = list(
    question = "On [0, 2], f(x) = k1*x^2 + k2*x with E[X] = 1.4. Find k1 and k2.",
    keywords = "two constants k1 k2 density",
    call = "pipsa_wizard(\"continuous\", g1 = g1, g2 = g2, lower = 0, upper = 2, cond_type = \"mean\", cond_val = 1.4, ask = \"find_2k\")"
  ),
  "32" = list(
    question = "With density f(x) = 2x on [0, 1], find c such that P(0.3 <= X <= c) = 0.50.",
    keywords = "continuous find c target probability",
    call = "pipsa_wizard(\"continuous\", pdf = f, lower = 0, upper = 1, a = 0.3, target_prob = 0.50, ask = \"find_c\")"
  ),
  "33" = list(
    question = "Build the cumulative distribution function F(x) from the piecewise density f(x) on [0, 3] with a breakpoint at x = 2.",
    keywords = "continuous cdf from pdf",
    call = "pipsa_wizard(\"continuous\", pdf = f, lower = 0, upper = 3, breaks = 2, ask = \"cdf\")"
  ),
  "34" = list(
    question = "Given F(x) = 1 - exp(-0.5*x) for x >= 0, recover the density f(x) numerically.",
    keywords = "continuous pdf from cdf",
    call = "pipsa_wizard(\"continuous\", cdf = F_fn, lower = 0, upper = Inf, ask = \"pdf\")"
  ),
  "35" = list(
    question = "A density is f(x) = x^2 on [0, 1] and f(x) = 1 on [1, k]. Find the upper support endpoint k so total area equals 1.",
    keywords = "unknown upper limit support endpoint",
    call = "pipsa_wizard(\"continuous\", pdf = f, lower = 0, ask = \"support\")"
  ),
  "36" = list(
    question = "A shuttle bus arrives uniformly every 12 minutes, X ~ U(0, 12). Find the mean, SD, IQR, and P(3 <= X <= 9).",
    keywords = "continuous uniform waiting bus",
    call = "pipsa_wizard(\"unif_exp\", a = 0, b = 12, lo = 3, hi = 9, ask = \"uniform\")"
  ),
  "37" = list(
    question = "Time between server crashes is Exponential with mean 20 hours. Find P(no crash in 15 hours), median time, and the 90th percentile.",
    keywords = "exponential lifetime waiting time",
    call = "pipsa_wizard(\"unif_exp\", mean = 20, lo = 15, q = 0.90, ask = \"exponential\")"
  ),
  "38" = list(
    question = "Battery life follows N(mu = 50, sigma = 8) hours. What is P(42 <= X <= 60)?",
    keywords = "normal probability interval",
    call = "pipsa_wizard(\"normal\", mu = 50, sigma = 8, a = 42, b = 60)"
  ),
  "39" = list(
    question = "API response times follow N(mu = 120, sigma = 15) ms. Find the 95th percentile (SLA threshold below which 95% of requests complete).",
    keywords = "normal percentile quantile sla",
    call = "pipsa_wizard(\"normal\", mu = 120, sigma = 15, p = 0.95)"
  ),
  "40" = list(
    question = "Shaft diameters are Normal with mu = 25 mm, and 95% fall in [24.6, 25.4]. Find the standard deviation sigma.",
    keywords = "normal find sigma central interval",
    call = "pipsa_wizard(\"normal\", mu = 25, a = 24.6, b = 25.4, central_prob = 0.95)"
  ),
  "41" = list(
    question = "Exam scores are Normal: 15% of students score <= 45 and 80% score <= 75. Find mu and sigma.",
    keywords = "normal find mu sigma two percentiles",
    call = "pipsa_wizard(\"normal\", x1 = 45, p1 = 0.15, x2 = 75, p2 = 0.80)"
  ),
  "42" = list(
    question = "Job applicant scores ~ N(65, 10). The bottom 20% are rejected and the top 10% are fast-tracked. Find the standard-track cut-offs and P(score > 70 | standard-track) out of 400 applicants.",
    keywords = "normal cutoff admitted band top bottom",
    call = "pipsa_wizard(\"normal\", mu = 65, sigma = 10, bottom = 0.20, top = 0.10, value = 70, N = 400, ask = \"cutoff\")"
  ),
  "43" = list(
    question = "Processing time X has E[X] = 2.5 s and Var(X) = 0.4 s^2. Total billing cost is Y = 3X + 5. Find E[Y], Var(Y), and SD(Y).",
    keywords = "linear transformation Y = aX + b",
    call = "pipsa_wizard(\"linear\", a = 3, b = 5, mean_x = 2.5, var_x = 0.4)"
  ),
  "44" = list(
    question = "Algorithm A runtime ~ N(52, 4^2) and independent Algorithm B runtime ~ N(48, 3^2). Find P(A is faster than B) = P(A - B < 0).",
    keywords = "linear combination two independent normals",
    call = "pipsa_wizard(\"linear\", coef = c(1, -1), means = c(52, 48), vars = c(16, 9), normal_b = 0)"
  ),
  "45" = list(
    question = "Each parcel weighs mu = 4.2 kg, sigma = 0.8 kg. A van carries 50 parcels. What is the probability the total load exceeds 220 kg?",
    keywords = "clt sum total weight capacity",
    call = "pipsa_wizard(\"clt\", mu = 4.2, sigma = 0.8, n = 50, mode = \"sum\", a = 220)"
  ),
  "46" = list(
    question = "Each database query takes mu = 18 ms, sigma = 5 ms. Over 64 queries, what is P(average query time > 19 ms)?",
    keywords = "clt mean average of n",
    call = "pipsa_wizard(\"clt\", mu = 18, sigma = 5, n = 64, mode = \"mean\", a = 19)"
  ),

  # ---- CHAPTER 6: ESTIMATION, SAMPLING, SAMPLE SIZE, CI, HT, POWER, CHISQ (47..74) ----
  "47" = list(
    question = "Given a sample of 8 CPU temperatures x = c(62, 65, 64, 68, 61, 66, 63, 67), compute the point estimates of mean and quasivariance.",
    keywords = "point estimators mean quasivariance",
    call = "pipsa_wizard(\"estimate\", x = c(62, 65, 64, 68, 61, 66, 63, 67))"
  ),
  "48" = list(
    question = "Compare three linear estimators of mu: T1 = (X1+X2+X3)/3, T2 = 0.5*X1 + 0.25*X2 + 0.25*X3, T3 = 0.4*X1 + 0.4*X2 + 0.4*X3. Which are unbiased and which is most efficient?",
    keywords = "compare estimators unbiased minimum variance",
    call = "pipsa_wizard(\"estimate\", T1 = c(1/3, 1/3, 1/3), T2 = c(0.5, 0.25, 0.25), T3 = c(0.4, 0.4, 0.4), ask = \"compare\")"
  ),
  "49" = list(
    question = "A normal population has mu = 100 and known sigma = 12. In a sample of n = 36, what is P(97 <= Xbar <= 103)?",
    keywords = "sampling distribution sample mean",
    call = "pipsa_wizard(\"sampling\", mu = 100, sigma = 12, n = 36, a = 97, b = 103, ask = \"mean\")"
  ),
  "50" = list(
    question = "A normal population has variance sigma^2 = 25. In a sample of n = 16, what is the probability that the sample quasivariance S^2 exceeds 35?",
    keywords = "sampling distribution sample variance chi-square",
    call = "pipsa_wizard(\"sampling\", sigma_sq = 25, n = 16, s2_low = 35, ask = \"variance\")"
  ),
  "51" = list(
    question = "In a city, 35% of commuters use public transit. In a random survey of n = 120 commuters, what is P(0.30 <= p_hat <= 0.40)?",
    keywords = "sampling distribution sample proportion",
    call = "pipsa_wizard(\"sampling\", p = 0.35, n = 120, a = 0.30, b = 0.40, ask = \"proportion\")"
  ),
  "52" = list(
    question = "With known population SD sigma = 9 ms, how many measurements are needed for a 95% CI of the mean with margin of error at most 1.5 ms?",
    keywords = "sample size mean margin of error",
    call = "pipsa_wizard(\"sample_size\", E = 1.5, conf = 0.95, sigma = 9)"
  ),
  "53" = list(
    question = "How many users must be surveyed to estimate the click-through proportion within +-3% (E = 0.03) at 95% confidence with no prior estimate (worst-case p = 0.5)?",
    keywords = "sample size proportion margin of error",
    call = "pipsa_wizard(\"sample_size\", E = 0.03, conf = 0.95, ask = \"proportion\")"
  ),
  "54" = list(
    question = "A sample of n = 18 latency readings gives xbar = 142 ms and quasi-SD s = 11 ms (normal population). Build a 95% CI for the true mean mu.",
    keywords = "confidence interval mean",
    call = "pipsa_wizard(\"ci\", xbar = 142, n = 18, s = 11, conf = 0.95, ask = \"mean\")"
  ),
  "55" = list(
    question = "A sample of 20 resistors has quasivariance s^2 = 0.49 ohm^2 (normal population). Build a 95% CI for the population variance sigma^2.",
    keywords = "confidence interval variance",
    call = "pipsa_wizard(\"ci\", s_sq = 0.49, n = 20, conf = 0.95, ask = \"variance\")"
  ),
  "56" = list(
    question = "Out of 250 beta testers, 185 reported no crashes. Build a 95% CI for the true crash-free proportion p.",
    keywords = "confidence interval proportion",
    call = "pipsa_wizard(\"ci\", successes = 185, n = 250, conf = 0.95, ask = \"proportion\")"
  ),
  "57" = list(
    question = "Over 60 one-hour intervals, a service averaged lambda_hat = 3.8 warnings/hour. Build a 95% CI for the Poisson rate lambda.",
    keywords = "confidence interval poisson lambda",
    call = "pipsa_wizard(\"ci\", lambda_hat = 3.8, n = 60, conf = 0.95, ask = \"poisson\")"
  ),
  "58" = list(
    question = "Compiler A (n1 = 14, xbar1 = 42.5 s, s1 = 3.1 s) vs Compiler B (n2 = 12, xbar2 = 46.0 s, s2 = 3.8 s). Build a 95% CI for mu1 - mu2.",
    keywords = "confidence interval difference of means two samples",
    call = "pipsa_wizard(\"ci\", xbar1 = 42.5, xbar2 = 46.0, n1 = 14, n2 = 12, s1 = 3.1, s2 = 3.8, conf = 0.95, ask = \"diff_means\")"
  ),
  "59" = list(
    question = "The same 6 servers are benchmarked before (x1) and after (x2) a kernel patch. Build a 95% CI for the mean paired difference.",
    keywords = "confidence interval paired before after",
    call = "pipsa_wizard(\"ci\", x1 = c(52, 48, 61, 55, 49, 58), x2 = c(47, 45, 56, 51, 46, 52), paired = TRUE, conf = 0.95, ask = \"diff_means\")"
  ),
  "60" = list(
    question = "Machine 1 (n1 = 12, s1^2 = 18) and Machine 2 (n2 = 16, s2^2 = 27) produce normal parts. Build a 95% CI for the variance ratio sigma1^2 / sigma2^2.",
    keywords = "confidence interval ratio of variances",
    call = "pipsa_wizard(\"ci\", s1_sq = 18, s2_sq = 27, n1 = 12, n2 = 16, conf = 0.95, ask = \"ratio_var\")"
  ),
  "61" = list(
    question = "Version A converted 130 of 200 visitors; Version B converted 105 of 200 visitors. Build a 95% CI for p1 - p2.",
    keywords = "confidence interval difference of proportions",
    call = "pipsa_wizard(\"ci\", succ1 = 130, n1 = 200, succ2 = 105, n2 = 200, conf = 0.95, ask = \"diff_prop\")"
  ),
  "62" = list(
    question = "A battery spec claims mu = 12 h. A sample of n = 15 batteries gives xbar = 11.3 h and s = 1.1 h. Test at alpha = 0.05 if the true mean is less than 12 h.",
    keywords = "hypothesis test mean",
    call = "pipsa_wizard(\"ht\", xbar = 11.3, n = 15, s = 1.1, null_value = 12, alpha = 0.05, alt = \"<\", ask = \"mean\")"
  ),
  "63" = list(
    question = "A precision lathe requires variance <= 16. A sample of n = 22 parts gives s^2 = 24.5. Test at alpha = 0.05 whether sigma^2 > 16.",
    keywords = "hypothesis test variance",
    call = "pipsa_wizard(\"ht\", s_sq = 24.5, n = 22, null_value = 16, alpha = 0.05, alt = \">\", ask = \"variance\")"
  ),
  "64" = list(
    question = "In a sample of 300 users, 174 prefer Dark Mode. Test at alpha = 0.05 whether a strict majority (> 50%) prefers Dark Mode.",
    keywords = "hypothesis test proportion",
    call = "pipsa_wizard(\"ht\", successes = 174, n = 300, null_value = 0.50, alpha = 0.05, alt = \">\", ask = \"proportion\")"
  ),
  "65" = list(
    question = "A helpdesk historically averages 4.0 tickets/hour. Over 50 hours, the sample mean is 4.6 tickets/hour. Test at alpha = 0.05 whether lambda > 4.0.",
    keywords = "hypothesis test poisson lambda",
    call = "pipsa_wizard(\"ht\", lambda_hat = 4.6, n = 50, null_value = 4.0, alpha = 0.05, alt = \">\", ask = \"poisson\")"
  ),
  "66" = list(
    question = "Algorithm A (n1 = 12, xbar1 = 19.2, s1 = 2.8) vs Algorithm B (n2 = 10, xbar2 = 22.4, s2 = 3.5). Test at alpha = 0.05 whether Algorithm A is faster (mu1 < mu2).",
    keywords = "hypothesis test two means welch pooled",
    call = "pipsa_wizard(\"ht\", xbar1 = 19.2, xbar2 = 22.4, n1 = 12, n2 = 10, s1 = 2.8, s2 = 3.5, alpha = 0.05, alt = \"<\", ask = \"diff_means\")"
  ),
  "67" = list(
    question = "Six developers took a speed test before (x1) and after (x2) an IDE workshop. Test at alpha = 0.05 if time decreased (before - after > 0).",
    keywords = "hypothesis test paired before after",
    call = "pipsa_wizard(\"ht\", x1 = c(34, 29, 41, 37, 31, 38), x2 = c(30, 27, 36, 35, 29, 34), paired = TRUE, alpha = 0.05, alt = \">\", ask = \"diff_means\")"
  ),
  "68" = list(
    question = "Two production lines have n1 = 13, s1^2 = 9.5 and n2 = 16, s2^2 = 21.0. Test at alpha = 0.05 whether their variances differ.",
    keywords = "hypothesis test ratio of variances F test",
    call = "pipsa_wizard(\"ht\", s1_sq = 9.5, s2_sq = 21.0, n1 = 13, n2 = 16, alpha = 0.05, alt = \"!=\", ask = \"ratio_var\")"
  ),
  "69" = list(
    question = "Region A had 64/160 upgrades; Region B had 45/150 upgrades. Test at alpha = 0.05 whether upgrade proportions differ.",
    keywords = "hypothesis test two proportions",
    call = "pipsa_wizard(\"ht\", succ1 = 64, n1 = 160, succ2 = 45, n2 = 150, alpha = 0.05, alt = \"!=\", ask = \"diff_prop\")"
  ),
  "70" = list(
    question = "Testing H0: mu = 50 vs H1: mu > 50 with known sigma = 8, n = 25, alpha = 0.05. Find the power and Type II error beta when the true mean is mu1 = 53.",
    keywords = "power type II error beta mean",
    call = "pipsa_wizard(\"power\", null_value = 50, alt_value = 53, sigma = 8, n = 25, alpha = 0.05, alt = \">\", ask = \"mean\")"
  ),
  "71" = list(
    question = "Testing H0: p = 0.40 vs H1: p > 0.40 with n = 100, alpha = 0.05. Compute power and beta when the true proportion is p1 = 0.50.",
    keywords = "power type II error proportion",
    call = "pipsa_wizard(\"power\", null_value = 0.40, alt_value = 0.50, n = 100, alpha = 0.05, alt = \">\", ask = \"proportion\")"
  ),
  "72" = list(
    question = "Exact binomial test with n = 12, H0: p = 0.25 vs H1: p > 0.25, rejecting H0 when X >= 6. Find Type I error alpha, Type II error beta, and power when p1 = 0.50.",
    keywords = "power exact binomial rejection region",
    call = "pipsa_wizard(\"power\", null_value = 0.25, alt_value = 0.50, n = 12, k_crit = 6, alt = \">\", ask = \"binom\")"
  ),
  "73" = list(
    question = "A 2x3 table cross-tabulates Browser (Chrome, Firefox) vs Checkout outcome (Paid, Abandoned, Error). Test at alpha = 0.05 whether outcome is independent of browser.",
    keywords = "chi-square independence contingency table",
    call = "pipsa_wizard(\"chisq\", tab = matrix(c(120, 45, 15, 80, 50, 20), nrow = 2, byrow = TRUE), alpha = 0.05)"
  ),
  "74" = list(
    question = "Observed daily crashes over 100 days for 0, 1, 2, 3, 4+ crashes are c(24, 34, 23, 13, 6) with total crashes = 145 (xbar = 1.45). Test at alpha = 0.05 if crashes follow a Poisson distribution.",
    keywords = "chi-square goodness of fit poisson",
    call = "pipsa_wizard(\"chisq\", observed = c(24, 34, 23, 13, 6), dist = \"poisson\", values = 0:4, params = c(lambda = 1.45), m = 1, alpha = 0.05)"
  )
)
