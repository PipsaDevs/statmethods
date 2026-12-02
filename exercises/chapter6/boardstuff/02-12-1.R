# The number of α particles detected by a Geiger counter in 1 second are as follows...

# e_i <- n * p_i

source("R/chapter1_formulas.R")
source("R/chapter2_formulas.R")
source("R/chapter3_formulas.R")
source("R/chapter4_formulas.R")
source("R/chapter5_formulas.R")

x_i <- 0:6
o_i <- c(200, 220, 150, 68, 25, 10, 4)

# 1) Estimate lambda

raw <- rep(x_i, times = o_i)

lambda <- mean(raw)
lambda

# 2) We have to group themm due that e_i<5, so 0, 1, 2, 3, 4, 5+
# teacher did this by hand

obs <- c(200, 220, 1150, 68, 25, 10 + 4)

# 3) theoric poisson probabilities
#
p <- c(dpois(0:4, lambda), 1 - ppois(4, lambda))
sum(p)
p

# 4) test chi-squared
chi2 <- chisq.test(obs, p = p)
stat <- as.numeric(chi2$statistics)
stat

df <- length(obs) - 1 - 1
crit <- qchisq(0.95, df = df)
crit

pval <- 1 - pchisq(stat, df)
pval
