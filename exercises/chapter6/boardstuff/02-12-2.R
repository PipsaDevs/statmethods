# Compute theore

p <- numeric(k)
for (i in 1:k) {
  p[i] <- pnorm(breaks[i + 1], mean = mu, sd = sig) - pnorm(breaks[i], mean = mu, sd = sig)
}

sum(p) # this is not 1

# Reescale probabilities to ensure they sum to 1.
# Reescale only if |sum(p) - 1| >= 1e-6

if (abs(sum(p) - 1) >= 1e-6) {
  p <- p / sum(p)
}

sum(p) # now the sum will be 1
p

# Expected frequencies per class

expected <- n * p
expected

# Chi^2 statistics

chi2_hat <- sum(obs^2 / expected) - n
chi2_hat

df <- k - 2 - 1
df
