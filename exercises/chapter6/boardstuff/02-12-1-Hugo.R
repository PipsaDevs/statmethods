library(statmethods)
xi <- 0:6
oi <- c(200, 220, 150, 68, 25, 10, 4)

x <- pipsa_generate_vector_with_frequencies(xi, oi)
lambda_hat <- mean(x)
n <- sum(oi)

dist_pois <- pipsa_discrete_distribution("poisson", lambda = lambda_hat)
phalf <- dist_pois$pmf$p[dist_pois$pmf$x %in% 0:5]
p6plus <- 1 - dist_pois$cdf(5)

p_i <- c(phalf, p6plus)

e_i <- n * p_i
chi <- sum(((oi - e_i)^2) / e_i)
print(chi)
