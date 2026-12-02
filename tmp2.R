library(Ryacas)

yac_silent("Integrate(x) x;")
yac_silent("10 # AntiDeriv(_x, Exp(-(_x)^2)) <-- (Sqrt(Pi) / 2) * Erf(x);")
yac_silent("10 # Erf(0) <-- 0;")
yac_silent("10 # Erf(Infinity) <-- 1;")
yac_silent("10 # Erf(-Infinity) <-- -1;")
yac_silent("10 # Erf(-(_x)) <-- -Erf(x);")

Erf <- function(x) 2 * pnorm(x * sqrt(2)) - 1

x <- ysym("x")
res <- simplify(integrate(exp(-x^2), x, 0, Inf))

as_r(res)
