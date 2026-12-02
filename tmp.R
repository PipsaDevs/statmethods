library(caracas)
caracas::install_sympy()
x <- symbol("x")
int(exp(-x^2), x, 0, Inf)

res <- int(exp(-x^2), x, -1, 1)
res
N(res)

integrate(function(x) exp(-x^2), -1, 1)
