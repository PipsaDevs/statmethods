source("R/formulary2v2.R")

res <- pipsa_ht(
  type = "mean",
  alpha = 0.05,
  alt = "!=",
  null_value = 150000,
  xbar = 189000,
  s = 80000,
  n = 50
)

res
