source("R/formulary2v2.R")
tab <- matrix(c(198, 28, 62, 39, 6, 12, 105, 15, 35), nrow = 3, byrow = TRUE)
res <- pipsa_chisq_independence(tab, alpha = 0.05)
