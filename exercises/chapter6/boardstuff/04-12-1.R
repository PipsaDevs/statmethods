source("R/formulary2v2.R")
tab <- matrix(c(198, 28, 62, 39, 6, 12, 105, 15, 35), nrow = 3, byrow = TRUE)
res <- pipsa_chisq_independence(tab, alpha = 0.05)

# MORE HUMAN MADE

test <- chisq.test(tab)
test

chi2_crit <- qchisq(0.05, df = 4, lower.tail = FALSE)
chi2_crit
