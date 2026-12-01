## =====================================================================
## 10_final_fits.R - selected solutions on the full corpora (seed 42):
## FLDA-par with K = 5 (interviews) and K = 3 (reviews); LDA with the same K for
## comparison. All results on topics, word clouds, tables, sub-topics, similarities
## and MCMC diagnostics are based on these fits.
## Output: fits/final_interviews_K5.RData (object fit), fits/final_reviews_K3.RData (object fit)
## =====================================================================

source("R/00_setup.R")
library(EFLDA)

fit_final <- function(dtm, K) {
  alpha <- rep(50, K) / K
  beta  <- rep(1, ncol(dtm))
  flda_par <- EFLDA::collapsed_gibbs(dtm, K = K, alpha = alpha, beta = beta,
                                     tau = rep(sum(alpha) * 1.5, K), p = rep(1 / K, K),
                                     niter = niter, warmup = warmup, seed = SEED_MCMC,
                                     init.z = NULL, verbose = TRUE, all.post = FALSE,
                                     data_output = TRUE, type = "EFD")
  lda <- EFLDA::collapsed_gibbs(dtm, K = K, alpha = alpha, beta = beta,
                                niter = niter, warmup = warmup, seed = SEED_MCMC,
                                init.z = NULL, verbose = TRUE, all.post = FALSE,
                                data_output = TRUE, type = "LDA")
  list(flda_par = flda_par, lda = lda)
}

load(file.path(data_dir, "dtm_interviste.RData"))
fit <- fit_final(dtm_interviste$dtm, K = 5)
save(fit, file = file.path(fit_dir, "final_interviews_K5.RData"))

load(file.path(data_dir, "dtm_recensioni.RData"))
fit <- fit_final(dtm_recensioni$dtm, K = 3)
save(fit, file = file.path(fit_dir, "final_reviews_K3.RData"))
