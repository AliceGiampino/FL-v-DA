## =====================================================================
## 04_reviews_split8020.R - LDA, FLDA-pre, FLDA, FLDA-par on the reviews,
## 80/20 document-level split (1,442 training, 361 test reviews), K = 3,...,15
##
## Split: make_split() in R/00_setup.R.
## Training perplexity: EFLDA::perplexity() on the training reviews.
## Test perplexity: EFLDA::perplexity() with newdata = the test reviews (test reviews
## with no tokens left after preprocessing are removed, otherwise the package stops).
## FLDA takes its hyperparameters from a Stan fit of the flexible Dirichlet distribution
## to the posterior mean topic proportions of FLDA-pre (stan/FDReg_NoCov.stan).
## Tasks whose output file exists are not refitted (an interrupted run can be resumed).
## Output: fits/res_split8020_K<K>_recensioni.RData,
##         results/perplexity_split8020_reviews_lda_flda.csv
## =====================================================================

source("R/00_setup.R")
library(parallel)
library(rstan)
library(EFLDA)

out_dir <- abs_path(fit_dir)
load(file.path(data_dir, "dtm_recensioni.RData"))   # dtm_recensioni$dtm
dtm <- as.matrix(dtm_recensioni$dtm)
test_id <- make_split(dtm)
dtm_train <- dtm[-test_id, ]
dtm_test  <- dtm[test_id, ]
stopifnot(nrow(dtm_train) == 1442, nrow(dtm_test) == 361)
niter_stan <- 5000
nchains <- 1


# One task = one K -----------------------------------------------------------

run_one <- function(K){
  
  file_out <- file.path(out_dir, paste0("res_split8020_K", K, "_recensioni.RData"))
  
  # task already done (interrupted run): reload it
  if(file.exists(file_out)){
    load(file_out)
    return(standard_test(fit$df))
  }
  
  V <- ncol(dtm_train)
  
  alpha <- rep(50,K)/K
  tau <-  rep(mean(alpha),K)
  p <- rep(1/K,K)
  beta <- rep(1,V)
  
  flda_init <-
    EFLDA::collapsed_gibbs(dtm_train,
                           K = K,
                           beta=beta,
                           alpha=alpha,
                           tau=tau,
                           p=p,
                           type="EFD",
                           thin=1,
                           niter=niter,
                           warmup=warmup,
                           seed=SEED_MCMC,
                           init.z=NULL,
                           verbose=F,
                           all.post = F,
                           data_output=T)
  # the counts of all iterations take several GB and are not needed: dropped at once
  flda_init$c_d_k <- NULL; flda_init$c_k_w <- NULL; flda_init$c_k <- NULL; gc()
  
  theta_temp <- apply(flda_init$theta_post, 1:2, mean)
  data.stan <- list(
    N = nrow(theta_temp),
    D = ncol(theta_temp),
    X =  rep(1, nrow(theta_temp)),
    Y = theta_temp,
    sd_prior = 100
  )
  
  # Stan model already compiled by the main process (.rds file next to the .stan file)
  sm <- rstan::stan_model(file = stan_file)
  
  fit.FD <- rstan::sampling(
    sm,
    data = data.stan,
    chains = nchains,
    pars = c("beta", "aplus", "p","w_norm"),
    warmup = warmup*niter_stan,
    iter = niter_stan,
    thin = 1,
    seed = SEED_MCMC,
    refresh = 0
  )
  
  beta_chain <- rstan::extract(fit.FD, pars="beta")[[1]]
  aplus_chain <- rstan::extract(fit.FD, pars="aplus")[[1]]
  p_chain <- rstan::extract(fit.FD, pars="p")[[1]]
  w_norm_chain <- rstan::extract(fit.FD, pars="w_norm")[[1]]
  
  eta_chain <- exp(beta_chain)
  mu_chain <- t(apply(eta_chain, 1, function(x) x/sum(x)))
  
  w_unnorm_chain <- numeric(length(w_norm_chain))
  for(j in 1:nrow(mu_chain)){
    w_unnorm_chain[j] <- w_norm_chain[j]*min(pmin(mu_chain[j,]/p_chain[j,],1))
  }
  
  tau_chain <- numeric(length(w_norm_chain))
  alpha_chain <- matrix(NA, ncol=K, nrow=length(w_norm_chain))
  
  for(j in 1:nrow(mu_chain)){
    tau_chain[j] <- aplus_chain[j]*(w_unnorm_chain[j]/(1-w_unnorm_chain[j]))
    alpha_chain[j,] <- aplus_chain[j]*((mu_chain[j,]-(p_chain[j,]*w_unnorm_chain[j]))/(1-w_unnorm_chain[j]))
  }
  
  #######################################################
  # Initial parameters for FLDA:
  #
  p_init <- colMeans(p_chain)
  tau_init <- rep(mean(tau_chain), K)
  alpha_init <- colMeans(alpha_chain)
  #######################################################
  
  flda <- EFLDA::collapsed_gibbs(dtm_train,
                                 K = K,
                                 alpha=alpha_init,
                                 beta=beta,
                                 tau=tau_init,
                                 p=p_init,
                                 type="EFD",
                                 thin=1,
                                 niter=niter,
                                 warmup=warmup,
                                 seed=SEED_MCMC,
                                 init.z=NULL,
                                 verbose=F,
                                 all.post = F,
                                 data_output=T)
  flda$c_d_k <- NULL; flda$c_k_w <- NULL; flda$c_k <- NULL; gc()
  
  lda <- EFLDA::collapsed_gibbs(dtm_train,
                                K = K,
                                alpha=alpha,
                                beta=beta,
                                type="LDA",
                                thin=1,
                                niter=niter,
                                warmup=warmup,
                                seed=SEED_MCMC,
                                init.z=NULL,
                                verbose=F,
                                all.post = F,
                                data_output=T)
  
  flda_par <- EFLDA::collapsed_gibbs(dtm_train,
                                     K = K,
                                     alpha = alpha,
                                     beta = beta,
                                     tau = rep(sum(alpha)*1.5, K),
                                     p = rep(1/K, K),
                                     niter = niter,
                                     warmup = warmup,
                                     seed = SEED_MCMC,
                                     init.z = NULL,
                                     verbose = FALSE,
                                     all.post = FALSE,
                                     data_output = TRUE,
                                     type = "EFD")
  flda_par$c_d_k <- NULL; flda_par$c_k_w <- NULL; flda_par$c_k <- NULL; gc()
  
  modelli <- list(flda_init = flda_init, flda = flda, flda_par = flda_par, lda = lda)
  nomi <- c("FLDA-pre", "FLDA", "FLDA-par", "LDA")
  
  # Training perplexity
  perp_train <- sapply(modelli, EFLDA::perplexity)
  
  # Test perplexity on the test reviews (empty rows removed, otherwise the package stops)
  dtm_test_nz <- dtm_test[rowSums(dtm_test) > 0, ]
  perp_test <- sapply(modelli, function(m) EFLDA::perplexity(m, newdata = dtm_test_nz))
  
  df <- rbind(
    data.frame(Perplexity = perp_train, K = K, Data = "Training", Model = nomi),
    data.frame(Perplexity = perp_test, K = K, Data = "Test", Model = nomi)
  )
  rownames(df) <- NULL
  
  # only the perplexities and the posterior means are saved (the full chains are too large)
  fit <- list(df = df,
              phi_mean = lapply(modelli, function(m) apply(m$phi_post, 1:2, mean)),
              theta_mean = lapply(modelli, function(m) apply(m$theta_post, 1:2, mean)),
              init = list(alpha=alpha_init,
                          tau=tau_init,
                          p=p_init))
  
  save(fit, file = file_out)
  
  rm(flda_init, flda, flda_par, lda, modelli, fit.FD); gc()
  return(df)
}


# Compile the Stan model once (saved as .rds next to the .stan file) ----------

rstan_options(auto_write = TRUE)
sm <- stan_model(file = stan_file)
rm(sm)


# Parallel run (PSOCK cluster, also works on Windows) --------------------------

cl <- makeCluster(n_cores)

clusterEvalQ(cl, {
  library(rstan)
  library(EFLDA)
  rstan_options(auto_write = TRUE)
  NULL
})
clusterExport(cl, c("dtm_train", "dtm_test", "niter", "warmup", "niter_stan", "nchains", "stan_file", "SEED_MCMC",
                    "out_dir", "standard_test", "run_one"))

# largest K first: these are the longest tasks
res_list <- parLapplyLB(cl, rev(K_seq), run_one)

stopCluster(cl)

df_8020 <- do.call(rbind, res_list)
rownames(df_8020) <- NULL
write.csv(df_8020, file.path(res_dir, "perplexity_split8020_reviews_lda_flda.csv"), row.names = FALSE)