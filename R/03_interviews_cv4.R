## =====================================================================
## 03_interviews_cv4.R - LDA, FLDA-pre, FLDA, FLDA-par on the interviews,
## 4-fold cross-validation over tokens, K = 3,...,15
##
## "Test" (EFLDA::perplexity with newdata) re-estimates the model on the test
## tokens and is kept only as a check: it is not an out-of-sample measure.
## The Bayesian FLDA takes its hyperparameters from a Stan fit of the FD distribution
## to the FLDA-pre proportions (stan/FDReg_NoCov.stan).
## Output: fits/res_cv4_fold<f>_K<K>_interviste.RData,
##         results/perplexity_cv4_interviews_lda_flda.csv
## Long run: 52 tasks (fold x K), each with four Gibbs samplers of 10,000 iterations.
## =====================================================================

source("R/00_setup.R")
library(parallel)
library(rstan)
library(EFLDA)

out_dir <- abs(fit_dir)
load(file.path(data_dir, "dtm_interviste.RData"))   # dtm_interviste$dtm, $folds
folds <- dtm_interviste$folds
niter_stan <- 5000
nchains <- 1


# One task = one fold and one K -------------------------------------------

run_one <- function(f, K){
  
  file_out <- file.path(out_dir, paste0("res_cv4_fold", f, "_K", K, "_interviste.RData"))
  
  # If the task has already been completed (interrupted run), reload the saved results:
  if(file.exists(file_out)){
    load(file_out)
    return(fit$df)
  }
  
  dtm_train <- folds[[f]]$train
  dtm_test <- folds[[f]]$test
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
  # Counts from all iterations (D x K x niter, K x V x niter) occupy several GB
  # and are not needed for perplexity or Stan: remove them immediately
  flda_init$c_d_k <- NULL; flda_init$c_k_w <- NULL; flda_init$c_k <- NULL; gc()
  
  theta_temp <- apply(flda_init$theta_post, 1:2, mean)
  data.stan <- list(
    N = nrow(theta_temp),
    D = ncol(theta_temp),
    X =  rep(1, nrow(theta_temp)),
    Y = theta_temp,
    sd_prior = 100
  )
  
  # Stan model already compiled by the main process (.rds file alongside the .stan file)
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
  
  # Training perplexity (as before) and test perplexity (document completion):
  perp_flda_init <- EFLDA::perplexity(flda_init)
  perp_flda <- EFLDA::perplexity(flda)
  perp_flda_par <- EFLDA::perplexity(flda_par)
  perp_lda <- EFLDA::perplexity(lda)
  perp_flda_init_test <- perplexity_test(flda_init, dtm_test)
  perp_flda_test <- perplexity_test(flda, dtm_test)
  perp_flda_par_test <- perplexity_test(flda_par, dtm_test)
  perp_lda_test <- perplexity_test(lda, dtm_test)
  
  # Test perplexity
  perp_flda_init_test <- EFLDA::perplexity(flda_init, newdata = dtm_test)
  perp_flda_test<- EFLDA::perplexity(flda, newdata = dtm_test)
  perp_flda_par_test <- EFLDA::perplexity(flda_par, newdata = dtm_test)
  perp_lda_test <- EFLDA::perplexity(lda, newdata = dtm_test)
  
  df <- data.frame(Perplexity = c(perp_flda_init, perp_flda, perp_flda_par, perp_lda,
                                  perp_flda_init_test, perp_flda_test, perp_flda_par_test, perp_lda_test),
                   K = K,
                   fold = f,
                   Data = rep(c("Training", "Test"), each = 4),
                   Model = rep(c("FLDA-pre", "FLDA", "FLDA-par", "LDA"), 3))
  
  # Save only perplexity and posterior means (full chains require too much storage):
  fit <- list(df = df,
              phi_mean = list(flda_init = apply(flda_init$phi_post, 1:2, mean),
                              flda = apply(flda$phi_post, 1:2, mean),
                              flda_par = apply(flda_par$phi_post, 1:2, mean),
                              lda = apply(lda$phi_post, 1:2, mean)),
              theta_mean = list(flda_init = apply(flda_init$theta_post, 1:2, mean),
                                flda = apply(flda$theta_post, 1:2, mean),
                                flda_par = apply(flda_par$theta_post, 1:2, mean),
                                lda = apply(lda$theta_post, 1:2, mean)),
              init = list(alpha=alpha_init,
                          tau=tau_init,
                          p=p_init))
  
  save(fit, file = file_out)
  
  rm(flda_init, flda, flda_par, lda, fit.FD); gc()
  return(df)
}


# Compile the Stan model only once ----------------------------------------
# With auto_write = TRUE, the compiled model is saved in an .rds file
# alongside the .stan file: workers reload it without recompiling.

rstan_options(auto_write = TRUE)
sm <- stan_model(file = stan_file)
rm(sm)


# Parallel execution (Windows: PSOCK cluster) -----------------------------

cl <- makeCluster(n_cores)

clusterEvalQ(cl, {
  library(rstan)
  library(EFLDA)
  rstan_options(auto_write = TRUE)
  NULL
})
clusterExport(cl, c("folds", "niter", "warmup", "niter_stan", "nchains", "stan_file", "SEED_MCMC",
                    "out_dir", "perplexity_test", "run_one"))

# Larger K values first: these tasks take longer, allowing for better load balancing
tasks <- expand.grid(K = rev(K_seq), fold = 1:n_folds)
tasks_list <- split(tasks, seq_len(nrow(tasks)))

res_list <- parLapplyLB(cl, tasks_list, function(tt) run_one(tt$fold, tt$K))

stopCluster(cl)

df_cv <- do.call(rbind, res_list)
rownames(df_cv) <- NULL
write.csv(df_cv, file.path(res_dir, "perplexity_cv4_interviews_lda_flda.csv"), row.names = FALSE)