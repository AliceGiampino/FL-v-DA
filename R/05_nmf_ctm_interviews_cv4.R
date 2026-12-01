## =====================================================================
## 05_nmf_ctm_interviews_cv4.R - NMF and CTM on the interviews, same 4 folds,
## vocabulary and grid of K as LDA/FLDA (03_interviews_cv4.R)
##
## Training perplexity: theta and phi estimated on the training tokens, perplexity on them.
## Test perplexity: phi fixed at its training estimate, theta of each interview
##   re-estimated on the held-out tokens of the fold (fold-in), perplexity on those tokens.
## NMF (KL divergence, "brunet"; best of 10 random starts): phi_k = W[,k]/sum(W[,k]),
##   theta_d proportional to H[k,d]*sum(W[,k]) (the scale is moved from W to H before
##   normalizing); 1e-8 is added to phi for words absent from the training tokens.
##   Fold-in by EM on the mixture weights (the KL update of H with W fixed).
##   This is a reconstruction measure, not a predictive likelihood.
## CTM (topicmodels::CTM, variational EM, at most 200 EM iterations);
##   fold-in with topicmodels::posterior(newdata).
## Tasks whose output file exists are skipped: re-running completes missing tasks.
## Output: fits/nmfctm_cv4_fold<f>_K<K>_interviste.RData,
##         results/perplexity_cv4_interviews_nmf_ctm.csv
## =====================================================================

source("R/00_setup.R")
library(parallel)
library(NMF)
library(topicmodels)
library(slam)

out_dir <- abs_path(fit_dir)
nmf_nrun <- 10
nmf_eps <- 1e-8
load(file.path(data_dir, "dtm_interviste.RData"))   # dtm_interviste$dtm
fold_data <- make_folds(as.matrix(dtm_interviste$dtm))

# Functions ----------------------------------------------------------------------------

# perplexity of the counts Y given theta (D x K) and phi (V x K)
perp <- function(Y, theta, phi){
  P <- theta %*% t(phi)
  nz <- Y > 0
  exp(-sum(Y[nz] * log(P[nz])) / sum(Y))
}

# fold-in: theta of the documents in Y with phi fixed (EM for the mixture weights,
# equivalent to the KL update of H with W fixed)
fold_in <- function(Y, phi, iter = 1000, tol = 1e-8){
  K <- ncol(phi)
  theta <- matrix(1/K, nrow(Y), K)
  for(it in 1:iter){
    P <- theta %*% t(phi)
    R <- Y / pmax(P, 1e-300)
    R[Y == 0] <- 0
    theta_new <- theta * (R %*% phi)
    theta_new <- theta_new / rowSums(theta_new)
    conv <- max(abs(theta_new - theta)) < tol
    theta <- theta_new
    if(conv) break
  }
  theta
}

fit_nmf <- function(Ytr, K, seed = SEED_MCMC){
  keep <- colSums(Ytr) > 0                      # the NMF package does not accept empty rows
  Vt <- t(Ytr[, keep])                          # V x D
  best <- NULL
  for(r in 1:nmf_nrun){
    m <- NMF::nmf(Vt, rank = K, method = "brunet", seed = seed + r)
    if(is.null(best) || deviance(m) < deviance(best)) best <- m
  }
  W <- basis(best)                              # V_keep x K
  H <- coef(best)                               # K x D
  sW <- colSums(W)
  
  phi <- matrix(0, ncol(Ytr), K)
  phi[keep, ] <- sweep(W, 2, sW, "/")
  phi <- phi + nmf_eps
  phi <- sweep(phi, 2, colSums(phi), "/")
  
  theta <- t(H * sW)                            # row k of H multiplied by sW[k]
  theta <- theta / rowSums(theta)
  theta[!is.finite(theta)] <- 1/K
  
  list(phi = phi, theta = theta,
       foldin = function(Y) fold_in(Y, phi))
}

fit_ctm <- function(Ytr, K, seed = SEED_MCMC){
  to_stm <- function(Y){ storage.mode(Y) <- "integer"; slam::as.simple_triplet_matrix(Y) }
  em_max <- 200
  m <- topicmodels::CTM(to_stm(Ytr), k = K,
                        control = list(seed = seed,
                                       em  = list(iter.max = em_max, tol = 1e-4),
                                       var = list(iter.max = 200,   tol = 1e-5),
                                       cg  = list(iter.max = 100,   tol = 1e-4)))
  post <- topicmodels::posterior(m)
  list(phi = t(post$terms),
       theta = post$topics,
       iter = m@iter, at_cap = m@iter >= em_max, loglik = m@loglik,
       foldin = function(Y) topicmodels::posterior(m, newdata = to_stm(Y))$topics)
}


# One task = one fold and one K --------------------------------------------------------

run_one <- function(f, K){
  
  file_out <- file.path(out_dir, paste0("nmfctm_cv4_fold", f, "_K", K, "_interviste.RData"))
  if(file.exists(file_out)){
    load(file_out)
    return(standard_test(fit$df))
  }
  
  Ytr <- fold_data[[f]]$train
  Yte <- fold_data[[f]]$test
  
  models <- list(NMF = fit_nmf(Ytr, K), CTM = fit_ctm(Ytr, K))
  
  rows <- lapply(names(models), function(nm){
    m <- models[[nm]]
    data.frame(Perplexity = c(perp(Ytr, m$theta, m$phi),
                              perp(Yte, m$foldin(Yte), m$phi)),
               K = K, fold = f, Data = c("Training", "Test"), Model = nm)
  })
  df <- do.call(rbind, rows)
  
  # phi and theta saved in the same format as the res_* files of LDA/FLDA (phi: V x K)
  fit <- list(df = df,
              phi_mean = lapply(models, `[[`, "phi"),
              theta_mean = lapply(models, `[[`, "theta"),
              ctm_conv = models$CTM[c("iter", "at_cap", "loglik")])
  save(fit, file = file_out)
  df
}


# Parallel run ------------------------------------------------------------------------

cl <- makeCluster(n_cores)
clusterEvalQ(cl, { library(NMF); library(topicmodels); library(slam); NULL })
clusterExport(cl, c("fold_data", "out_dir", "nmf_nrun", "nmf_eps", "SEED_MCMC", "standard_test",
                    "perp", "fold_in", "fit_nmf", "fit_ctm", "run_one"))

tasks <- expand.grid(K = rev(K_seq), fold = 1:n_folds)     # largest K first
tasks_list <- split(tasks, seq_len(nrow(tasks)))

res_list <- parLapplyLB(cl, tasks_list, function(tt){
  tryCatch(run_one(tt$fold, tt$K), error = function(e) conditionMessage(e))
}, chunk.size = 1)

stopCluster(cl)

ok <- sapply(res_list, is.data.frame)
if(any(!ok)) print(cbind(tasks[!ok, ], error = unlist(res_list[!ok])))

df_nmfctm <- do.call(rbind, res_list[ok])
rownames(df_nmfctm) <- NULL
write.csv(df_nmfctm, file.path(res_dir, "perplexity_cv4_interviews_nmf_ctm.csv"), row.names = FALSE)