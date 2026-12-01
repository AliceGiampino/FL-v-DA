## =====================================================================
## 06_nmf_ctm_reviews_split8020.R - NMF and CTM on the reviews, same 80/20 split,
## vocabulary and grid of K as LDA/FLDA (04_reviews_split8020.R)
##
## Training perplexity: theta and phi estimated on the 1,442 training reviews.
## Test perplexity: phi fixed at its training estimate, theta of each test review
##   estimated on that review (fold-in), perplexity on the test reviews (test reviews
##   with no tokens left after preprocessing are removed, as in 04).
## NMF and CTM are fitted as in 05_nmf_ctm_interviews_cv4.R.
## Tasks whose output file exists are skipped: re-running completes missing tasks.
## Output: fits/nmfctm_split8020_K<K>_recensioni.RData,
##         results/perplexity_split8020_reviews_nmf_ctm.csv,
##         results/ctm_convergence_reviews.csv
## =====================================================================

source("R/00_setup.R")
library(parallel)
library(NMF)
library(topicmodels)
library(slam)

out_dir <- abs_path(fit_dir)
nmf_nrun <- 10
nmf_eps <- 1e-8
ctm_em_max <- 200
load(file.path(data_dir, "dtm_recensioni.RData"))   # dtm_recensioni$dtm
dtm <- as.matrix(dtm_recensioni$dtm)
test_id <- make_split(dtm)
dtm_train <- dtm[-test_id, ]
dtm_test  <- dtm[test_id, ]
stopifnot(nrow(dtm_train) == 1442, nrow(dtm_test) == 361)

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

to_stm <- function(Y){ storage.mode(Y) <- "integer"; slam::as.simple_triplet_matrix(Y) }

fit_nmf <- function(Ytr, K, seed = SEED_MCMC){
  keep <- colSums(Ytr) > 0                      # the NMF package does not accept empty rows
  Vt <- t(Ytr[, keep])                          # V x D
  best <- NULL
  for(r in 1:nmf_nrun){
    m <- NMF::nmf(Vt, rank = K, method = "brunet", seed = seed + r)
    if(is.null(best) || deviance(m) < deviance(best)) best <- m
  }
  W <- basis(best); H <- coef(best); sW <- colSums(W)
  phi <- matrix(0, ncol(Ytr), K)
  phi[keep, ] <- sweep(W, 2, sW, "/")
  phi <- phi + nmf_eps
  phi <- sweep(phi, 2, colSums(phi), "/")
  theta <- t(H * sW)                            # row k of H multiplied by sW[k]
  theta <- theta / rowSums(theta)
  theta[!is.finite(theta)] <- 1/K
  list(phi = phi, theta = theta, foldin = function(Y) fold_in(Y, phi))
}

fit_ctm <- function(Ytr, K, seed = SEED_MCMC){
  m <- topicmodels::CTM(to_stm(Ytr), k = K,
                        control = list(seed = seed,
                                       em  = list(iter.max = ctm_em_max, tol = 1e-4),
                                       var = list(iter.max = 200, tol = 1e-5),
                                       cg  = list(iter.max = 100, tol = 1e-4)))
  post <- topicmodels::posterior(m)
  list(phi = t(post$terms), theta = post$topics,
       iter = tryCatch(m@iter, error = function(e) NA),
       at_cap = tryCatch(m@iter >= ctm_em_max, error = function(e) NA),
       loglik = tryCatch(as.numeric(logLik(m)), error = function(e) NA),
       foldin = function(Y) topicmodels::posterior(m, newdata = to_stm(Y))$topics)
}


# One task = one K ----------------------------------------------------------------------

run_one <- function(K){
  
  file_out <- file.path(out_dir, paste0("nmfctm_split8020_K", K, "_recensioni.RData"))
  if(file.exists(file_out)){
    load(file_out)
    return(standard_test(fit$df))
  }
  
  models <- list(NMF = fit_nmf(dtm_train, K), CTM = fit_ctm(dtm_train, K))
  dtm_test_nz <- dtm_test[rowSums(dtm_test) > 0, ]
  
  rows <- lapply(names(models), function(nm){
    m <- models[[nm]]
    data.frame(Perplexity = c(perp(dtm_train, m$theta, m$phi),
                              perp(dtm_test_nz, m$foldin(dtm_test_nz), m$phi)),
               K = K, Data = c("Training", "Test"), Model = nm)
  })
  df <- do.call(rbind, rows)
  rownames(df) <- NULL
  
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
clusterExport(cl, c("dtm_train", "dtm_test", "out_dir", "nmf_nrun", "nmf_eps", "ctm_em_max",
                    "SEED_MCMC", "standard_test", "perp", "fold_in", "to_stm", "fit_nmf",
                    "fit_ctm", "run_one"))

res_list <- parLapplyLB(cl, rev(K_seq), function(K){       # largest K first
  tryCatch(run_one(K), error = function(e) conditionMessage(e))
}, chunk.size = 1)

stopCluster(cl)

ok <- sapply(res_list, is.data.frame)
if(any(!ok)) print(data.frame(K = rev(K_seq)[!ok], error = unlist(res_list[!ok])))

df_8020_nmfctm <- do.call(rbind, res_list[ok])
rownames(df_8020_nmfctm) <- NULL
write.csv(df_8020_nmfctm, file.path(res_dir, "perplexity_split8020_reviews_nmf_ctm.csv"), row.names = FALSE)

## CTM convergence (SM table of the variational EM iterations)
ctm_conv <- do.call(rbind, lapply(K_seq, function(K) {
  load(file.path(out_dir, paste0("nmfctm_split8020_K", K, "_recensioni.RData")))
  th <- fit$theta_mean$CTM
  data.frame(K = K, iterations = fit$ctm_conv$iter, at_cap = fit$ctm_conv$at_cap,
             mean_largest_share = mean(apply(th, 1, max)), uniform = 1 / K)
}))
write.csv(ctm_conv, file.path(res_dir, "ctm_convergence_reviews.csv"), row.names = FALSE)