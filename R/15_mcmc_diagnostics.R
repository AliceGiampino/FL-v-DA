## =====================================================================
## 15_mcmc_diagnostics.R
##  MCMC diagnostics for the final FLDA-par fits, WITHOUT refitting:
##  uses only previously saved draws (single chain, seed 42, 5,000
##  post-burn-in draws).
##  - assessment of within-chain label switching
##  - split-R-hat, bulk and tail ESS (Vehtari et al. 2021) for phi, theta
##    and log-likelihood
##  - trace plots of randomly selected parameters (fixed seed)
##  Package: posterior (install.packages("posterior")). Runs in a few minutes.
## =====================================================================

source("R/00_setup.R")
library(posterior)

out_dir <- file.path(res_dir, "mcmc")
dir.create(out_dir, showWarnings = FALSE)

thin_ll  <- 1       # log-likelihood evaluated on all draws (set to 10 if slow)
n_trace  <- 6       # number of parameters for trace plots
rhat_thr <- 1.01
ess_thr  <- 400

corpora <- list(
  interviste = list(fit_file = file.path(fit_dir, "final_interviews_K5.RData"),
                    get_fit  = function(e) e$fit$flda_par, K = 5, lab = "S"),
  recensioni = list(fit_file = file.path(fit_dir, "final_reviews_K3.RData"),
                    get_fit  = function(e) e$fit$flda_par, K = 3, lab = "T")
)

## ---------------- functions -------------------------------------------
load_env <- function(f) { e <- new.env(); load(f, envir = e); e }

orient3 <- function(a, K, n) {                 # -> [draw, topic, word/document]
  d <- dim(a); iK <- which(d == K); iN <- which(d == n)
  stopifnot(length(iK) == 1, length(iN) == 1)
  aperm(a, c(setdiff(1:3, c(iK, iN)), iK, iN))
}

perms <- function(K) {
  if (K == 1) return(matrix(1L, 1, 1))
  p <- perms(K - 1)
  do.call(rbind, lapply(1:K, function(i) cbind(i, ifelse(p >= i, p + 1L, p))))
}

# Label switching: for each draw, identify the topic permutation that
# minimizes the distance to the chain mean. If the identity permutation is always selected, no label switching is detected.
check_switch <- function(phi) {
  S <- dim(phi)[1]; K <- dim(phi)[2]; P <- perms(K)
  ref <- apply(phi, c(2, 3), mean)
  best <- vapply(seq_len(S), function(s) {
    C <- outer(1:K, 1:K, Vectorize(function(i, j) sum(abs(phi[s, i, ] - ref[j, ]))))
    which.min(apply(P, 1, function(p) sum(C[cbind(1:K, p)])))
  }, integer(1))
  sum(best != 1)                                # row 1 of P = identity
}

diag_block <- function(M, names) {              # M: draw x parameters
  out <- t(apply(M, 2, function(x) {
    x <- matrix(x, ncol = 1)                    # one chain: split-R-hat
    c(rhat = rhat(x), ess_bulk = ess_bulk(x), ess_tail = ess_tail(x))
  }))
  data.frame(param = names, out, row.names = NULL)
}

summ <- function(d, block) data.frame(
  block = block, n_par = nrow(d),
  rhat_max = max(d$rhat, na.rm = TRUE),
  n_rhat_gt = sum(d$rhat > rhat_thr, na.rm = TRUE),
  ess_bulk_min = min(d$ess_bulk, na.rm = TRUE), ess_bulk_med = median(d$ess_bulk, na.rm = TRUE),
  ess_tail_min = min(d$ess_tail, na.rm = TRUE),
  n_ess_lt = sum(pmin(d$ess_bulk, d$ess_tail) < ess_thr, na.rm = TRUE))

flat <- function(a) matrix(a, dim(a)[1], dim(a)[2] * dim(a)[3])   # topic index varies fastest

## ---------------- Loop over corpora -----------------------------------
all_summ <- list(); all_sw <- list()
for (cname in names(corpora)) {
  cc <- corpora[[cname]]; K <- cc$K
  fit <- cc$get_fit(load_env(cc$fit_file))
  Y <- fit$data; if (is.list(Y) && !is.matrix(Y)) Y <- Y$dtm
  Y <- as.matrix(Y); D <- nrow(Y); V <- ncol(Y)
  docs <- as.character(seq_len(D))           # position of the document in the DTM
  phi   <- orient3(fit$phi_post,   K, V)
  theta <- orient3(fit$theta_post, K, D)
  S <- dim(phi)[1]
  cat("\n=====", cname, ": ", S, "draw =====\n")

  n_sw <- check_switch(phi)
  cat("draw con topic permutati rispetto alla media:", n_sw, "\n")
  all_sw[[cname]] <- data.frame(corpus = cname, draws = S, switched_draws = n_sw)

  ## Log-likelihood evaluated every thin_ll draws
  nz <- which(Y > 0); cnt <- Y[nz]
  idx_ll <- seq(1, S, by = thin_ll)
  ll <- sapply(idx_ll, function(s) sum(cnt * log(crossprod(theta[s, , ], phi[s, , ])[nz])))

  tn <- expand.grid(k = 1:K, v = seq_len(V))
  phi_names <- sprintf("phi[%s%d,%s]", cc$lab, tn$k, colnames(Y)[tn$v])
  tn <- expand.grid(k = 1:K, d = seq_len(D))
  th_names <- sprintf("theta[%s,%s%d]", docs[tn$d], cc$lab, tn$k)
  ref_phi <- apply(phi, c(2, 3), mean)
  top10 <- unlist(lapply(1:K, function(k) k + K * (order(ref_phi[k, ], decreasing = TRUE)[1:10] - 1)))

  d_phi <- diag_block(flat(phi), phi_names)
  d_th  <- diag_block(flat(theta), th_names)
  d_ll  <- diag_block(matrix(ll, ncol = 1), "loglik")
  write.csv(rbind(d_phi, d_th, d_ll), file.path(out_dir, sprintf("rhat_ess_%s.csv", cname)), row.names = FALSE)
  all_summ[[cname]] <- cbind(corpus = cname, rbind(
    summ(d_phi, "phi (all)"), summ(d_phi[top10, ], "phi (top-10 words)"),
    summ(d_th, "theta"), summ(d_ll, sprintf("log-lik (every %d draws)", thin_ll))))

  ## trace plot
  set.seed(42)
  pick <- list(phi = sample(top10, n_trace / 2), theta = sample(K * D, n_trace / 2))
  pdf(file.path(out_dir, sprintf("trace_%s.pdf", cname)), width = 10, height = 6)
  par(mfrow = c(2, 4), mar = c(3, 3, 2, 1), mgp = c(1.8, 0.6, 0))
  for (j in pick$phi)   plot(flat(phi)[, j],   type = "l", lwd = .4, xlab = "iteration", ylab = "", main = phi_names[j], cex.main = .8)
  for (j in pick$theta) plot(flat(theta)[, j], type = "l", lwd = .4, xlab = "iteration", ylab = "", main = th_names[j], cex.main = .8)
  plot(idx_ll, ll, type = "l", xlab = "iteration", ylab = "", main = "log-likelihood", cex.main = .8)
  dev.off()
  rm(fit, phi, theta); gc()
}

summ_tab <- do.call(rbind, all_summ); sw_tab <- do.call(rbind, all_sw)
write.csv(summ_tab, file.path(out_dir, "diag_summary.csv"), row.names = FALSE)
write.csv(sw_tab,   file.path(out_dir, "diag_label_switching.csv"), row.names = FALSE)
print(summ_tab, digits = 4); print(sw_tab)
