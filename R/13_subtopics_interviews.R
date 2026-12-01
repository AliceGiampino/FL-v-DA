## =====================================================================
## 13_subtopics_interviews.R - sub-topics of the interviews (Table of sub-topics)
##
## FLDA-par with K = 5: theta_d follows a mixture of K Dirichlet components,
## component k being Dir(alpha + tau e_k). For every post-burn-in draw b and document d:
##  1. posterior probability of each mixture component given the topic counts c_dk
##     (Ascari et al., 2026) and the most probable component (cluster);
##  2. for the posterior Dirichlet of that component, Dir(alpha + c_d + tau e_cluster),
##     the expected symmetrized KL divergence from each (smoothed) vertex e_l of the
##     simplex, in closed form (digamma); the two closest vertices define the
##     sub-topic "Sa-Sb" (a = closest topic, b = second closest).
## The table reports, for each interview, the share of draws assigned to each sub-topic.
##
## Correction with respect to the first version of the code: the labels were built
## with which(order(d) == 1), which(order(d) == 2), i.e. the RANKS of S1 and S2 among
## the vertices, instead of order(d)[1:2], the two closest vertices.
## The expected divergence was computed by Monte Carlo (1,000 draws); the closed form
## gives the same quantity without simulation noise.
## Input: fits/final_interviews_K5.RData.  Output: results/subtopics_interviews.csv
## =====================================================================

source("R/00_setup.R")

load(file.path(fit_dir, "final_interviews_K5.RData"))
load(file.path(data_dir, "dtm_interviste.RData"))
f <- fit$flda_par
dtm <- dtm_interviste$dtm
D <- nrow(dtm); K <- 5
Nd <- rowSums(dtm)
alpha <- as.vector(f$alpha); tau <- as.vector(f$tau); p <- as.vector(f$p); aplus <- sum(alpha)
keep <- f$keep_index                       # post-burn-in iterations (5001-10000)
if (is.null(keep)) keep <- (dim(f$c_d_k)[3] / 2 + 1):dim(f$c_d_k)[3]

lse <- function(x) { m <- max(x); m + log(sum(exp(x - m))) }
eps <- 0.01
vertex <- function(l) { v <- rep(eps / (K - 1), K); v[l] <- 1 - eps; v }
## E[SKL(X, y)] for X ~ Dir(a): sum_i E[x_i log x_i] - y_i E[log x_i] - E[x_i] log y_i + y_i log y_i
exp_skl <- function(a, y) {
  a0 <- sum(a); Ex <- a / a0
  Elog <- digamma(a) - digamma(a0)
  Exlog <- Ex * (digamma(a + 1) - digamma(a0 + 1))
  sum(Exlog - y * Elog - Ex * log(y) + y * log(y))
}

labels <- matrix(NA_character_, length(keep), D)
for (i in seq_along(keep)) {
  b <- keep[i]
  for (d in 1:D) {
    n <- f$c_d_k[d, , b]
    lp <- sapply(1:K, function(k) {
      lr <- if (n[k] == 0) 0 else
        sum(log((alpha[k] + tau[k]):(alpha[k] + tau[k] + n[k] - 1))) - sum(log(alpha[k]:(alpha[k] + n[k] - 1)))
      log(p[k]) + lr - sum(log((aplus + tau[k]):(aplus + tau[k] + Nd[d] - 1)))
    })
    cl <- which.max(lp)
    a <- alpha + n; a[cl] <- a[cl] + tau[cl]
    o <- order(sapply(1:K, function(l) exp_skl(a, vertex(l))))
    labels[i, d] <- paste0("S", o[1], "-S", o[2])
  }
}

cols <- as.vector(t(outer(paste0("S", 1:K), paste0("S", 1:K), paste, sep = "-")))
cols <- cols[sapply(strsplit(cols, "-"), function(x) x[1] != x[2])]
tab <- t(sapply(1:D, function(d) sapply(cols, function(c) mean(labels[, d] == c))))
rownames(tab) <- rownames(dtm)
tab <- tab[order(rownames(tab)), ]
write.csv(round(tab, 2), file.path(res_dir, "subtopics_interviews.csv"))
print(round(tab[, colSums(tab) > 0], 2))
