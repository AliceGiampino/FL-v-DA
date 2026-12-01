## =====================================================================
## 08_coherence_interviews.R - model-level UMass coherence for every
## specification and K, on the 4 folds (SM Section C)
##   C(k) = sum_{m=2}^{M} sum_{l<m} log((D(v_m, v_l) + 1) / D(v_l))   (Mimno et al., 2011)
## averaged over the K topics, then mean/min/max over the folds; D(.) on the training
## tokens of the fold ("Training") and, as a check, on the held-out tokens ("Test").
## Pairs with D(v_l) = 0 (possible only on the test tokens) are skipped and counted.
## Input: fits of 03 and 05.  Output: results/coherence_cv4_interviews.csv, figures.
## =====================================================================

source("R/00_setup.R")
library(dplyr)
library(ggplot2)

M_seq <- c(5, 10, 20)
M_main <- 10
etichette <- model_labels
load(file.path(data_dir, "dtm_interviste.RData"))
fold_data <- dtm_interviste$folds

# UMass for all the topics of a model --------------------------------------------------
# phi: V x K;  B: binary matrix D x V (1 = the word is in the doc)

umass <- function(phi, B, M){
  sapply(1:ncol(phi), function(k){
    v <- order(phi[, k], decreasing = TRUE)[1:M]
    Bv <- B[, v, drop = FALSE]
    Dv <- colSums(Bv)
    Dco <- crossprod(Bv)                      # M x M: doc with both words
    s <- 0; n_skip <- 0
    for(m in 2:M) for(l in 1:(m - 1)){
      if(Dv[l] == 0){ n_skip <- n_skip + 1; next }
      s <- s + log((Dco[m, l] + 1) / Dv[l])
    }
    c(coherence = as.numeric(s), n_skip = n_skip)
  })
}


# Calculate for all fold, K and models ------------------------------------------------------

file_res <- function(f, K) file.path(fit_dir, paste0("res_cv4_fold", f, "_K", K, "_interviste.RData"))
file_nmf <- function(f, K) file.path(fit_dir, paste0("nmfctm_cv4_fold", f, "_K", K, "_interviste.RData"))

righe <- list()
for(f in 1:n_folds){
  B_list <- list(Training = (fold_data[[f]]$train > 0) * 1,
                 Test     = (fold_data[[f]]$test  > 0) * 1)
  for(K in K_seq){
    phi_list <- list()
    for(fl in c(file_res(f, K), file_nmf(f, K))){
      if(file.exists(fl)){
        load(fl)
        phi_list <- c(phi_list, fit$phi_mean)
      }
    }
    if(length(phi_list) == 0){ message("Nessun file per fold ", f, ", K ", K); next }

    for(nm in names(phi_list)){
      phi <- phi_list[[nm]]
      stopifnot(nrow(phi) == ncol(B_list$Training), ncol(phi) == K)
      for(dd in names(B_list)) for(M in M_seq){
        cc <- umass(phi, B_list[[dd]], M)
        righe[[length(righe) + 1]] <- data.frame(
          fold = f, K = K, Model = etichette[nm], Data = dd, M = M,
          topic = 1:K, coherence = cc["coherence", ], n_skip = cc["n_skip", ])
      }
    }
  }
}
coh_topic <- do.call(rbind, righe)
rownames(coh_topic) <- NULL

# Skipped word pairs (test set only, due to absent words): if many pairs are skipped, test results should be interpreted with caution
coh_topic %>% group_by(Data, M) %>% summarise(coppie_saltate = sum(n_skip), .groups = "drop")


# Aggregation: average across topics (within each fold), then mean / min / max across folds -----------------
coh_fold <- coh_topic %>%
  group_by(Model, K, Data, M, fold) %>%
  summarise(coherence = mean(coherence), .groups = "drop")

tab_coh <- coh_fold %>%
  group_by(Model, K, Data, M) %>%
  summarise(mean = mean(coherence), min = min(coherence), max = max(coherence),
            .groups = "drop")

write.csv(tab_coh, file.path(res_dir, "coherence_cv4_interviews.csv"), row.names = FALSE)

tab_coh %>% filter(M == M_main, Data == "Training") %>% arrange(K, desc(mean)) %>% print(n = Inf)


# Plots ----------------------------------------------------------------------------------

tema <- theme_bw(base_size = 13) +
  theme(strip.background = element_rect(fill = "grey90"),
        strip.text = element_text(face = "bold", size = 14),
        panel.grid.minor = element_blank(),
        axis.text = element_text(size = 12),
        axis.title = element_text(size = 14),
        legend.title = element_text(size = 14),
        legend.text = element_text(size = 13))


# 1) Main plot: mean coherence across topics and folds versus K (bars = min-max across folds)
tab_coh$Data <- factor(tab_coh$Data, levels = c("Training", "Test"))
p_coh <- ggplot(filter(tab_coh, M == M_main),
                aes(x = K, y = mean, group = Model, color = Model)) +
  geom_point() +
  geom_line() +
  facet_wrap(~ Data, scales = "free_y") +
  scale_x_continuous(breaks = K_seq) +
  xlab("K") + ylab(paste0("Mean UMass coherence (M = ", M_main, ")")) +
  tema
p_coh
ggsave(file.path(fig_dir, "coherence_by_K_cv4_interviews.pdf"), p_coh, width = 14, height = 4)

# 2) Sensitivity analysis with respect to M
p_coh_M <- ggplot(mutate(tab_coh, M_lab = paste("M =", M)),
                  aes(x = K, y = mean, group = Model, color = Model)) +
  geom_point() +
  geom_line() +
  facet_grid(M_lab ~ Data, scales = "free_y") +
  scale_x_continuous(breaks = K_seq) +
  xlab("K") + ylab("Mean UMass coherence") +
  tema
p_coh_M
ggsave(file.path(fig_dir, "coherence_by_K_M_cv4_interviews.pdf"), p_coh_M, width = 14, height = 9)

