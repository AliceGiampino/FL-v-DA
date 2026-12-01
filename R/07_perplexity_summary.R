## =====================================================================
## 07_perplexity_summary.R - perplexity tables, selection rule and figures
## (Figures 3 and 6 of the paper, fold-specific figure of the SM)
##
## Input: the four CSV files written by 03-06 (also released in results/)
## Selection rule (Section 4 of the paper): among the probabilistic models, the
## specification and K with the lowest mean test perplexity; when two values of K
## differ by less than 0.1%, the one with the lower training perplexity is retained.
## NMF is reported but not ranked (reconstruction measure, not a likelihood).
## =====================================================================

source("R/00_setup.R")
library(dplyr)
library(tidyr)
library(ggplot2)

rd <- function(f) {
  x <- read.csv(file.path(res_dir, f), stringsAsFactors = FALSE)
  x$Model[x$Model == "FLDApar"] <- "FLDA-par"
  x[x$Data != "Test (refit)", ]                      # refit: check only, not reported
}
probabilistic <- c("LDA", "CTM", "FLDA-pre", "FLDA", "FLDA-par")

tema <- theme_bw(base_size = 13) +
  theme(strip.background = element_rect(fill = "grey90"),
        strip.text = element_text(face = "bold", size = 14),
        panel.grid.minor = element_blank(), legend.position = "right")

summarise_perp <- function(df) df %>% group_by(Model, K, Data) %>%
  summarise(mean = mean(Perplexity), min = min(Perplexity), max = max(Perplexity), .groups = "drop")

select_rule <- function(tab) {
  te <- tab %>% filter(Data == "Test", Model %in% probabilistic)
  best <- te %>% slice_min(mean, n = 1)
  ties <- te %>% filter(Model == best$Model, mean <= best$mean * 1.001)
  tr <- tab %>% filter(Data == "Training", Model == best$Model, K %in% ties$K)
  list(best_test = best, ties = ties, selected = tr %>% slice_min(mean, n = 1))
}

paired_gain <- function(df, by) df %>% filter(Data == "Test", Model %in% c("LDA", "FLDA-par")) %>%
  select(all_of(by), K, Model, Perplexity) %>%
  pivot_wider(names_from = Model, values_from = Perplexity) %>%
  mutate(diff = LDA - `FLDA-par`, gain_pct = 100 * diff / LDA) %>%
  group_by(K) %>%
  summarise(mean_diff = mean(diff), mean_gain_pct = mean(gain_pct),
            min_diff = min(diff), max_diff = max(diff), wins = sum(diff > 0), .groups = "drop")

## ---------------- interviews: 4 folds ----------------
df_i <- bind_rows(rd("perplexity_cv4_interviews_lda_flda.csv"),
                  rd("perplexity_cv4_interviews_nmf_ctm.csv"))
n_per_cell <- df_i %>% count(Model, K, Data)
if (any(n_per_cell$n != n_folds)) {
  warning("Some (model, K) cells do not have 4 folds: re-run 05_nmf_ctm_interviews_cv4.R")
  print(filter(n_per_cell, n != n_folds))
}
tab_i <- summarise_perp(df_i)
write.csv(tab_i, file.path(res_dir, "perplexity_cv4_interviews_summary.csv"), row.names = FALSE)
print(select_rule(tab_i))
pg_i <- paired_gain(df_i, "fold"); print(pg_i)

tab_i$Data <- factor(tab_i$Data, levels = c("Training", "Test"))
p3 <- ggplot(filter(tab_i, Model != "NMF"), aes(factor(K), mean, group = Model, colour = Model)) +
  geom_point() + geom_line() + facet_wrap(~ Data, scales = "free") +
  labs(x = "K", y = "Perplexity", colour = "Model") + tema
ggsave(file.path(fig_dir, "perplexity_cv4_interviste.pdf"), p3, width = 14, height = 4)

df_i$Data <- factor(df_i$Data, levels = c("Training", "Test"))
p_fold <- ggplot(df_i, aes(factor(K), Perplexity, group = Model, colour = Model)) +
  geom_point() + geom_line() + facet_grid(paste("Fold", fold) ~ Data, scales = "free_y") +
  labs(x = "K", y = "Perplexity") + tema
ggsave(file.path(fig_dir, "perplexity_cv4_per_fold.pdf"), p_fold, width = 14, height = 12)

## ---------------- reviews: 80/20 split ----------------
df_r <- bind_rows(rd("perplexity_split8020_reviews_lda_flda.csv"),
                  rd("perplexity_split8020_reviews_nmf_ctm.csv"))
tab_r <- summarise_perp(df_r)                       # test: mean over the three random halves
write.csv(tab_r, file.path(res_dir, "perplexity_split8020_reviews_summary.csv"), row.names = FALSE)
print(select_rule(tab_r))
pg_r <- paired_gain(df_r, "completion_seed"); print(pg_r)

tab_r$Data <- factor(tab_r$Data, levels = c("Training", "Test"))
p6 <- ggplot(filter(tab_r, Model != "NMF"), aes(factor(K), mean, group = Model, colour = Model)) +
  geom_point() + geom_line() + facet_wrap(~ Data, scales = "free") +
  labs(x = "K", y = "Perplexity", colour = "Model") + tema
ggsave(file.path(fig_dir, "perplexity_split8020_recensioni_all_NoNMF.pdf"), p6, width = 14, height = 4)
