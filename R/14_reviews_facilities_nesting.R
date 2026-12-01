## =====================================================================
## 14_reviews_facilities_nesting.R - facilities, covariates and nesting of the reviews
## (R3 M6, R2 M6; SM Section D)
##   T1 reviews and facilities by municipality      T2 reviews per facility
##   T3 document lengths                            T4 mean topic proportions by covariates
##   T5 facility effect: ICC (random intercept)     T6 stability: refits excluding/capping facilities
## Input: data/reviews_metadata.csv (facility codes F01-F36, no names), data/dtm_recensioni.RData,
##        fits/final_reviews_K3.RData
## T6 runs 6 Gibbs samplers of 10,000 iterations.
## =====================================================================

source("R/00_setup.R")
library(dplyr)
library(lme4)
library(clue)
library(xtable)
library(EFLDA)

out_dir <- file.path(res_dir, "reviews_nesting")
dir.create(out_dir, showWarnings = FALSE)

raw <- read.csv(file.path(data_dir, "reviews_metadata.csv"), stringsAsFactors = FALSE)
raw <- raw[!is.na(raw$facility), ]                 # one entry without facility
names(raw)[names(raw) == "facility"] <- "nome_struttura"
names(raw)[names(raw) == "type"] <- "tipologia"
names(raw)[names(raw) == "municipality"] <- "comune"
names(raw)[names(raw) == "reviewer_gender"] <- "sesso"
names(raw)[names(raw) == "words_before_preprocessing"] <- "n_words_raw"
rownames(raw) <- raw$row_id
load(file.path(data_dir, "dtm_recensioni.RData"))
dtm <- dtm_recensioni$dtm

# reviews in the final DTM (rownames(dtm) are the row numbers of the csv)
kept <- raw[rownames(dtm), ]
stopifnot(nrow(kept) == nrow(dtm), !any(is.na(kept$nome_struttura)))
kept$n_words_dtm <- rowSums(dtm)

save_tex <- function(tab, name, caption, digits = 2) {
  print(xtable(tab, caption = caption, digits = digits),
        file = paste(out_dir, "/", name, ".tex", sep = ""),
        include.rownames = FALSE, booktabs = TRUE)
}


# T1. Reviews and facilities by municipality ----------------------------------

tab_comune <- raw %>%
  group_by(Municipality = comune) %>%
  summarise(Facilities = n_distinct(nome_struttura),
            Reviews_raw = n(), .groups = "drop") %>%
  left_join(kept %>% count(Municipality = comune, name = "Reviews"), by = "Municipality") %>%
  mutate(Reviews = ifelse(is.na(Reviews), 0L, Reviews),
         Share = round(100 * Reviews / sum(Reviews), 1)) %>%
  arrange(desc(Reviews))
print(tab_comune)
save_tex(tab_comune, "tab_municipality",
         "Facilities and reviews by municipality, before and after preprocessing.", 1)


# T2. Reviews per facility ----------------------------------------------------

per_fac <- kept %>% count(nome_struttura, tipologia, name = "n") %>% arrange(desc(n))
tab_fac <- per_fac %>%
  group_by(Type = tipologia) %>%
  summarise(Facilities = n(), Reviews = sum(n), Median = median(n),
            Min = min(n), Max = max(n), .groups = "drop") %>%
  bind_rows(per_fac %>% summarise(Type = "Total", Facilities = n(), Reviews = sum(n),
                                  Median = median(n), Min = min(n), Max = max(n)))
print(tab_fac)
save_tex(tab_fac, "tab_facilities", "Reviews per facility after preprocessing.", 0)

concentration <- c(
  raw_entries   = nrow(raw),
  kept_reviews  = nrow(kept),
  removed       = nrow(raw) - nrow(kept),
  removed_le3_words = sum(raw$n_words_raw <= 3) - sum(kept$n_words_raw <= 3),
  share_top10   = round(sum(head(per_fac$n, 10)) / sum(per_fac$n), 3)
)
print(concentration)


# T3. Document lengths before / after preprocessing (R2 Minor 8) ---------------

len_summary <- function(x) c(Mean = mean(x), Median = median(x), Q1 = quantile(x, .25),
                             Q3 = quantile(x, .75), Min = min(x), Max = max(x))
tab_len <- rbind(
  "Reviews, raw (all entries)"        = len_summary(raw$n_words_raw),
  "Reviews, raw (retained)"           = len_summary(kept$n_words_raw),
  "Reviews, after preprocessing"      = len_summary(kept$n_words_dtm)
)
tab_len <- data.frame(Corpus = rownames(tab_len), round(tab_len, 1), row.names = NULL)
colnames(tab_len) <- c("Corpus", "Mean", "Median", "Q1", "Q3", "Min", "Max")
print(tab_len)
save_tex(tab_len, "tab_lengths", "Document length (number of tokens) before and after preprocessing.", 1)


# T4. Mean topic proportions by review characteristics -----------------------

load(file.path(fit_dir, "final_reviews_K3.RData"))
fit <- fit$flda_par
K <- 3
theta_hat <- apply(fit$theta_post, 1:2, mean)   # D x K, rows in the order of dtm
phi_hat   <- apply(fit$phi_post, 1:2, mean)     # V x K
stopifnot(nrow(theta_hat) == nrow(kept))
colnames(theta_hat) <- paste0("T", 1:K)

df <- cbind(kept, theta_hat)
df$length_tercile <- factor(ntile(df$n_words_raw, 3), labels = c("Short", "Medium", "Long"))

mean_theta_by <- function(var, label) {
  df %>% group_by(Level = as.character(.data[[var]])) %>%
    summarise(n = n(), across(all_of(colnames(theta_hat)), mean), .groups = "drop") %>%
    mutate(Variable = label, .before = 1)
}
tab_cov <- bind_rows(
  mean_theta_by("tipologia", "Facility type"),
  mean_theta_by("sesso", "Gender"),
  mean_theta_by("length_tercile", "Review length"),
  mean_theta_by("comune", "Municipality")
)
print(tab_cov, n = Inf)
save_tex(tab_cov, "tab_topic_covariates",
         "Mean estimated topic proportions by review characteristics.", 3)


# T5. Facility effect: ICC and covariates ------------------------------------

logit <- function(p) log(p / (1 - p))
df$log_len <- log(df$n_words_raw)

tab_icc <- data.frame(Topic = colnames(theta_hat), ICC = NA, ICC_adj = NA)
cov_models <- vector("list", K)
for (k in 1:K) {
  df$y <- logit(theta_hat[, k])
  m0 <- lmer(y ~ 1 + (1 | nome_struttura), data = df)
  m1 <- lmer(y ~ tipologia + sesso + log_len + (1 | nome_struttura), data = df)
  icc_of <- function(m) {
    vc <- as.data.frame(VarCorr(m))
    vc$vcov[vc$grp == "nome_struttura"] / sum(vc$vcov)
  }
  tab_icc$ICC[k] <- icc_of(m0)       # share of variance between facilities
  tab_icc$ICC_adj[k] <- icc_of(m1)   # same, net of the covariates
  cov_models[[k]] <- m1
}
print(tab_icc)
save_tex(tab_icc, "tab_icc",
         "Intraclass correlation of the logit topic proportions within facilities.", 3)
lapply(cov_models, function(m) round(summary(m)$coefficients, 3))


# T6. Stability of the topics (long: 1 + R refits of 10,000 iterations) -------

refit_fldapar <- function(dtm_sub, seed = SEED_MCMC) {
  V <- ncol(dtm_sub)
  alpha <- rep(50, K) / K
  f <- EFLDA::collapsed_gibbs(dtm_sub, K = K, alpha = alpha, beta = rep(1, V),
                              tau = rep(sum(alpha) * 1.5, K), p = rep(1 / K, K),
                              niter = 10000, warmup = 0.5, seed = seed, init.z = NULL,
                              verbose = FALSE, all.post = FALSE, data_output = TRUE,
                              type = "EFD")
  apply(f$phi_post, 1:2, mean)
}
match_cosine <- function(phi_ref, phi_new) {
  cs <- crossprod(phi_ref, phi_new) /
    outer(sqrt(colSums(phi_ref^2)), sqrt(colSums(phi_new^2)))
  perm <- solve_LSAP(cs, maximum = TRUE)
  cs[cbind(1:K, as.integer(perm))]
}

n_fac <- table(kept$nome_struttura)

# (a) without facilities with < 3 reviews or above the 95th percentile
fac_a <- names(n_fac)[n_fac >= 3 & n_fac <= quantile(n_fac, 0.95)]
idx_a <- which(kept$nome_struttura %in% fac_a)
dtm_a <- dtm[idx_a, ]
cos_a <- match_cosine(phi_hat, refit_fldapar(dtm_a))

# (b) at most m reviews per facility, R random subsamples
m <- 20; R <- 5
cos_b <- matrix(NA, R, K)
set.seed(2026)
for (r in 1:R) {
  idx_b <- unlist(lapply(split(seq_len(nrow(kept)), kept$nome_struttura),
                         function(i) if (length(i) > m) sample(i, m) else i))
  cos_b[r, ] <- match_cosine(phi_hat, refit_fldapar(dtm[idx_b, ], seed = SEED_MCMC + r))
}

tab_stab <- rbind(
  data.frame(Check = sprintf("Excluding facilities with < 3 or > %d reviews (%d reviews, %d facilities)",
                             as.integer(quantile(n_fac, 0.95)), length(idx_a), length(fac_a)),
             t(cos_a)),
  data.frame(Check = sprintf("At most %d reviews per facility, mean of %d subsamples", m, R),
             t(colMeans(cos_b))),
  data.frame(Check = sprintf("At most %d reviews per facility, minimum", m),
             t(apply(cos_b, 2, min)))
)
colnames(tab_stab) <- c("Check", paste0("T", 1:K))
print(tab_stab)
save_tex(tab_stab, "tab_stability",
         "Cosine similarity between the topics of the main solution and those of the refits.", 3)

save(tab_comune, tab_fac, concentration, tab_len, tab_cov, tab_icc, tab_stab, cos_b,
     file = paste(out_dir, "/r3m6_results.RData", sep = ""))
