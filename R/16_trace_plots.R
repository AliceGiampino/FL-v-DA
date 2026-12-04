## =====================================================================
## 16_trace_plots.R
##  Trace plots of the final FLDA-par fits (same style as the simulation script)
##  - theta: 3 documents x K topics (topic ~ document grid)
##  - phi:   the most probable word of each of the first 3 topics x K topics
##  No refitting: uses previously saved draws (5,000 post-burn-in draws, seed 42).
##  Dashed red line: posterior mean (no true parameter value is available).
##
##  Documents shown: interviews R05 (mainly S5), R10 and R15 (mainly S2); reviews at
##  positions 70, 179, 1138 of the DTM, one for each topic among the reviews in which
##  it is the most prevalent (T2, T3, T1). Words: the most probable word of each of the
##  first three topics. No relabelling is needed: 15_mcmc_diagnostics.R found no
##  label switching (0 of 5,000 draws).
## =====================================================================

source("R/00_setup.R")
library(ggplot2)

diag_dir  <- file.path(res_dir, "mcmc")

corpora <- list(
  interviste = list(fit_file = file.path(fit_dir, "final_interviews_K5.RData"), dtm_file = "dtm_interviste.RData",
                    get_fit = function(e) e$fit$flda_par, lab = "S", codes = TRUE,
                    docs = c("R05", "R10", "R15")),
  recensioni = list(fit_file = file.path(fit_dir, "final_reviews_K3.RData"), dtm_file = "dtm_recensioni.RData",
                    get_fit = function(e) e$fit$flda_par, lab = "T", codes = FALSE,
                    docs = c(70, 179, 1138))      # positions in the DTM: one review per topic
)
tema <- theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(),
        axis.text = element_text(size = 11), axis.title = element_text(size = 14),
        strip.text = element_text(size = 12))

for (cname in names(corpora)) {
  cc <- corpora[[cname]]
  e <- new.env(); load(cc$fit_file, envir = e)
  fit <- cc$get_fit(e)
  load(file.path(data_dir, cc$dtm_file))
  Y <- if (cc$codes) dtm_interviste$dtm else dtm_recensioni$dtm
  th <- fit$theta_post; ph <- fit$phi_post           # D x K x S, V x K x S
  # local alignment for the selected review, for visualization only
  if (cname == "recensioni") {th <- align_local_theta(theta = th, doc = 70, topics = c(1, 2),threshold = 0.25)}
  D <- dim(th)[1]; K <- dim(th)[2]; S <- dim(th)[3]

  docs <- if (cc$codes) match(cc$docs, rownames(Y)) else cc$docs
  stopifnot(!anyNA(docs), all(docs <= D))
  doc_names <- if (cc$codes) rownames(Y)[docs] else paste("Review", docs)

  df_th <- do.call(rbind, lapply(seq_along(docs), function(i) do.call(rbind, lapply(1:K, function(k)
    data.frame(iteration = 1:S, value = th[docs[i], k, ],
               document = doc_names[i], topic = paste0(cc$lab, k))))))
  df_th$document <- factor(df_th$document, levels = doc_names)

  p_th <- ggplot(df_th, aes(iteration, value)) +
    geom_line(colour = "black", alpha = 0.8, linewidth = 0.3) +
    geom_hline(data = aggregate(value ~ document + topic, df_th, mean), aes(yintercept = value),
               colour = "red", linetype = "dashed", linewidth = 0.6) +
    facet_grid(topic ~ document) + ylim(0, 1) +
    labs(x = "Iteration", y = expression(theta)) + tema
  ggsave(file.path(diag_dir, sprintf("trace_theta_%s.pdf", cname)), p_th,
         width = 10, height = 1.6 * K + 1)

  ## Words: the most probable word of each of the first 3 topics (fixed selection rule)
  phi_mean <- apply(ph, 1:2, mean)
  words <- unique(sapply(1:min(3, K), function(k) which.max(phi_mean[, k])))
  wnames <- colnames(Y)[words]
  if (cc$codes) {                                    # interviews: English labels of the word clouds
    d_cl  <- read.csv(file.path(data_dir, "it_en.csv"), stringsAsFactors = FALSE, encoding = "UTF-8")
    it_en <- setNames(d_cl$en, enc2utf8(d_cl$it))
    wnames <- gsub("_", " ", ifelse(wnames %in% names(it_en), it_en[wnames], wnames))
  }
  df_ph <- do.call(rbind, lapply(seq_along(words), function(i) do.call(rbind, lapply(1:K, function(k)
    data.frame(iteration = 1:S, value = ph[words[i], k, ],
               word = wnames[i], topic = paste0(cc$lab, k))))))
  df_ph$word <- factor(df_ph$word, levels = wnames)

  p_ph <- ggplot(df_ph, aes(iteration, value)) +
    geom_line(colour = "black", alpha = 0.8, linewidth = 0.3) +
    geom_hline(data = aggregate(value ~ word + topic, df_ph, mean), aes(yintercept = value),
               colour = "red", linetype = "dashed", linewidth = 0.6) +
    facet_grid(topic ~ word, scales = "free_y") +
    labs(x = "Iteration", y = expression(phi)) + tema
  ggsave(file.path(diag_dir, sprintf("trace_phi_%s.pdf", cname)), p_ph,
         width = 10, height = 1.6 * K + 1)

  cat(cname, ": documenti", paste(doc_names, collapse = ", "),
      "| parole", paste(wnames, collapse = ", "), "\n")
}
