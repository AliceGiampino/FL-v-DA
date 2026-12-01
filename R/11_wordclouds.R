## =====================================================================
## 11_wordclouds.R - word clouds of the selected solutions (Figures 4 and 7)
## 40 most probable words per topic; interview words translated with data/it_en.csv,
## Italian words with the same translation summed.
## Input: fits of 10_final_fits.R
## =====================================================================

source("R/00_setup.R")
library(ggplot2)
library(ggwordcloud)

d_cl  <- read.csv(file.path(data_dir, "it_en.csv"), stringsAsFactors = FALSE, encoding = "UTF-8")
it_en <- setNames(d_cl$en, enc2utf8(d_cl$it))

## Interviews -------------------------------------------------------------
load(file.path(fit_dir, "final_interviews_K5.RData"))
load(file.path(data_dir, "dtm_interviste.RData"))
mean_phi <- apply(fit$flda_par$phi_post, c(1, 2), mean)
rownames(mean_phi) <- colnames(dtm_interviste$dtm)
K <- 5

# 8 distinct color palettes
topic_colors <- list(
  c("#1b9e77", "#66c2a5", "#a6dba0"),
  c("#d95f02", "#fc8d62", "#fdbb84"),
  c("#7570b3", "#8da0cb", "#b3cde3"),
  c("#e7298a", "#f768a1", "#fbb4b9"),
  c("#66a61e", "#a6d854", "#d9f0a3"),
  c("#1510e4", "#1550e4", "#b3cde3")
)

# OPEN PDF (large to avoid ggwordcloud layout errors)
pdf(file.path(fig_dir, "interviste_topics_eng.pdf"), width = 14, height = 10)
max_words <- 40  # number of words for wordcloud

for (k in 1:K) {

  topic_probs <- sort(mean_phi[, k], decreasing = TRUE)

  # Use top words (reduced)
  topic_probs <- topic_probs[1:min(max_words, length(topic_probs))]

  df <- data.frame(
    word = names(topic_probs),
    freq = as.numeric(topic_probs),
    stringsAsFactors = FALSE
  )

  df <- df[df$freq > 0 & !is.na(df$freq), ]

  df$word_en <- ifelse(df$word %in% names(it_en), it_en[df$word], df$word)

  df <- aggregate(freq ~ word_en, data = df, sum)
  names(df) <- c("word", "freq")

  p <- ggplot(df, aes(label = word, size = freq, color = freq)) +
    geom_text_wordcloud(
      rm_outside = TRUE,
      eccentricity = 1,
      grid_size = 8,
      shape = "circle"
    ) +
    scale_color_gradientn(colors = topic_colors[[k]]) +
    scale_size_area(max_size = 20) +
    theme_minimal(base_size = 16) +
    theme(
      panel.grid = element_blank(),
      plot.margin = margin(t = 15, r = 10, b = 10, l = 10)
    )

  print(p)
}

dev.off()


## Reviews ------------------------------------------------------------------
load(file.path(fit_dir, "final_reviews_K3.RData"))
load(file.path(data_dir, "dtm_recensioni.RData"))
mean_phi <- apply(fit$flda_par$phi_post, c(1, 2), mean)
rownames(mean_phi) <- colnames(dtm_recensioni$dtm)
K <- 3
topic_colors <- list(
  c("#1b9e77", "#66c2a5", "#a6dba0"),
  c("#d95f02", "#fc8d62", "#fdbb84"),
  c("#1510e4", "#1550e4", "#b3cde3")
)

# OPEN PDF (large to avoid ggwordcloud layout errors)
pdf(file.path(fig_dir, "recensioni_topics_flda_K3.pdf"), width = 14, height = 10)
max_words <- 40  # number of words for wordcloud

for (k in 1:K) {
  
  topic_probs <- sort(mean_phi[, k], decreasing = TRUE)
  
  # Use top words (reduced)
  topic_probs <- topic_probs[1:min(max_words, length(topic_probs))]
  
  df <- data.frame(
    word = names(topic_probs),
    freq = as.numeric(topic_probs),
    stringsAsFactors = FALSE
  )
  
  df <- df[df$freq > 0 & !is.na(df$freq), ]
  
  df <- aggregate(freq ~ word, data = df, sum)
  names(df) <- c("word", "freq")
  
  p <- ggplot(df, aes(label = word, size = freq, color = freq)) +
    geom_text_wordcloud(
      rm_outside = TRUE,
      eccentricity = 1,
      grid_size = 8,
      shape = "circle"
    ) +
    scale_color_gradientn(colors = topic_colors[[k]]) +
    scale_size_area(max_size = 20) +
    theme_minimal(base_size = 16) +
    theme(
      panel.grid = element_blank(),
      plot.margin = margin(t = 15, r = 10, b = 10, l = 10)
    )
  
  print(p)
}

dev.off()
