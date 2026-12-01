## =====================================================================
## 12_topic_tables_similarity.R
##   1. document lengths before / after preprocessing (SM table of lengths; R2 Minor 8)
##   2. topic tables with phi, FREX and prevalence (Tables 1 and 3 of the paper)
##   3. cross-corpus similarity matrix S1-S5 x T1-T3 (Table 2; protocol Steps 2-3)
## Input: released data + fits of 10_final_fits.R
## Output: results/document_lengths.csv, topics_*_phi_frex.csv, similarity_S_T*.csv
## The similarity files must NOT be shown to the coders before the double coding.
## =====================================================================

source("R/00_setup.R")
out_dir <- res_dir
int_fit_file <- file.path(fit_dir, "final_interviews_K5.RData")
rev_fit_file <- file.path(fit_dir, "final_reviews_K3.RData")
dict_file       <- file.path(data_dir, "dict_it_en.csv")   # translation aligned with the review vocabulary
cloud_dict_file <- file.path(data_dir, "it_en.csv")        # translation of the word clouds and tables
ambiguous_en <- c("fair", "lift", "close", "rest", "manage", "staff", "end", "street", "plan")
model_name <- "flda_par"
glove_file <- "glove.6B.300d.txt"     # optional, not used in the paper
rev_subst <- character(0)

set.seed(SEED_PERM)
B_perm <- 1000
M_top  <- 20

## ---------------------------------------------------------------------
## Loading functions
## ---------------------------------------------------------------------
load_obj <- function(file) {
  e <- new.env(); nm <- load(file, envir = e)
  if (length(nm) == 1) e[[nm]] else as.list(e)
}
as_dtm <- function(x) {                          # accetta matrice, DTM tm, o lista con $dtm
  if (is.list(x) && !is.null(x$dtm)) x <- x$dtm
  as.matrix(x)
}
## Extracts phi or theta for the model; tries several object structures. If none is found, prints
## the object structure: adapt this function accordingly.
get_par <- function(fit, what, model = model_name) {
  cand <- list(fit[[paste0(what, "_mean")]][[model]],
               fit[[model]][[paste0(what, "_mean")]],
               fit[[model]][[paste0(what, "_post")]],
               fit[[model]][[what]],
               fit[[paste0(what, "_post")]],      # standalone saved EFLDA object (reviews)
               fit[[paste0(what, "_mean")]],
               fit[[what]])
  for (x in cand) if (!is.null(x) && (is.matrix(x) || is.array(x))) return(x)
  str(fit, max.level = 2)
  stop(what, " non trovato per ", model, ": adattare get_par()")
}
orient <- function(x, n_rows) {                  # converts to n_rows x K (averages over draws for a 3D array)
  if (length(dim(x)) == 3) x <- apply(x, c(1, 2), mean)
  if (nrow(x) != n_rows && ncol(x) == n_rows) x <- t(x)
  stopifnot(nrow(x) == n_rows)
  x
}
get_phi <- function(fit, dtm) {                  # V x K, columns sum to 1
  ph <- orient(get_par(fit, "phi"), ncol(dtm))
  ph <- sweep(ph, 2, colSums(ph), "/")
  rownames(ph) <- enc2utf8(colnames(dtm)); ph
}
get_theta <- function(fit, dtm) {                # D x K, rows sum to 1
  th <- orient(get_par(fit, "theta"), nrow(dtm))
  th / rowSums(th)
}

## ---------------------------------------------------------------------
## Data
## ---------------------------------------------------------------------
read_any <- function(file) if (grepl("\\.csv$", file, ignore.case = TRUE))
  read.csv(file, stringsAsFactors = FALSE, encoding = "UTF-8", check.names = FALSE) else load_obj(file)

Y_int <- as_dtm(load_obj(file.path(data_dir, "dtm_interviste.RData")))   # rows R01-R15
Y_rev <- as_dtm(load_obj(file.path(data_dir, "dtm_recensioni.RData")))
md_int <- read.csv(file.path(data_dir, "interviews_metadata.csv"), stringsAsFactors = FALSE)
md_rev <- read.csv(file.path(data_dir, "reviews_metadata.csv"), stringsAsFactors = FALSE)
fit_int <- load_obj(int_fit_file)
fit_rev <- load_obj(rev_fit_file)

phi_S <- get_phi(fit_int, Y_int); colnames(phi_S) <- paste0("S", seq_len(ncol(phi_S)))
phi_T <- get_phi(fit_rev, Y_rev); colnames(phi_T) <- paste0("T", seq_len(ncol(phi_T)))
th_S  <- get_theta(fit_int, Y_int)
th_T  <- get_theta(fit_rev, Y_rev)
prev_S <- colMeans(th_S); names(prev_S) <- colnames(phi_S)
prev_T <- colMeans(th_T); names(prev_T) <- colnames(phi_T)
## IMPORTANT: topic order must match the word clouds (S1..S5, T1..T3).
## Check against the top words printed in Section 2 and, if necessary, reorder
## phi and theta here, e.g. phi_S <- phi_S[, c(2, 1, 3, 5, 4)] (and likewise for th_S).

## =====================================================================
## 1. DOCUMENT LENGTHS (Table S8)
## =====================================================================
len_stat <- function(x) c(Mean = mean(x), Median = median(x),
                          Q1 = unname(quantile(x, 0.25)), Q3 = unname(quantile(x, 0.75)),
                          Min = min(x), Max = max(x))

lengths_tab <- rbind(
  "Reviews, all entries, pre-preprocessing" = len_stat(md_rev$words_before_preprocessing),
  "Reviews, retained, pre-preprocessing"    = len_stat(md_rev$words_before_preprocessing[md_rev$retained]),
  "Reviews, after preprocessing"            = len_stat(rowSums(Y_rev)),
  "Interviews, pre-preprocessing"           = len_stat(md_int$words_before_preprocessing),
  "Interviews, after preprocessing"         = len_stat(rowSums(Y_int)))
print(round(lengths_tab, 1))
cat("Interviews: answer segments per interview (median, min, max):",
    median(md_int$answer_segments), min(md_int$answer_segments), max(md_int$answer_segments),
    " total:", sum(md_int$answer_segments), "\n")

fmt <- function(v) ifelse(abs(v - round(v)) < 1e-9, format(round(v), big.mark = ","),
                          formatC(v, format = "f", digits = 1, big.mark = ","))
cat("\n%% LaTeX: righe per tab:lengths dell'SM\n")
for (r in rownames(lengths_tab))
  cat(r, " & ", paste(fmt(lengths_tab[r, ]), collapse = " & "), " \\\\\n", sep = "")
write.csv(round(lengths_tab, 2), file.path(out_dir, "document_lengths.csv"))

## Translation (used in Sections 2 and 3). Translation of phi_S into the English vocabulary.
##     - multiple Italian words -> same English word: probabilities are summed
##       (amalgamation: the English word receives the mass of all corresponding Italian words)
##     - one Italian word -> multiple translations: probability mass is split equally
##     - untranslated words (or "-"): retained as "it:word" (included in the union vocabulary,
##       but never in the shared vocabulary), so the total mass remains 1
##     The columns of phi_S_en still sum to 1.
translate_phi <- function(phi_it, trad, drop_it = character(0)) {
  phi_it <- phi_it[!rownames(phi_it) %in% drop_it, , drop = FALSE]
  phi_it <- sweep(phi_it, 2, colSums(phi_it), "/")
  pairs <- do.call(rbind, lapply(seq_len(nrow(trad)), function(i) {
    en <- trimws(tolower(strsplit(trad$en[i], "[/;,|]")[[1]]))
    en <- en[en != "" & en != "-"]              # "-" = nessuna traduzione
    if (!length(en)) return(NULL)
    en <- ifelse(en %in% names(rev_subst), rev_subst[en], en)
    en <- unique(en)
    data.frame(it = trad$it[i], en = en, w = 1 / length(en))
  }))
  pairs <- pairs[pairs$it %in% rownames(phi_it), ]
  miss  <- setdiff(rownames(phi_it), pairs$it)
  if (length(miss)) {
    message(length(miss), " parole delle interviste senza traduzione (tenute come it:...): ",
            paste(head(miss, 20), collapse = ", "))
    pairs <- rbind(pairs, data.frame(it = miss, en = paste0("it:", miss), w = 1))
  }
  en_vocab <- sort(unique(pairs$en))
  A <- matrix(0, nrow(phi_it), length(en_vocab), dimnames = list(rownames(phi_it), en_vocab))
  A[cbind(match(pairs$it, rownames(phi_it)), match(pairs$en, en_vocab))] <- pairs$w
  out <- t(A) %*% phi_it
  stopifnot(all(abs(colSums(out) - 1) < 1e-8))
  out
}
## =====================================================================
## 2. TOP TERMS WITH PHI, FREX AND PREVALENCE
## =====================================================================
## FREX (Bischof and Airoldi 2012; Roberts, Stewart and Airoldi 2016): weighted harmonic
## mean of exclusivity and frequency ranks (within-topic ECDF); w = 0.5 as in stm.
frex <- function(phi, w = 0.5) {
  excl <- phi / rowSums(phi)
  ec   <- function(m) apply(m, 2, function(x) rank(x, ties.method = "max") / length(x))
  out  <- 1 / (w / ec(excl) + (1 - w) / ec(phi))
  dimnames(out) <- dimnames(phi); out
}

## Italian-to-English dictionary (same for tables, word clouds and similarity: protocol Step 1)
if (!exists("dict_it_en")) dict_it_en <- read.csv(dict_file, stringsAsFactors = FALSE, encoding = "UTF-8")
trad <- data.frame(it = enc2utf8(trimws(dict_it_en$it)), en = trimws(dict_it_en$en),
                   stringsAsFactors = FALSE)

## unique = TRUE: each word appears only in the topic where it has the highest phi, so
## the 10 words in each topic differ from those in the other topics (generic words
## such as say/valley are not repeated across all topics). Words remain ordered by phi.
top_table <- function(phi, prev, n = 10, label = identity, digits = 3, unique = TRUE) {
  fx <- frex(phi)
  best <- colnames(phi)[apply(phi, 1, which.max)]
  res <- lapply(colnames(phi), function(k) {
    elig <- if (unique) which(best == k) else seq_len(nrow(phi))
    o  <- head(elig[order(phi[elig, k], decreasing = TRUE)], n)
    of <- order(fx[, k],  decreasing = TRUE)[1:n]
    of <- of[seq_along(o)]
    data.frame(topic = k, prevalence = round(prev[k], 3), rank = seq_along(o),
               word = rownames(phi)[o], label = label(rownames(phi)[o]),
               phi = round(phi[o, k], digits),
               frex_word = rownames(phi)[of], frex_label = label(rownames(phi)[of]),
               row.names = NULL)
  })
  do.call(rbind, res)
}
## Tables consistent with the word clouds: same 40 words per topic, same translation
## (it_en), and same aggregation of probabilities for words sharing a label. Unique words: each
## label appears only in the topic where it has the highest weight across word clouds. FREX: restricted to
## the 40 words in the topic word cloud, so every word in the tables is visible.
relabel <- function(w, lab) if (is.null(lab)) w else ifelse(w %in% names(lab), lab[w], w)
cloud_table <- function(phi, prev, lab = NULL, n_cloud = 40, n = 10, unique = TRUE) {
  K <- colnames(phi); n_cloud <- min(n_cloud, nrow(phi))
  cl <- lapply(K, function(k) {
    p <- sort(phi[, k], decreasing = TRUE)[1:n_cloud]
    sort(tapply(p, relabel(names(p), lab), sum), decreasing = TRUE)
  }); names(cl) <- K
  allw <- unique(unlist(lapply(cl, names)))
  best <- sapply(allw, function(w) K[which.max(sapply(cl, function(x) if (w %in% names(x)) x[[w]] else -Inf))])
  fx <- frex(phi)
  do.call(rbind, lapply(K, function(k) {
    v  <- cl[[k]]; if (unique) v <- v[best[names(v)] == k]
    v  <- head(v, n)
    top40 <- names(sort(phi[, k], decreasing = TRUE))[1:n_cloud]
    fw <- unique(relabel(top40[order(fx[top40, k], decreasing = TRUE)], lab))[seq_along(v)]
    data.frame(topic = k, prevalence = round(prev[k], 3), rank = seq_along(v),
               word = names(v), label = gsub("_", " ", names(v)), phi = round(as.numeric(v), 3),
               frex_label = gsub("_", " ", fw), row.names = NULL)
  }))
}
d_cl  <- read.csv(cloud_dict_file, stringsAsFactors = FALSE, encoding = "UTF-8")
it_en <- setNames(d_cl$en, enc2utf8(d_cl$it))
tab_S <- cloud_table(phi_S, prev_S, lab = it_en)
tab_T <- cloud_table(phi_T, prev_T)
write.csv(tab_S, file.path(out_dir, "topics_interviews_phi_frex.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(tab_T, file.path(out_dir, "topics_reviews_phi_frex.csv"), row.names = FALSE, fileEncoding = "UTF-8")

## LaTeX: rows = ranks, columns = topics; cell = "word (phi)". Below, the 10 FREX words.
latex_topics <- function(tab, n_frex = 10) {
  ks <- unique(tab$topic)
  cat("%% intestazione: ", paste(sprintf("%s ($\\bar\\theta=%.2f$)", ks,
                                         tab$prevalence[match(ks, tab$topic)]), collapse = " & "), "\n", sep = "")
  for (r in sort(unique(tab$rank)))
    cat(r, " & ", paste(sapply(ks, function(k) {
      x <- tab[tab$topic == k & tab$rank == r, ]
      if (nrow(x)) sprintf("%s (%.3f)", x$label, x$phi) else "" }), collapse = " & "), " \\\\\n", sep = "")
  cat("\\hline\nFREX & ", paste(sapply(ks, function(k)
    paste(head(tab$frex_label[tab$topic == k], n_frex), collapse = ", ")), collapse = " & "),
    " \\\\\n", sep = "")
}
cat("\n%% LaTeX: topic delle interviste\n"); latex_topics(tab_S)
cat("\n%% LaTeX: topic delle recensioni\n"); latex_topics(tab_T)


## 3d. Computation for all pairs, with a permutation benchmark (Step 3):
##     the weights of T_j are randomly reassigned to words in the review vocabulary.
sim_all <- function(phiS, phiT, M = M_top, B = B_perm) {
  Vc <- intersect(rownames(phiS), rownames(phiT))
  Vu <- union(rownames(phiS), rownames(phiT))
  out <- list()
  for (i in colnames(phiS)) for (j in colnames(phiT)) {
    p <- phiS[, i]; q <- phiT[, j]
    perm <- replicate(B, { qq <- setNames(sample(q), names(q)); c(
      lex = s_lex_shared(p, qq, Vc),
      sem = if (is.null(emb)) NA else cosine(centroid(p, M)$c, centroid(qq, M)$c)) })
    cS <- if (!is.null(emb)) centroid(p, M); cT <- if (!is.null(emb)) centroid(q, M)
    topS <- names(sort(p, decreasing = TRUE))[1:M]; topT <- names(sort(q, decreasing = TRUE))[1:M]
    out[[length(out) + 1]] <- data.frame(
      S = i, T = j,
      s_sem = if (is.null(emb)) NA else cosine(cS$c, cT$c),
      q95_sem = if (is.null(emb)) NA else quantile(perm["sem", ], 0.95),
      s_lex = s_lex_shared(p, q, Vc), q95_lex = quantile(perm["lex", ], 0.95),
      s_lex_union = s_lex_union(p, q, Vu),
      m_S = sum(p[Vc]), m_T = sum(q[Vc]),
      emb_S = if (is.null(emb)) NA else cS$n_emb, emb_mass_S = if (is.null(emb)) NA else cS$mass_emb,
      emb_T = if (is.null(emb)) NA else cT$n_emb, emb_mass_T = if (is.null(emb)) NA else cT$mass_emb,
      shared_top = paste(intersect(topS, topT), collapse = ", "),
      row.names = NULL)
  }
  res <- do.call(rbind, out)
  res$mark_lex <- res$s_lex > res$q95_lex
  res$mark_sem <- res$s_sem > res$q95_sem
  attr(res, "V_shared") <- length(Vc)
  res
}

sim <- sim_all(phi_S_en, phi_T)
cat("\nVocabolario condiviso:", attr(sim, "V_shared"), "parole\n")
print(sim[, c("S", "T", "s_sem", "s_lex", "s_lex_union", "m_S", "m_T", "mark_lex", "mark_sem")], digits = 3)

## Rank correlation between the two matrices (Step 2)
if (!is.null(emb)) cat("Spearman s_sem vs s_lex:",
                       round(cor(sim$s_sem, sim$s_lex, method = "spearman"), 3), "\n")

## Sensitivity analysis (Step 2): M = 10, 30; excluding words with ambiguous translations.
## No permutations (B = 1) to reduce computation time: only similarity values are needed.
sens <- rbind(
  cbind(variant = "M=10",        sim_all(phi_S_en, phi_T, M = 10, B = 1)),
  cbind(variant = "M=30",        sim_all(phi_S_en, phi_T, M = 30, B = 1)),
  cbind(variant = "no_ambiguous", sim_all(translate_phi(phi_S, trad, drop_it = ambig), phi_T, B = 1)))
sens <- sens[, c("variant", "S", "T", "s_sem", "s_lex", "s_lex_union", "m_S", "m_T")]
cat("Parole con traduzione ambigua tolte nella variante no_ambiguous:", paste(ambig, collapse = ", "), "\n")

## 3e. Saving results. The MD5 checksum documents that the matrix is fixed before
##     coding: record it in the audit trail. The files must NOT be shared with the coders.
f_sim <- file.path(out_dir, "similarity_S_T.csv")
write.csv(sim,  f_sim, row.names = FALSE)
write.csv(sens, file.path(out_dir, "similarity_S_T_sensitivity.csv"), row.names = FALSE)
cat("\nSalvato", f_sim, "il", format(Sys.time()), " md5:", unname(tools::md5sum(f_sim)), "\n")

## 3f. LaTeX for Table 2: cell = "s_sem (s_lex) [X]"; * if above the 95th percentile.
##     Add the pair code [X] after reconciliation.
star <- function(x, m) paste0(formatC(x, format = "f", digits = 2), ifelse(!is.na(m) & m, "*", ""))
cat("\n%% LaTeX: Tabella 2 (tab:simmatrix)\n")
cat(" & ", paste(sprintf("\\textbf{%s} [%.2f]", colnames(phi_T), prev_T), collapse = " & "), " \\\\\n", sep = "")
for (i in colnames(phi_S)) {
  r <- sim[sim$S == i, ]
  cells <- sapply(seq_len(nrow(r)), function(z) {
    sem <- if (is.na(r$s_sem[z])) "--" else star(r$s_sem[z], r$mark_sem[z])
    sprintf("%s (%s) [X]", sem, star(r$s_lex[z], r$mark_lex[z])) })
  cat(sprintf("\\textbf{%s} [%.2f] & ", i, prev_S[i]), paste(cells, collapse = " & "), " \\\\\n", sep = "")
}
## =====================================================================
## 3g. PROPOSED VARIANT: similarity after removing each corpus-specific background
## ---------------------------------------------------------------------
## In the 1 - JSD version, each topic includes words that are frequent throughout its
## corpus, and similarity ends up depending mainly on the column (T1/T3 vs T2)
## rather than on the pair. Here, over the shared vocabulary, each topic is expressed in
## centered log-ratios (clr), and the mean across topics within the same corpus is subtracted:
## the resulting profile measures how much the topic overweights or underweights each word relative to its corpus.
## Similarity is the cosine between these profiles: it is high when S_i and T_j
## overweight the same words. Benchmark: permutation of words (rows),
## using the same permutation for all review topics, preserving the structure across
## topics and breaking only the correspondence between words.
## =====================================================================
drop_generic <- c("stay")   
clr <- function(x) { lx <- log(pmax(x, 1e-12)); lx - mean(lx) }
resid_clr <- function(phi, Vc) {
  L <- apply(phi[Vc, , drop = FALSE], 2, function(x) clr(closure(x)))
  rownames(L) <- Vc
  L - rowMeans(L)
}
cosm <- function(a, b) sum(a * b) / sqrt(sum(a^2) * sum(b^2))
sim_centered <- function(phiS, phiT, drop = character(0), B = B_perm, n_words = 8) {
  Vc <- setdiff(intersect(rownames(phiS), rownames(phiT)), drop)
  RS <- resid_clr(phiS, Vc); RT <- resid_clr(phiT, Vc)
  out <- expand.grid(S = colnames(phiS), T = colnames(phiT), stringsAsFactors = FALSE)
  out$s_ctr <- mapply(function(i, j) cosm(RS[, i], RT[, j]), out$S, out$T)
  perm <- replicate(B, { RTp <- RT[sample(nrow(RT)), , drop = FALSE]
  mapply(function(i, j) cosm(RS[, i], RTp[, j]), out$S, out$T) })
  out$q95_ctr  <- apply(perm, 1, quantile, 0.95)
  out$mark_ctr <- out$s_ctr > out$q95_ctr
  ## Words contributing the most (overweighted in both topics): for the audit trail only
  out$top_contrib <- mapply(function(i, j) {
    v <- RS[, i] * RT[, j]; v <- v[RS[, i] > 0 & RT[, j] > 0]
    paste(names(sort(v, decreasing = TRUE))[seq_len(min(n_words, length(v)))], collapse = ", ")
  }, out$S, out$T)
  out$n_shared <- length(Vc)
  out[order(out$S, out$T), ]
}
sim_ctr <- rbind(
  cbind(variant = "all_shared",  sim_centered(phi_S_en, phi_T)),
  cbind(variant = "no_generic",  sim_centered(phi_S_en, phi_T, drop = drop_generic)),
  cbind(variant = "no_ambiguous", sim_centered(translate_phi(phi_S, trad, drop_it = ambig), phi_T,
                                               drop = drop_generic)))
print(sim_ctr[, c("variant", "S", "T", "s_ctr", "q95_ctr", "mark_ctr")], digits = 3)
cat("\nMatrice s_ctr (no_generic), righe S, colonne T:\n")
x <- sim_ctr[sim_ctr$variant == "no_generic", ]
print(round(tapply(x$s_ctr, list(x$S, x$T), identity), 2))
write.csv(sim_ctr, file.path(out_dir, "similarity_S_T_centered.csv"), row.names = FALSE)