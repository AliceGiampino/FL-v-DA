## 17_vocabulary_overlap.R
# =====================================================================
# Vocabulary overlap: reviews (EN) vs interviews (IT, translated to EN)
# =====================================================================
# The interview vocabulary (497 Italian lemmas) is mapped to English base
# forms (singular nouns, bare verbs) via the dictionary below.
#  - proper nouns / place names are kept as they are (aosta, bard, cogne...)
#  - "-" = lemmatizer noise with no translation (cera, carire, sire): dropped
#  - several Italian words can map to the same English word (stare/rimanere
#    -> stay): their frequencies are summed
#  - ambiguous words got the most likely meaning in a tourism context
#    (personale -> staff, fine -> end, via -> street, piano -> plan):
#    edit the dictionary if needed
#  - translations aligned with the reviews vocabulary where an equivalent
#    form exists (strutture -> structure, caratteristica -> characteristic,
#    credo -> think, vero -> real, cima -> top)
#  - also covers the words produced by the corrected preprocessing
#    (fortezza, vista, porta, letto, subito, sito, gita, ...); meta = destination
#    (metà is now mapped to "mezzo")
# =====================================================================

source("R/00_setup.R")
dict_it_en <- read.csv(file.path(data_dir, "dict_it_en.csv"), stringsAsFactors = FALSE, encoding = "UTF-8")
load(file.path(data_dir, "dtm_interviste.RData"))
load(file.path(data_dir, "dtm_recensioni.RData"))

# Vocabularies and frequencies ----------------------------------------------
# (if the dtms are already matrices, drop $dtm)

m_r <- as.matrix(dtm_recensioni$dtm)
m_i <- as.matrix(dtm_interviste$dtm)

voc_r  <- colnames(m_r)
voc_i  <- enc2utf8(colnames(m_i))
freq_r <- colSums(m_r)
freq_i <- setNames(colSums(m_i), voc_i)


# Translation of the interview vocabulary --------------------------------------

idx <- match(voc_i, enc2utf8(dict_it_en$it))
voc_i_en <- dict_it_en$en[idx]

# words not found in the dictionary (e.g. encoding issues with accents): kept as they are
if(any(is.na(idx))){
  message("Not in dictionary, kept untranslated: ", paste(voc_i[is.na(idx)], collapse = ", "))
  voc_i_en[is.na(idx)] <- voc_i[is.na(idx)]
}

trad <- voc_i_en                                      # English word for each Italian word
keep <- trad != "-"
freq_i_en <- tapply(freq_i[keep], trad[keep], sum)     # frequencies summed by English word
voc_i_en  <- names(freq_i_en)


# Overlap table -----------------------------------------------------------------

shared <- intersect(voc_r, voc_i_en)
only_r <- setdiff(voc_r, voc_i_en)
only_i <- setdiff(voc_i_en, voc_r)
uni    <- union(voc_r, voc_i_en)

overlap_en <- data.frame(
  Measure = c("Vocabulary size - reviews",
              "Vocabulary size - interviews (translated)",
              "Shared words",
              "Reviews only",
              "Interviews only",
              "Union",
              "Jaccard index (shared / union)",
              "% of reviews vocabulary shared",
              "% of interviews vocabulary shared",
              "% of reviews tokens covered by shared words",
              "% of interviews tokens covered by shared words"),
  Value = c(length(voc_r),
            length(voc_i_en),
            length(shared),
            length(only_r),
            length(only_i),
            length(uni),
            round(length(shared) / length(uni), 3),
            round(100 * length(shared) / length(voc_r), 1),
            round(100 * length(shared) / length(voc_i_en), 1),
            round(100 * sum(freq_r[shared]) / sum(freq_r), 1),
            round(100 * sum(freq_i_en[shared]) / sum(freq_i_en), 1))
)
overlap_en
write.csv(overlap_en, file.path(res_dir, "vocabulary_overlap.csv"), row.names = FALSE)


# Shared words, with the original Italian words ----------------------------------

it_by_en <- tapply(voc_i[keep], trad[keep], paste, collapse = ", ")

tab_shared <- data.frame(word = shared,
                         italian = as.character(it_by_en[shared]),
                         freq_reviews = as.numeric(freq_r[shared]),
                         freq_interviews = as.numeric(freq_i_en[shared]),
                         row.names = NULL)
tab_shared <- tab_shared[order(-(tab_shared$freq_reviews + tab_shared$freq_interviews)), ]
rownames(tab_shared) <- NULL
tab_shared

# Matches with the same word but a different sense in the two corpora:
# fiera (trade fair) vs "fair" (adj.), impianti (ski lifts) vs "lift" (elevator),
# chiudere (to close) vs "close" (nearby), resto (remainder) vs "rest" (relax),
# riuscire (manage to) vs "manage" (run a business).
# Overlap recomputed without them, as a robustness check:
ambiguous <- c("fair", "lift", "close", "rest", "manage")
shared_strict <- setdiff(shared, ambiguous)
c(shared = length(shared),
  shared_strict = length(shared_strict),
  jaccard_strict = round(length(shared_strict) / length(uni), 3),
  pct_tokens_reviews_strict = round(100 * sum(freq_r[shared_strict]) / sum(freq_r), 1),
  pct_tokens_interviews_strict = round(100 * sum(freq_i_en[shared_strict]) / sum(freq_i_en), 1))

# most frequent words exclusive to each corpus
head(sort(freq_r[only_r], decreasing = TRUE), 20)
head(sort(freq_i_en[only_i], decreasing = TRUE), 20)