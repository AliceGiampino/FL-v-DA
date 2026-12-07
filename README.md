# FL-v-DA

Code and data for the paper **"Comparing the Thematic Structure of Stakeholder and Visitor Narratives in Tourism Governance: An Interpretable Workflow Based on Flexible Topic Modeling"**.

The repository reproduces every computational stage of the workflow: preprocessing, estimation of the competing topic models, model selection, topic tables, similarity matrix, sub-topics, MCMC diagnostics and the analyses of the review corpus. The double coding of the cross-corpus protocol is a human judgement and is documented in Section E of the Supplementary Material.

## Structure

```         
data/
  dtm_interviste.RData     interview DTM (15 x 497), rows R01-R15, and the 4 folds over tokens
  dtm_recensioni.RData     review DTM (1,803 x 379), rows = row numbers of the review file, and the
                           indices of the 361 test reviews of the 80/20 split
  interviews_metadata.csv  per interview: answer segments, words before and tokens after preprocessing
  reviews_metadata.csv     per entry (3,458): facility code F01-F36, type, municipality, reviewer gender,
                           words before preprocessing, retained in the DTM
  it_en.csv                Italian-English translation of the interview vocabulary (figures and tables)
  dict_it_en.csv           translation aligned with the review vocabulary (similarity matrix)
  interview_structure.md   interview guide
R/                         scripts, to be run in numerical order from the repository root
python/BERTopic_VdA.ipynb  BERTopic protocol (Google Colab)
       diagnostic_protocol_steps_2_3_6 (Google Colab, step 2,3,6 of Cross-corpus diagnostic protocol)
stan/FDReg_NoCov.stan      FD regression used to initialize the Bayesian FLDA
results/                   CSV outputs reported in the paper and in the SM
figures/                   figures produced by the scripts
```

## Data that are not released

-   **Interview transcripts** (`data/raw/interviste.csv`): they contain identifying information on the respondents. Interviews are identified by the codes R01-R15 used in the paper. The DTM and the metadata are sufficient to run every script from `03` onwards.
-   **Review texts** (`data/raw/recensioni.csv`): subject to the platform's terms of use. Facilities are identified by codes F01-F36.

Scripts `01`, `02` and the BERTopic notebook need the raw files and are released to document every transformation applied to the texts. Running `01` on the transcripts reproduces the released interview DTM (same 497 terms; 14,736 against 14,733 tokens).

## Scripts and where their results appear

| Script                                                | Content                                                                                            | Paper / SM         |
|-------------------------------------------------------|----------------------------------------------------------------------------------------------------|--------------------|
| `00_setup.R`                                          | paths, seeds, settings                                                                             |                    |
| `01_preprocessing_interviews.R`                       | normalization of the Italian transcripts (full replacement dictionary), DTM, 4 folds over tokens   | Sec. 4.2           |
| `02_preprocessing_reviews.R`                          | English reviews: stopwords, lemmatization, dictionary filter (with token counts), DTM, 80/20 split | Sec. 4.3           |
| `03_interviews_cv4.R`                                 | LDA, FLDA-pre, FLDA, FLDA-par, 4-fold CV, K = 3,...,15                                             | Fig. 3, SM C       |
| `04_reviews_split8020.R`                              | same models, 80/20 split, document completion                                                      | Fig. 6, SM D       |
| `05_nmf_ctm_interviews_cv4.R`                         | NMF and CTM on the same folds                                                                      | Fig. 3, SM A, C    |
| `06_nmf_ctm_reviews_split8020.R`                      | NMF and CTM on the same split; CTM convergence                                                     | Fig. 6, SM A, D    |
| `07_perplexity_summary.R`                             | tables, selection rule, paired differences, figures                                                | Sec. 4.2-4.3       |
| `08_coherence_interviews.R`, `09_coherence_reviews.R` | model-level UMass coherence for every model and K                                                  | SM C, D            |
| `10_final_fits.R`                                     | selected solutions on the full corpora (seed 42)                                                   | Sec. 4.2-4.3       |
| `11_wordclouds.R`                                     | word clouds                                                                                        | Fig. 4, 7          |
| `12_topic_tables_similarity.R`                        | document lengths, topic tables (phi, FREX, prevalence), similarity matrix                          | Tab. 1-3, SM D, E  |
| `13_subtopics_interviews.R`                           | sub-topics of the interviews                                                                       | Tab. of sub-topics |
| `14_reviews_facilities_nesting.R`                     | facilities, covariates, ICC, stability to facilities                                               | SM D               |
| `15_mcmc_diagnostics.R`, `16_trace_plots.R`           | split-R-hat, ESS, label switching, trace plots                                                     | SM F               |
| `17_vocabulary_overlap.R`                             | overlap of the two vocabularies                                                                    | SM E               |

Running times: `03` and `04` fit four Gibbs samplers of 10,000 iterations for each of the 52 (fold, K) and 13 K tasks; they run in parallel and skip tasks whose output already exists in `fits/`.

## Requirements

R (\>= 4.3) with `EFLDA` (link in the paper), `rstan`, `NMF`, `topicmodels`, `slam`, `tm`, `textstem`, `hunspell`, `stopwords`, `dplyr`, `tidyr`, `ggplot2`, `ggwordcloud`, `lme4`, `clue`, `xtable`, `posterior`. BERTopic: Python 3 with `bertopic`, `sentence-transformers`, `spacy`, `nltk` (see the notebook).

## Seeds

All seeds are set in `R/00_setup.R`: 525 for the folds and the 80/20 split, 42 for every Gibbs sampler and Stan fit, 1-3 for the random halves of the test reviews, 20261130 for the permutation benchmark; BERTopic uses seeds 1-5.
