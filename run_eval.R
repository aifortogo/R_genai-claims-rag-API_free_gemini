# =====================================================================================================
# run_eval.R: evaluation of the RAG pipeline on the test set (pure R; only extra package: nnet)
# =====================================================================================================
#
# WHAT THIS SCRIPT DOES (step 2 of the project, about 2 minutes)
#   1. Loads the claims (data/claims.csv), indexes the clauses (data/conditions_generales.md) and
#      splits the claims into dev (176) and test (262).
#   2. RETRIEVAL: is the right clause retrieved? recall@1/3/5 and MRR, for BM25, TF-IDF and RRF.
#   3. FULL PIPELINE: accuracy of the coverage, decision, citation, amount, priority and "to verify"
#      flag, for the three retrieval methods.
#   4. ABLATION (RRF fusion): we remove the product filter and/or the query cleaning to measure what
#      each one brings.
#   5. SUPERVISED BASELINE, without RAG: TF-IDF + multinomial regression, trained on dev only.
#   6. SELECTIVE PREDICTION: we choose on dev a confidence threshold that aims at 90% accuracy, then
#      apply it to the test set to see what share of claims can go to automatic processing.
#   7. ERROR ANALYSIS: confusion matrix of the decisions and most confused clauses.
#   8. DETAILED CLASSIFICATION METRICS: accuracy, precision, recall, specificity, NPV, balanced
#      accuracy and MCC, for the decision (RAG and baseline) and for the "to verify" flag (RAG).
#
# GOLDEN RULE: everything that is TUNED (confidence threshold, vocabulary and weights of the baseline)
# is tuned on dev; every reported metric is computed on test.
#
# INPUTS    data/claims.csv, data/conditions_generales.md   (produced by gen_data.R, step 1)
# OUTPUTS   in results/:
#   metrics.json           all the metrics (read by make_figures.R, roi.R and the notebook)
#   predictions.csv        predictions of the RAG pipeline (RRF fusion) on test, one row per claim
#   selective_curve.csv    "automated share / accuracy" curve on test (figure 3)
#   confusion_decision.csv confusion matrix of the decision (rows = expected, columns = predicted)
#   top_confusions.csv     the 12 most frequent clause errors (expected, predicted, count)
#   classification_per_class.csv  one-vs-rest metrics of each decision class, RAG and baseline
#   (metrics.json also holds the `classification` key: overall metrics of the decision and of the flag)
#
# USAGE   from the project root:  Rscript R/run_eval.R
# =====================================================================================================

# Folder of this script, to find rag.R: with Rscript the path is known (--file=); with source() from
# RStudio, we test the working directory (project root or R/ folder).
.f <- sub("^--file=", "", grep("^--file=.+", commandArgs(FALSE), value = TRUE))
.rdir <- if (length(.f)) dirname(.f[1]) else if (file.exists("R/rag.R")) "R" else "."
source(file.path(.rdir, "rag.R"))   # pipeline functions + ROOT; also loads jsonlite (write_json, toJSON)
suppressPackageStartupMessages(library(nnet))   # nnet::multinom, for the supervised baseline

# ----------------------------------------------------------------------------- data and index
claims <- read.csv(file.path(ROOT, "data", "claims.csv"), stringsAsFactors = FALSE, encoding = "UTF-8", na.strings = "")
chunks <- load_chunks(file.path(ROOT, "data", "conditions_generales.md"))
ix <- build_index(chunks)   # the index is built on the clauses alone: it never sees the claims
dev <- claims[claims$split == "dev", ]; test <- claims[claims$split == "test", ]
cat(sprintf("chunks=%d clauses=%d dev=%d test=%d\n", length(chunks), length(ix$clause_ids), nrow(dev), nrow(test)))

# ----------------------------------------------------------------------------- metric functions
# Macro F1: mean, over each class, of F1 = 2 TP / (2 TP + FP + FN). Every class weighs the same, even a
# rare one; this is more demanding than accuracy when the classes are imbalanced.
#   y: expected values; p: predicted values. A class that is never found (TP = 0) scores 0.
macro_f1 <- function(y, p) mean(vapply(sort(unique(y)), function(c) {
  tp <- sum(y == c & p == c); fp <- sum(y != c & p == c); fn <- sum(y == c & p != c)
  if (tp == 0) 0 else 2 * tp / (2 * tp + fp + fn) }, numeric(1)))

# Safe division: returns 0 when the denominator is zero (for example a precision when no positive is
# predicted). Convention chosen so that metrics.json never contains an NA; keep it in mind when reading.
sdiv <- function(a, b) if (b == 0) 0 else a / b

# BINARY classification metrics, from the confusion matrix.
#   y         expected values; p  predicted values (same length)
#   positive  the value of y and p that counts as "positive" (the others are "negative")
# With TP, FP, TN, FN (true/false positives, true/false negatives):
#   accuracy          (TP + TN) / total                    share of correct answers
#   precision         TP / (TP + FP)                       when we say "positive", are we right?
#   recall            TP / (TP + FN)                       share of true positives found (sensitivity)
#   specificity       TN / (TN + FP)                       share of true negatives found (true negative rate)
#   npv               TN / (TN + FN)                       when we say "negative", are we right? (negative predictive value)
#   balanced_accuracy (recall + specificity) / 2           accuracy that does not favour the majority class
#   mcc               (TP x TN - FP x FN) / sqrt((TP+FP)(TP+FN)(TN+FP)(TN+FN))
#                     Matthews correlation coefficient: correlation between expected and predicted, from -1 to 1
#                     (0 = chance); the most reliable when the classes are imbalanced
# Also returns tp, fp, tn, fn. The counts are converted to numeric to avoid an integer overflow in the
# MCC product.
binary_metrics <- function(y, p, positive) {
  tp <- as.numeric(sum(y == positive & p == positive)); fp <- as.numeric(sum(y != positive & p == positive))
  tn <- as.numeric(sum(y != positive & p != positive)); fn <- as.numeric(sum(y == positive & p != positive))
  recall <- sdiv(tp, tp + fn); specificity <- sdiv(tn, tn + fp)
  list(tp = tp, fp = fp, tn = tn, fn = fn, accuracy = (tp + tn) / (tp + fp + tn + fn),
       precision = sdiv(tp, tp + fp), recall = recall, specificity = specificity, npv = sdiv(tn, tn + fn),
       balanced_accuracy = (recall + specificity) / 2,
       mcc = sdiv(tp * tn - fp * fn, sqrt((tp + fp) * (tp + fn) * (tn + fp) * (tn + fn))))
}

# MULTI-CLASS classification metrics (here the decision: couvert / exclu / a_verifier).
#   y  expected values; p  predicted values
# Returns a list:
#   per_class  one row per class, with the binary metrics "this class against all the others"
#              (column `class`); the accuracy there is the one-vs-rest one, not the overall accuracy
#   overall    accuracy (overall share of correct answers), balanced_accuracy (= mean recall over the classes),
#              macro_precision, macro_recall, macro_specificity, macro_npv (simple means over the classes,
#              every class weighs the same) and multi-class mcc (Gorodkin generalisation:
#              (c x N - sum(p_k x t_k)) / sqrt((N² - sum(p_k²)) (N² - sum(t_k²))),
#              with c = correct answers, N = size, t_k and p_k = expected and predicted counts of class k)
multiclass_metrics <- function(y, p) {
  cls <- sort(unique(c(y, p)))   # a class that is never predicted (or never expected) still counts
  per <- lapply(cls, function(k) binary_metrics(y, p, k))
  tab <- cbind(class = cls, as.data.frame(do.call(rbind, lapply(per, function(m) as.data.frame(m)))), stringsAsFactors = FALSE)
  N <- as.numeric(length(y)); c_ok <- as.numeric(sum(y == p))
  tk <- as.numeric(table(factor(y, cls))); pk <- as.numeric(table(factor(p, cls)))
  list(per_class = tab,
       overall = list(accuracy = c_ok / N, balanced_accuracy = mean(tab$recall), macro_precision = mean(tab$precision),
                      macro_recall = mean(tab$recall), macro_specificity = mean(tab$specificity), macro_npv = mean(tab$npv),
                      mcc = sdiv(c_ok * N - sum(pk * tk), sqrt((N^2 - sum(pk^2)) * (N^2 - sum(tk^2))))))
}

# Metrics of the RETRIEVAL alone (the generator does not take part).
#   df          claims to evaluate (columns texte, produit, clause_id)
#   method      "bm25", "tfidf" or "rrf"
#   use_filter  TRUE: we search only in the clauses of the claim's product
#   use_clean   TRUE: we clean the query before the search
# For each claim, we compute the RANK of the right clause in the ranking (1 = first).
# Returns recall@1, recall@3, recall@5 (share of claims where the rank is <= k) and mrr (mean of 1/rank).
# With the product filter, the clauses of the other product are ranked at the end of the list, so the rank always exists.
retrieval_metrics <- function(df, method, use_filter = TRUE, use_clean = TRUE) {
  ranks <- vapply(seq_len(nrow(df)), function(i) {
    r <- search(ix, if (use_clean) clean_query(df$texte[i]) else df$texte[i], method, product = if (use_filter) df$produit[i] else NULL)
    match(df$clause_id[i], ix$clause_ids[r$order])
  }, numeric(1))
  list(`recall@1` = mean(ranks <= 1), `recall@3` = mean(ranks <= 3), `recall@5` = mean(ranks <= 5), mrr = mean(1 / ranks))
}

# Metrics of the full PIPELINE (retrieval + simulated generator), compared with the ground truth.
#   df  claims with their labels; p  output of run_pipeline() for these same claims
# Returns:
#   garantie_acc, decision_acc, citation_acc   share of correct answers (citation = exact clause, not only the right type)
#   decision_macro_f1                          macro F1 on the decision (couvert / exclu / a_verifier)
#   citation_in_top3                           the right clause is among the 3 retrieved: ceiling of a perfect reader
#   amount_acc                                 amount correctly extracted, over the claims that contain one
#                                              (an amount that is not extracted counts as an error)
#   priorite_acc                               accuracy of the priority
#   flag_recall, flag_precision                "to verify" flag: share of true flags found / share of flags raised that are right
# WARNING: priorite_acc and the "to verify" flag are almost perfect by construction (the simulated generator
# applies the rules that created the labels); they do not measure a real LLM.
pipeline_metrics <- function(df, p) {
  am <- !is.na(df$montant_eur)
  tp <- sum(p$pred_flag == 1 & df$flag_verif == 1)
  list(garantie_acc = mean(p$pred_garantie == df$garantie), decision_acc = mean(p$pred_decision == df$decision),
       decision_macro_f1 = macro_f1(df$decision, p$pred_decision), citation_acc = mean(p$pred_clause == df$clause_id),
       citation_in_top3 = mean(mapply(function(g, t) g %in% strsplit(t, ";")[[1]], df$clause_id, p$top3)),
       amount_acc = mean(!is.na(p$pred_montant[am]) & p$pred_montant[am] == df$montant_eur[am]), priorite_acc = mean(p$pred_priorite == df$priorite),
       flag_recall = tp / max(1, sum(df$flag_verif == 1)), flag_precision = tp / max(1, sum(p$pred_flag == 1)))
}

# ----------------------------------------------------------------------------- 1. retrieval and pipeline, by method
# `out` gathers everything that will be written to metrics.json; `preds` keeps the predictions of each method.
out <- list(n_test = nrow(test), n_dev = nrow(dev), retrieval = list(), pipeline = list())
preds <- list()
for (m in c("bm25", "tfidf", "rrf")) {   # here `m` is the name of the method (further down, `m` denotes a mask)
  out$retrieval[[m]] <- retrieval_metrics(test, m)
  preds[[m]] <- run_pipeline(ix, test, m)
  out$pipeline[[m]] <- pipeline_metrics(test, preds[[m]])
}

# ----------------------------------------------------------------------------- 2. ablation (RRF fusion)
# Four configurations; each vector is c(use_filter, use_clean):
#   naif                         neither product filter nor query cleaning (the "basic" RAG)
#   filtre_produit               filter only
#   nettoyage_requete            cleaning only
#   filtre_produit+nettoyage     both: this is the final pipeline
# For each one: retrieval metrics + coverage, decision, macro F1 and citation. This is figure 1 and the
# "what improved the retrieval" table of the notebook.
cfg <- list(naif = c(FALSE, FALSE), filtre_produit = c(TRUE, FALSE), nettoyage_requete = c(FALSE, TRUE), `filtre_produit+nettoyage` = c(TRUE, TRUE))
out$ablation_rrf <- lapply(cfg, function(x) {
  pm <- pipeline_metrics(test, run_pipeline(ix, test, "rrf", use_filter = x[1], use_clean = x[2]))
  c(retrieval_metrics(test, "rrf", x[1], x[2]), pm[c("garantie_acc", "decision_acc", "decision_macro_f1", "citation_acc")])
})
# Predictions of the final pipeline (RRF, filter and cleaning on): one row per test claim.
write.csv(preds$rrf, file.path(ROOT, "results", "predictions.csv"), row.names = FALSE, na = "")

# ----------------------------------------------------------------------------- 3. supervised baseline (no RAG)
# Same task, without the clauses: we learn to predict coverage, decision and clause directly from the text
# of the claim, with TF-IDF + regularised (ridge) multinomial regression. Everything is fitted on dev;
# test is only used to predict. This is what we would do "the old way", with labels.
dev_tok <- lapply(dev$texte, tokenize)             # same normalisation rules as the RAG
dfreq <- table(unlist(lapply(dev_tok, unique)))    # in how many dev claims each word appears
vocab <- names(dfreq)[dfreq >= 2]                  # we keep the words present in at least 2 claims
idf <- log((1 + nrow(dev)) / (1 + as.numeric(dfreq[vocab]))) + 1   # IDF computed on dev only
# TF-IDF matrix (one row per claim, one column per word of the vocabulary), rows normalised to 1.
#   toks: list of stem vectors (output of tokenize)
# A word outside the vocabulary is ignored; weight = (1 + log tf) x idf.
tfidf_mat <- function(toks) {
  M <- matrix(0, length(toks), length(vocab), dimnames = list(NULL, vocab))
  for (i in seq_along(toks)) { tt <- table(toks[[i]]); tt <- tt[names(tt) %in% vocab]; M[i, names(tt)] <- 1 + log(as.numeric(tt)) }
  M <- sweep(M, 2, idf, "*"); M / pmax(sqrt(rowSums(M^2)), 1e-12)
}
Xd <- tfidf_mat(dev_tok); Xt <- tfidf_mat(lapply(test$texte, tokenize))   # dev (training) and test matrices
# Fits a multinomial model on dev for the variable `y` (dev values) and predicts on test.
# decay = 0.01 is the ridge regularisation; maxit and MaxNWts let the model converge despite the large
# number of variables and classes (34 clauses).
fit_predict <- function(y) {
  y <- factor(y)
  fit <- multinom(y ~ ., data = data.frame(y = y, Xd), decay = 0.01, maxit = 150, MaxNWts = 5e5, trace = FALSE)
  as.character(predict(fit, data.frame(Xt)))
}
set.seed(1)   # the initialisation of multinom is random: we fix the seed for reproducible results
# Three independent models: one per variable to predict.
base <- lapply(c(garantie = "garantie", decision = "decision", clause_id = "clause_id"), function(v) fit_predict(dev[[v]]))
out$baseline_ml <- list(garantie_acc = mean(base$garantie == test$garantie), decision_acc = mean(base$decision == test$decision),
                        decision_macro_f1 = macro_f1(test$decision, base$decision), clause_acc = mean(base$clause_id == test$clause_id),
                        n_train = nrow(dev))

# ----------------------------------------------------------------------------- 4. selective prediction
# Idea: the pipeline attaches a confidence score to each claim (see run_pipeline). We only process
# automatically the claims whose confidence exceeds a threshold tau; the others go to human review.
# The higher tau is, the less we automate, but the more reliable the automated claims are.
# The threshold is CHOSEN ON DEV (accuracy target TARGET) then APPLIED TO TEST.
TARGET <- 0.90
pd_dev <- run_pipeline(ix, dev, "rrf"); pd_test <- preds$rrf   # predictions on dev, and on test (already computed)
# Automation / accuracy curve: for each possible threshold tau (the observed confidences, rounded to 4
# decimals, plus 0), share of automated claims (confidence >= tau) and accuracy of the decision on those
# claims. A threshold that automates nothing is discarded (NULL).
curve <- function(df, p) {
  ok <- p$pred_decision == df$decision; conf <- p$confidence
  do.call(rbind, lapply(sort(unique(round(c(0, conf), 4))), function(tau) { m <- conf >= tau
    if (!any(m)) NULL else data.frame(tau = tau, automation_rate = mean(m), accuracy_auto = mean(ok[m])) }))
}
cd <- curve(dev, pd_dev); ct <- curve(test, pd_test)   # curve on dev (to choose) and on test (to evaluate)
# Candidate thresholds: accuracy on dev >= TARGET and at least 5% of claims automated. Among them, we
# take the one that automates the most.
cand <- cd[cd$accuracy_auto >= TARGET & cd$automation_rate >= 0.05, ]
if (nrow(cand)) {
  tau <- cand$tau[which.max(cand$automation_rate)]
  m <- pd_test$confidence >= tau; ok <- pd_test$pred_decision == test$decision   # m: automated claims on test
  out$selective <- list(target_accuracy = TARGET, tau = tau, dev_automation_rate = cd$automation_rate[cd$tau == tau],
                        test_automation_rate = mean(m), test_accuracy_auto = mean(ok[m]), test_accuracy_all = mean(ok),
                        test_n_auto = sum(m), test_errors_in_auto = sum(!ok[m]))
} else out$selective <- list(note = "aucun seuil n'atteint la cible d'exactitude sur dev")
# If the threshold "transfers" badly, test_accuracy_auto will be below TARGET: this is a result to report as is.
write.csv(ct, file.path(ROOT, "results", "selective_curve.csv"), row.names = FALSE)

# ----------------------------------------------------------------------------- 5. error analysis
# Confusion matrix of the decision on test: rows = expected value (gold), columns = predicted.
write.csv(as.data.frame.matrix(table(gold = test$decision, pred = pd_test$pred_decision)), file.path(ROOT, "results", "confusion_decision.csv"))
# Most confused clauses: we keep only the errors on the cited clause, count each pair
# (expected clause, predicted clause) and write the 12 most frequent.
err <- data.frame(gold = test$clause_id, pred = pd_test$pred_clause)[pd_test$pred_clause != test$clause_id, ]
tc <- as.data.frame(table(err$gold, err$pred), stringsAsFactors = FALSE); tc <- tc[tc$Freq > 0, ]
write.csv(head(tc[order(-tc$Freq), ], 12), file.path(ROOT, "results", "top_confusions.csv"), row.names = FALSE)

# ----------------------------------------------------------------------------- 6. detailed classification metrics
# For the decision (3 classes) and the "to verify" flag (2 classes), we compute the classic metrics
# from the confusion matrix, for the final RAG and for the supervised baseline.
# The test set is the one of the final pipeline (RRF fusion, product filter and cleaning on).
cm_rag  <- multiclass_metrics(test$decision, pd_test$pred_decision)
cm_base <- multiclass_metrics(test$decision, base$decision)
flag_rag <- binary_metrics(test$flag_verif, pd_test$pred_flag, positive = 1)
out$classification <- list(decision_rag = cm_rag$overall, decision_baseline = cm_base$overall, flag_verif_rag = flag_rag)
# Per-class detail (one-vs-rest) for the decision, RAG and baseline in the same file.
write.csv(rbind(cbind(model = "rag", cm_rag$per_class), cbind(model = "baseline", cm_base$per_class)),
          file.path(ROOT, "results", "classification_per_class.csv"), row.names = FALSE)

# ----------------------------------------------------------------------------- outputs
# All the metrics in a single file, read back by make_figures.R, roi.R and the notebook (digits = NA: full precision).
write_json(out, file.path(ROOT, "results", "metrics.json"), auto_unbox = TRUE, pretty = TRUE, digits = NA)
# Summary on screen: retrieval, baseline and selective prediction, then the two key figures of the RAG.
cat(toJSON(out[c("retrieval", "baseline_ml", "selective")], auto_unbox = TRUE, pretty = TRUE, digits = 4), "\n")
cat("décision RAG:", round(out$pipeline$rrf$decision_acc, 3), "| citation_in_top3:", round(out$pipeline$rrf$citation_in_top3, 3), "\n")
