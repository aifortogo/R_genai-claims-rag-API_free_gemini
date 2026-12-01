# =====================================================================================================
# rag.R: RAG pipeline for insurance claims triage(+ jsonlite to read the lexicon)
# =====================================================================================================
#
# PRINCIPLE
#   An insurance claim arrives as free text. The pipeline:
#     1. CLEANS the query (removes amounts, supporting documents and delays: they are extracted separately);
#     2. FILTERS the clauses on the contract's product (HAB = home or AUTO = motor);
#     3. RETRIEVES the closest clauses: two lexical scores (BM25 and TF-IDF) fused by RRF;
#     4. GENERATES a structured answer from the retrieved clauses (here: a SIMULATED generator);
#     5. COMPUTES a confidence score, used to decide: automatic processing or human review.
#
#   The index (BM25, TF-IDF) is hand-written with R matrices, without a search library: the aim is to
#   show the mechanics of retrieval, not to beat an industrial search engine.
#
#   Note: the data and the lexicon are in FRENCH (claims, clauses, stop words, suffixes, regular
#   expressions). Only the documentation is in English. Column names and values such as `texte`,
#   `produit`, `couvert`, `exclu`, `a_verifier` are part of the data and are kept as they are.
#
# THIS FILE ONLY DEFINES FUNCTIONS AND CONSTANTS. It reads no data and writes nothing: it is loaded by
# run_eval.R (evaluation), by the notebook and by llm_ellmer.R (real LLM).
#
# FUNCTIONS, IN ORDER OF USE
#   Text         tokenize(), stem()                      normalises a text into a list of word stems
#   Chunking     load_chunks()                           general conditions (.md) -> list of passages
#   Fields       extract_fields(), clean_query()         amount, delay, severity, supporting documents; cleaning
#   Index        build_index()                           frequency matrices, IDF, TF-IDF vectors
#   Retrieval    bm25_scores(), tfidf_scores(),          scores per clause, ranking, RRF fusion
#                ranks_desc(), search()
#   Generation   simulated_llm()                         structured answer (simulated, not a real LLM)
#   Pipeline     run_pipeline()                          chains everything for a table of claims
#
# MINIMAL EXAMPLE (working directory = project root)
#   source("R/rag.R")
#   ix  <- build_index(load_chunks("data/conditions_generales.md"))
#   res <- search(ix, "Ma voiture a pris feu sur le parking", "rrf", product = "AUTO")
#   ix$clause_ids[res$order[1:3]]      # the 3 best-ranked clauses
# =====================================================================================================

suppressPackageStartupMessages(library(jsonlite))
invisible(Sys.setlocale("LC_ALL", "C.UTF-8"))   # accents and "€" read correctly (UTF-8)

# Project root: works with Rscript AND with source() from RStudio (working directory = root or R/).
# With Rscript the script path is known; with source() it is not, so we test the working directory
# then its parent. The root is recognised by the presence of shared/lexicon.json.
find_root <- function() {
  f <- sub("^--file=", "", grep("^--file=.+", commandArgs(FALSE), value = TRUE))
  cands <- c(if (length(f)) file.path(dirname(f[1]), ".."), getwd(), file.path(getwd(), ".."))
  for (d in cands) if (file.exists(file.path(d, "shared", "lexicon.json"))) return(normalizePath(d, winslash = "/"))
  stop("Project root not found (shared/lexicon.json is missing). Use setwd() on the project folder, or run the script with Rscript.")
}
ROOT <- find_root()
# =====================================================================================================
# ----- 1.  Normalisation lexicon, read from shared/lexicon.json:
#           a deliberately simple home-made stemmer
# Normalisation lexicon, read from shared/lexicon.json:
#   accents_from / accents_to   transliteration table (é -> e, ç -> c...)
#   stopwords                   stop words, ignored (le, la, de, et...)
#   suffixes + min_stem         suffixes to cut (-ement, -ation, -s...), with the minimum stem length to keep
#   irregular                   a few irregular plurals (eaux -> eau)
# ------------------------------------------------------------------------------------

######reads shared/lexicon.json, which holds the French rules: accent table, stop words, suffixes and irregular plurals.
LEX <- fromJSON(file.path(ROOT, "shared", "lexicon.json"))

######is the list of all  words to ignore, such as le, la, les, un, une, des, de, du. They appear everywhere, so they say nothing about which clause applies.
STOP <- LEX$stopwords

######sort the suffixes from longest to shortest and keep MINS,
######the minimum stem length for each suffix, in the same order. 
######stem() takes the first suffix that matches, so a long suffix like -issements must be tried before a short one like -s. Otherwise “règlements” would lose only its “s” instead of “-ements”. 
######MINS stops stemming from cutting a word too short.
# Suffixes are tried from the longest to the shortest: "ements" must be tested before "s".
.o <- order(-nchar(LEX$suffixes))
SUF <- LEX$suffixes[.o]; MINS <- LEX$min_stem[.o]
######covers the plurals that the suffix rules can’t handle: eaux becomes eau, travaux becomes travail, chevaux becomes cheval.
IRREG <- LEX$irregular


# =====================================================================================================
# ----- 2.  Home-made stemming:
# ----------------------------------------------------------------------------- text
# Home-made stemming, very simple: reduces a word to an approximate stem so that "inondation",
# "inondé" and "inondations" (flood, flooded, floods) end up together. It is not a real linguistic stemmer.
#   w: a word already in lower case, without accents
# Returns the stem. Rules, in order: known irregular plural; numbers and words of 3 letters or fewer
# unchanged; otherwise we cut the first suffix of the list that leaves at least `min_stem` letters.
stem <- function(w) {
  if (!is.null(IRREG[[w]])) return(IRREG[[w]])
  if (grepl("^[0-9]+$", w) || nchar(w) <= 3) return(w)
  for (i in seq_along(SUF)) {
    if (endsWith(w, SUF[i]) && nchar(w) - nchar(SUF[i]) >= MINS[i]) return(substr(w, 1, nchar(w) - nchar(SUF[i])))
  }
  w
}

# ----- 3.  Turns a text into a vector of stems:
# Turns a text into a vector of stems: removes accents, lower-cases, splits into words (letters and
# digits), drops one-letter words and stop words, then stems each word.
# Example: "Les dégâts des eaux" (water damage) -> c("degat", "eau"). Returns character(0) if nothing remains.
# The same function is used to index the clauses AND to process the queries: this is essential so that
# the words match.
tokenize <- function(text) {
  t <- tolower(chartr(LEX$accents_from, LEX$accents_to, text))
  toks <- regmatches(t, gregexpr("[a-z0-9]+", t))[[1]]
  toks <- toks[nchar(toks) >= 2 & !(toks %in% STOP)]
  if (!length(toks)) return(character(0))
  vapply(toks, stem, character(1), USE.NAMES = FALSE)
}

# =====================================================================================================
# ----- 4.  Splits the general-conditions document into passages ("chunks"), the basic building block of RAG:

# ----------------------------------------------------------------------------- chunking
# Splits the general-conditions document into passages ("chunks"), the basic building block of RAG.
#   path       path to data/conditions_generales.md
#   max_words  maximum size of a passage, in words
#   stride     step of the sliding window: an article longer than max_words is cut into overlapping
#              windows (here 120 words, advancing by 90 words)
# The file is read line by line like a small state machine:
#   "### Article <id> — <title>"                   start of a clause
#   "[produit: X | garantie: Y | type: Z]"          metadata of the current clause
#   "## ..."                                         section heading: closes the current clause
#   any other non-empty line                         text of the current clause
# Returns a list of passages; each passage is a list: clause_id, chunk_id, titre, produit, garantie,
# type, texte. Here all clauses are short, so 1 passage = 1 clause (34 passages).
load_chunks <- function(path, max_words = 120, stride = 90) {
  lines <- readLines(path, encoding = "UTF-8", warn = FALSE)
  chunks <- list(); cur <- NULL
  # Finishes the current clause: cuts it into windows of max_words words and adds them to `chunks`
  # (hence the "<<-", which modifies `chunks` in the parent function).
  flush <- function() {
    if (is.null(cur)) return(invisible(NULL))
    words <- strsplit(trimws(paste(cur$body, collapse = " ")), "\\s+")[[1]]
    n <- 0
    for (start in seq(1, max(length(words), 1), by = stride)) {
      win <- words[start:min(start + max_words - 1, length(words))]
      chunks[[length(chunks) + 1]] <<- list(clause_id = cur$id, chunk_id = paste0(cur$id, "#", n), titre = cur$titre,
                                            produit = cur$produit, garantie = cur$garantie, type = cur$type,
                                            texte = paste(win, collapse = " "))
      n <- n + 1
      if (start + max_words - 1 >= length(words)) break
    }
  }
  for (ln in lines) {
    if (startsWith(ln, "### Article ")) {
      flush()
      head <- strsplit(sub("^### Article ", "", ln), " — ", fixed = TRUE)[[1]]
      cur <- list(id = trimws(head[1]), titre = trimws(head[2]), body = character(0), produit = "", garantie = "", type = "")
    } else if (!is.null(cur) && startsWith(ln, "[produit:")) {
      m <- regmatches(ln, regexec("^\\[produit: (\\w+) \\| garantie: (\\w+) \\| type: (\\w+)\\]", ln))[[1]]
      cur$produit <- m[2]; cur$garantie <- m[3]; cur$type <- m[4]
    } else if (!is.null(cur) && startsWith(ln, "## ")) {
      flush(); cur <- NULL
    } else if (!is.null(cur) && nzchar(trimws(ln))) {
      cur$body <- c(cur$body, trimws(ln))
    }
  }
  flush()
  chunks
}


# =====================================================================================================
# ----- 5.  field regular expressions:

# ----------------------------------------------------------------------------- field regular expressions
# Regular expressions (PCRE syntax, hence perl = TRUE below) that spot the structured information of a
# claim. The "(?i)" makes the search case-insensitive. They match French wording, like the data.
#   AMT_RE     an amount followed by "€", "eur" or "euros": 2350 €, 2.350 euros, 2 350 EUR.
#              The thousands separator can be a space, a dot or a non-breaking space ( ).
#              Group 2 of the match holds the number.
#   DELAY_RE   a reporting delay: "12 jours après" (12 days after) or "il y a 12 jours" (12 days ago).
#              Groups 2 or 3 = the number.
#   SEV_RE     a severity word: blessé (injured), hôpital (hospital), inhabitable (uninhabitable), ambulance
#   JUSTIF_RE  supporting documents: facture(s) (invoices), photos, justificatif(s) (proof documents)
# Known limit: a typo on "euros" makes the amount extraction fail.
AMT_RE <- "(?i)(\\d{1,3}(?:[ . ]\\d{3})+|\\d+)(?:,\\d{1,2})?\\s*(?:€|eur\\b|euros?\\b)"
DELAY_RE <- "(?i)(\\d+)\\s+jours?\\s+apr[eèé]s|il\\s+y\\s+a\\s+(\\d+)\\s+jours?"
SEV_RE <- "(?i)bless[eé]|h[oô]pital|inhabitable|ambulance"
JUSTIF_RE <- "(?i)factures?|photos|justificatifs?"
has <- function(pat, x) grepl(pat, x, perl = TRUE)   # TRUE if the pattern `pat` appears in `x`



# =====================================================================================================
# ----- 6.  Extracts the structured fields from a claim, with regular expressions (no LLM):
#   text: the text of the claim
# Returns a list: montant (amount in euros, NA if absent), delai (days, NA if absent),
# gravite (TRUE if injury / hospital / uninhabitable...), justificatifs (TRUE if invoices, photos...).
extract_fields <- function(text) {
  m <- regmatches(text, regexec(AMT_RE, text, perl = TRUE))[[1]]
  amount <- if (length(m)) as.numeric(gsub("[ . ]", "", m[2])) else NA_real_
  d <- regmatches(text, regexec(DELAY_RE, text, perl = TRUE))[[1]]
  delay <- if (length(d)) as.numeric(if (nzchar(d[2])) d[2] else d[3]) else NA_real_
  list(montant = amount, delai = delay, gravite = has(SEV_RE, text), justificatifs = has(JUSTIF_RE, text))
}


# =====================================================================================================
# ----- 7.  Query cleaning:
# Query cleaning before the search: we split the text into sentences and remove those that contain an
# amount, supporting documents or a delay. This information is extracted separately (extract_fields),
# and leaving it in the query pollutes it: "J'ai les factures et des photos" (I have the invoices and
# photos) wrongly brings up a theft clause. If all the sentences are removed, we keep the original text.
# With a real LLM, this step would be a real query rewrite.
clean_query <- function(text) {
  sents <- strsplit(text, "(?<=[.!?])\\s+", perl = TRUE)[[1]]
  keep <- sents[!(has(AMT_RE, sents) | has(JUSTIF_RE, sents) | has(DELAY_RE, sents))]
  if (length(keep)) paste(keep, collapse = " ") else text
}


# =====================================================================================================
# ----- 8.  index & retrieval:
# Builds the search index from the passages.
#   chunks  output of load_chunks()
#   k1, b   BM25 parameters: k1 sets the saturation of a word's frequency (the larger it is, the more a
#           repeated word counts), b sets the normalisation by passage length (0 = none, 1 = full)
# Returns a list with in particular:
#   clause_ids, cl   clause identifiers and their metadata (product, coverage, type, title)
#   chunk_clause     the clause of each passage
#   vocab            vocabulary: all the distinct stems, sorted
#   tf               passages x words matrix: how many times each word appears in each passage
#   dl, avgdl        length of each passage (in words) and average length
#   bm25_idf         BM25 IDF of each word; measures how rare the word is (a rare word discriminates more)
#   tfidf_idf, W     TF-IDF IDF and TF-IDF vectors of the passages, normalised to length 1
build_index <- function(chunks, k1 = 1.5, b = 0.75) {
  cid <- vapply(chunks, `[[`, "", "clause_id")
  clause_ids <- unique(cid)
  first <- match(clause_ids, cid)
  cl <- data.frame(clause_id = clause_ids,
                   titre = vapply(chunks[first], `[[`, "", "titre"), produit = vapply(chunks[first], `[[`, "", "produit"),
                   garantie = vapply(chunks[first], `[[`, "", "garantie"), type = vapply(chunks[first], `[[`, "", "type"),
                   stringsAsFactors = FALSE)
  # Each passage is indexed on its title + its text.
  docs <- lapply(chunks, function(c) tokenize(paste(c$titre, c$texte)))
  vocab <- sort(unique(unlist(docs)))
  N <- length(docs); V <- length(vocab)              # N passages, V distinct words
  tf <- matrix(0, N, V)
  for (i in seq_len(N)) { tt <- table(docs[[i]]); tf[i, match(names(tt), vocab)] <- as.numeric(tt) }
  df <- colSums(tf > 0)                              # df: in how many passages each word appears
  dl <- rowSums(tf)
  # TF-IDF: weight = (1 + log tf) x idf, with idf = log((1+N)/(1+df)) + 1; each vector is normalised
  # to a norm of 1 so that the comparison (dot product) is a cosine.
  tfidf_idf <- log((1 + N) / (1 + df)) + 1
  W <- ifelse(tf > 0, 1 + log(pmax(tf, 1)), 0)
  W <- sweep(W, 2, tfidf_idf, "*")
  W <- W / sqrt(rowSums(W^2))
  # BM25: idf = log(1 + (N - df + 0.5) / (df + 0.5)), computed here; the rest of the score is computed at query time.
  list(chunks = chunks, chunk_clause = cid, clause_ids = clause_ids, cl = cl, vocab = vocab, tf = tf, N = N, k1 = k1, b = b,
       dl = dl, avgdl = mean(dl), bm25_idf = log(1 + (N - df + 0.5) / (df + 0.5)), tfidf_idf = tfidf_idf, W = W)
}

# Goes from a score PER PASSAGE to a score PER CLAUSE: we keep the best passage of each clause.
# (With single-passage clauses, it is a simple copy.)
to_clause <- function(ix, s) vapply(ix$clause_ids, function(cid) max(s[ix$chunk_clause == cid]), numeric(1), USE.NAMES = FALSE)


# =====================================================================================================
# ----- 9.  BM25 score:

# BM25 score of each clause for an already tokenised query `q`.
# For each word of the query (counted once) present in the vocabulary:
#   score += idf(word) x tf x (k1 + 1) / (tf + k1 x (1 - b + b x length / average_length))
# A word absent from the vocabulary is ignored. A query with no known word gets a score of 0 everywhere.
bm25_scores <- function(ix, q) {
  qt <- unique(q[q %in% ix$vocab])
  if (!length(qt)) return(rep(0, length(ix$clause_ids)))
  cols <- match(qt, ix$vocab)
  tfq <- ix$tf[, cols, drop = FALSE]
  denom <- tfq + ix$k1 * (1 - ix$b + ix$b * ix$dl / ix$avgdl)
  s <- as.numeric((tfq * (ix$k1 + 1) / denom) %*% ix$bm25_idf[cols])
  to_clause(ix, s)
}



# =====================================================================================================
# ----- 10.  TF-IDF score(cosine similarity):

# TF-IDF score (cosine similarity) of each clause for a tokenised query `q`.
# The query becomes a weighted vector like the passages ((1 + log tf) x idf), normalised, then we take
# the dot product with the passage vectors. Here the repetitions of a word in the query count.
tfidf_scores <- function(ix, q) {
  q <- q[q %in% ix$vocab]
  if (!length(q)) return(rep(0, length(ix$clause_ids)))
  cnt <- table(q)
  cols <- match(names(cnt), ix$vocab)
  qv <- rep(0, length(ix$vocab))
  qv[cols] <- (1 + log(as.numeric(cnt))) * ix$tfidf_idf[cols]
  qv <- qv / sqrt(sum(qv^2))
  to_clause(ix, as.numeric(ix$W %*% qv))
}



# =====================================================================================================
# ----- 11.  Rank of each element:


# Rank of each element when sorting by decreasing score (1 = best). Ties are broken by the original
# position, which makes the result stable and reproducible.
ranks_desc <- function(s) { o <- order(-s, seq_along(s)); r <- integer(length(s)); r[o] <- seq_along(s); r }


# =====================================================================================================
# ----- 12. Search: ranks the clauses for a query.:



# Search: ranks the clauses for a query.
#   ix       the index (build_index)
#   query    the query text (already cleaned if desired: see clean_query)
#   method   "bm25", "tfidf", or "rrf" (fusion of both, the default)
#   rrf_k    constant of the RRF fusion (60 is the usual value in the literature)
#   product  "HAB" or "AUTO" to search only the clauses of that product; NULL = all
# RRF fusion (Reciprocal Rank Fusion): score = 1/(k + BM25 rank) + 1/(k + TF-IDF rank). It combines the
# two rankings without having to compare scores of different scales.
# Returns a list: order (clause indices, from best to worst), score (score of the chosen method;
# -Inf for the filtered-out clauses) and bm25 (raw BM25 scores, reused for the confidence).
search <- function(ix, query, method = "rrf", rrf_k = 60, product = NULL) {
  q <- tokenize(query)
  b <- bm25_scores(ix, q); t <- tfidf_scores(ix, q)
  n <- length(ix$clause_ids)
  allowed <- if (is.null(product)) seq_len(n) else which(ix$cl$produit == product)
  bs <- b[allowed]; ts <- t[allowed]
  ss <- if (method == "bm25") bs else if (method == "tfidf") ts else 1 / (rrf_k + ranks_desc(bs)) + 1 / (rrf_k + ranks_desc(ts))
  s <- rep(-Inf, n); s[allowed] <- ss
  list(order = order(-s, seq_len(n)), score = s, bm25 = b)
}



# =====================================================================================================
# ----- 13. Expected decision from the type of the retained clause:


# ----------------------------------------------------------------------------- generation (local simulated LLM)
# Expected decision from the type of the retained clause (same table as in gen_data.R).
# couverture / franchise / plafond = coverage / deductible / ceiling -> "couvert" (covered);
# exclusion -> "exclu" (excluded); conditionnelle / procedure = conditional / procedural -> "a_verifier" (to verify).
DECISION <- c(couverture = "couvert", 
              franchise = "couvert", 
              plafond = "couvert",
              exclusion = "exclu", 
              conditionnelle = "a_verifier", 
              procedure = "a_verifier")



# =====================================================================================================
# ----- 14. Deterministic generator:


# Deterministic generator: reads the top-1 passage and applies the type of the clause. It is NOT a real LLM.
# For a real LLM (not tested here, no API key): replace it with a call through the 'ellmer' package with structured output.
#   hits    data.frame of the retrieved clauses, the best one in the first row (columns of ix$cl)
#   fields  output of extract_fields()
# Returns the structured answer: garantie, decision, clause_citee, priorite, montant_eur, delai_jours,
# flag_verif (1 = to be reviewed by a human).
# WARNING, CIRCULARITY: the decision, the priority and the flag reuse the rules that were used to create
# the labels in gen_data.R. The accuracy of the priority and of the flag is therefore almost perfect by
# construction; it says nothing about the quality of a real LLM. Only the retrieval is really measured.
simulated_llm <- function(hits, fields) {
  top <- hits[1, ]
  decision <- unname(DECISION[top$type])
  g <- top$garantie
  m <- fields$montant
  prio <- if (fields$gravite || (!is.na(m) && m >= 8000) || g == "incendie") "haute" else if (is.na(m) || m >= 1500) "moyenne" else "basse"
  flag <- as.integer(decision == "a_verifier" || (!is.na(fields$delai) && fields$delai > 8) ||
                       (!is.na(m) && m >= 8000 && !fields$justificatifs))
  list(garantie = g, decision = decision, clause_citee = top$clause_id, priorite = prio, montant_eur = m,
       delai_jours = fields$delai, flag_verif = flag)
}



# =====================================================================================================
# ----- 14. Runs the full pipeline on a table of claims:




# Runs the full pipeline on a table of claims.
#   ix          the index
#   claims      data.frame with at least the columns claim_id, texte and produit (like data/claims.csv)
#   method      "bm25", "tfidf" or "rrf"
#   k           number of clauses retrieved and passed to the generator (top-k)
#   use_filter  TRUE: we search only the clauses of the claim's product
#   use_clean   TRUE: we clean the query before the search
# The two options are used for the ablation (see run_eval.R): setting them to FALSE gives back the "naive" RAG.
# Returns a data.frame, one row per claim: claim_id, pred_garantie, pred_decision, pred_clause,
# pred_priorite, pred_montant, pred_delai, pred_flag, confidence and top3 (the 3 best clauses, separated by ";").
#
# CONFIDENCE: confidence = (b1 - b2) / b1, bounded between 0 and 1, where b1 and b2 are the BM25 scores of
# the first two clauses of the ranking. The larger the gap, the more "sure" the retrieval is. It is a
# heuristic score, not a probability. Nuance: the ranking is the one of the chosen method (RRF by default),
# whereas the scores compared are the BM25 ones; b1 - b2 can therefore be negative, in which case the
# confidence is 0.
run_pipeline <- function(ix, claims, method = "rrf", k = 3, use_filter = TRUE, use_clean = TRUE) {
  rows <- vector("list", nrow(claims))
  for (i in seq_len(nrow(claims))) {
    text <- claims$texte[i]
    r <- search(ix, if (use_clean) clean_query(text) else text, method, product = if (use_filter) claims$produit[i] else NULL)
    top <- r$order[seq_len(k)]
    out <- simulated_llm(ix$cl[top, ], extract_fields(text))
    b1 <- r$bm25[top[1]]; b2 <- r$bm25[top[2]]
    conf <- if (b1 > 0) max(0, min(1, (b1 - b2) / b1)) else 0
    rows[[i]] <- data.frame(claim_id = claims$claim_id[i], pred_garantie = out$garantie, pred_decision = out$decision,
                            pred_clause = out$clause_citee, pred_priorite = out$priorite, pred_montant = out$montant_eur,
                            pred_delai = out$delai_jours, pred_flag = out$flag_verif, confidence = round(conf, 6),
                            top3 = paste(ix$clause_ids[top], collapse = ";"), stringsAsFactors = FALSE)
  }
  do.call(rbind, rows)
}
