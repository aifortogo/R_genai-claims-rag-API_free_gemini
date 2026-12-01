# What each section of rag.R does: 4 readable pictures (one per lane), drawn in R (grid only).
# Usage: source("R/make_rag_parts.R"); draw_rag_part(1, "docs/rag_part1.png")  # parts 1..4
#        notebook chunk (fig.width = 12, fig.height = rag_part_height(k)): draw_rag_part(k)
library(grid)

rag_part_height <- function(part) c(6.6, 6.0, 8.3, 7.9)[part]

draw_rag_part <- function(part, file = NULL, dpi = 150) {
  invisible(Sys.setlocale("LC_ALL", "C.UTF-8"))
  width <- 12; height <- rag_part_height(part)
  BG <- "#fcfcfb"; INK <- "#0b0b0b"; INK2 <- "#52514e"; LINE <- "#d9d8d3"; SURF <- "#f0efec"
  COL <- c(A = "#2a78d6", B = "#eb6834", C = "#1baf7a", D = "#10233b")
  if (!is.null(file)) png(file, width = width * dpi, height = height * dpi, res = dpi, bg = BG, type = "cairo")
  grid.newpage()
  pushViewport(viewport(xscale = c(0, width), yscale = c(0, height)))
  grid.rect(gp = gpar(fill = BG, col = NA))

  txt <- function(x, y, s, size = 11, col = INK, face = "plain", family = "sans", just = c("left", "center"), lh = 1.15)
    grid.text(s, unit(x, "native"), unit(y, "native"), just = just,
              gp = gpar(fontsize = size, col = col, fontface = face, fontfamily = family, lineheight = lh))
  rbox <- function(x, y, w, h, fill = "#ffffff", line = LINE)
    grid.roundrect(unit(x, "native"), unit(y, "native"), unit(w, "native"), unit(h, "native"), just = c("left", "bottom"),
                   r = unit(0.1, "native"), gp = gpar(fill = fill, col = line, lwd = 1.4))
  arr <- function(x, y, col = INK2)
    grid.lines(unit(x, "native"), unit(y, "native"), gp = gpar(col = col, fill = col, lwd = 2),
               arrow = arrow(length = unit(0.13, "inches"), type = "closed"))
  wrap <- function(s, n) paste(strwrap(s, n), collapse = "\n")
  lines_at <- function(x, ytop, v, size = 11, gap = 0.34, col = INK2)
    for (i in seq_along(v)) txt(x, ytop - (i - 1) * gap, v[i], size = size, col = col)

  W <- 3.6; STEP <- 3.9; X0 <- 0.3
  cx <- function(col) X0 + col * STEP
  node <- function(col, ybot, num, name, desc, color, h = 2.1, wr = 31) {
    x <- cx(col)
    rbox(x, ybot, W, h)
    grid.rect(unit(x, "native"), unit(ybot + h, "native"), unit(0.1, "native"), unit(h, "native"), just = c("left", "top"), gp = gpar(fill = color, col = NA))
    grid.circle(unit(x + 0.5, "native"), unit(ybot + h - 0.45, "native"), r = unit(0.25, "native"), gp = gpar(fill = color, col = NA))
    txt(x + 0.5, ybot + h - 0.45, as.character(num), size = 13, col = "white", face = "bold", just = c("center", "center"))
    txt(x + 0.9, ybot + h - 0.45, name, size = 13, face = "bold", family = "mono", lh = 1)
    txt(x + 0.25, ybot + (h - 0.8) / 2, wrap(desc, wr), size = 11, col = INK2, just = c("left", "center"))
  }
  note <- function(x, ybot, w, h, title, v) {
    rbox(x, ybot, w, h, SURF, LINE)
    txt(x + 0.25, ybot + h - 0.42, title, size = 12.5, face = "bold")
    lines_at(x + 0.25, ybot + h - 0.95, v)
  }
  harr <- function(c0, c1, y) arr(c(cx(c0) + W, cx(c1)), c(y, y))
  head <- function(letter, title, sub) {
    grid.rect(unit(0.3, "native"), unit(height - 0.5, "native"), unit(0.11, "native"), unit(0.5, "native"), just = c("left", "center"), gp = gpar(fill = COL[[letter]], col = NA))
    txt(0.55, height - 0.5, title, size = 19, face = "bold")
    txt(0.3, height - 1.0, sub, size = 11.5, col = INK2)
  }
  top0 <- height - 1.3     # top of the first row

  if (part == 1) {
    head("A", "A  Prepare once (sections 1-4, 8)", "Rules and index built when the script is loaded, reused for every claim.")
    y0 <- top0 - 2.1; y1 <- y0 - 0.7 - 2.1
    node(0, y0, 1, "fromJSON()", "Loads the French rules from shared/lexicon.json: accents table, stop words, suffixes, irregular plurals.", COL[["A"]])
    node(1, y0, 2, "stem()", "Reduces a word to an approximate stem: known irregular plural, else the first suffix that keeps enough letters.", COL[["A"]])
    node(2, y0, 3, "tokenize()", "No accents, lower case, split, drop stop words, stem. Same function for clauses and queries.", COL[["A"]])
    harr(0, 1, y0 + 1.05); harr(1, 2, y0 + 1.05)
    node(0, y1, 4, "load_chunks()", "Reads conditions_generales.md and cuts it into passages: 34 clauses = 34 passages.", COL[["A"]])
    node(1, y1, 8, "build_index()", "Word counts per passage, BM25 and TF-IDF weights. to_clause() keeps the best passage of each clause.", COL[["A"]])
    harr(0, 1, y1 + 1.05)
    arr(c(cx(2) + W / 2, cx(2) + W / 2, cx(0) + W / 2 + 0.6, cx(0) + W / 2 + 0.6), c(y0, y0 - 0.35, y0 - 0.35, y1 + 2.1))
    note(cx(2), y1, W, 2.1, "Result", c("Objects kept in memory:", "LEX, tokenize(), the index.", "No claim is read yet."))
  }
  if (part == 2) {
    head("B", "B  For each claim: read the text (sections 5-7)", "Two paths leave the claim: structured fields, and a cleaned query for the search.")
    y0 <- top0 - 2.1; y1 <- y0 - 0.6 - 1.9
    node(0, y0, 5, "*_RE patterns", "Regular expressions for an amount (AMT), a delay (DELAY), a severity word (SEV) and documents (JUSTIF).", COL[["B"]])
    node(1, y0, 6, "extract_fields()", "Applies the regexes to the original text: amount, delay, severity, supporting documents. No LLM.", COL[["B"]])
    node(2, y0, 7, "clean_query()", "Drops the sentences with an amount, documents or a delay: they would pollute the search.", COL[["B"]])
    harr(0, 1, y0 + 1.05)
    note(cx(0), y1, 2 * STEP + W - STEP, 1.9, "Two paths for each claim",
         c("Original text  -> extract_fields (6): structured fields, used at 14.", "Cleaned text  -> search (9-12): the clauses, used at 14.", "Example: \"... Co\u00fbt approximatif : 2.350 euros.\" gives amount 2350 and is removed from the query."))
  }
  if (part == 3) {
    head("C", "C  Retrieve: find the closest clauses (sections 9-12)", "BM25 and TF-IDF rank the clauses; search() keeps the right product and fuses both ranks.")
    hS <- 1.7; yS <- top0 - 2 * hS - 0.1
    node(0, yS + hS + 0.1, 9, "bm25_scores()", "Rare words weigh more, repeated words saturate, long passages are normalised.", COL[["C"]], h = hS)
    node(0, yS, 10, "tfidf_scores()", "Cosine similarity between the weighted query and each passage vector.", COL[["C"]], h = hS, wr = 33)
    yMid <- yS + hS + 0.05
    node(1, yMid - 1.05, 11, "ranks_desc()", "Rank of each clause by decreasing score; ties broken by position.", COL[["C"]])
    node(2, yMid - 1.05, 12, "search()", "Keeps the clauses of the contract's product, then fuses the two ranks: RRF = 1/(60 + rank BM25) + 1/(60 + rank TF-IDF).", COL[["C"]], wr = 33)
    arr(c(cx(0) + W, cx(1)), rep(yS + hS + 0.1 + hS / 2, 2)); arr(c(cx(0) + W, cx(1)), rep(yS + hS / 2, 2))
    harr(1, 2, yMid)
    yN <- yS - 0.5 - 2.7
    note(cx(0), yN, 2 * STEP + W - STEP, 2.7, "Inside search() (12)",
         c("1  tokenize(query)", "2  BM25 and TF-IDF score of every clause", "3  keep only the clauses of the product (HAB or AUTO)", "4  RRF fusion of the two ranks, then sort: best clause first", "Returns the order, the scores and the raw BM25 scores."))
  }
  if (part == 4) {
    head("D", "D  Generate and decide (sections 13-15)", "The top clause becomes a decision; confidence tells if a human should check it.")
    y0 <- top0 - 2.1
    node(0, y0, 13, "DECISION", "Clause type to decision: coverage, deductible, ceiling = covered; exclusion = excluded; conditional, procedure = to verify.", COL[["D"]], wr = 33)
    node(1, y0, 14, "simulated_llm()", "Top-1 clause gives coverage, cited clause, decision. Fields (6) give priority and flag. Simulated, not a real LLM.", COL[["D"]])
    node(2, y0, 15, "run_pipeline()", "Runs 7, 12, 14 per claim; confidence = (b1 - b2) / b1 on the BM25 scores of the top 2; one row per claim.", COL[["D"]])
    harr(0, 1, y0 + 1.05); harr(1, 2, y0 + 1.05)
    yN <- y0 - 0.5 - 1.6
    note(cx(0), yN, 2 * STEP + W - STEP, 1.6, "How the output is used",
         c("Confidence at or above a threshold: automatic processing. Below: human review.", "The threshold is tuned on the dev set and applied to the test set (run_eval.R)."))
    yE <- yN - 0.4 - 1.9
    rbox(0.3, yE, 11.4, 1.9, "#ffffff", LINE)
    txt(0.55, yE + 1.6, "Real example (test claim, product AUTO)", size = 12.5, face = "bold")
    lines_at(0.55, yE + 1.17, c(
      "Claim: \"Accident en roulant sans permis valable, mon permis était suspendu, l'autre",
      "véhicule est endommagé. Coût approximatif : 2.350 euros.\"",
      "Fields: amount 2350, no delay, no severity, no documents.  Top 3: AUTO-RC-X, AUTO-RC-C, AUTO-COL-C",
      "Output: clause AUTO-RC-X (exclusion), decision exclu, priority moyenne, flag 0, confidence 0.29"),
      size = 10.5, gap = 0.3)
  }
  popViewport()
  if (!is.null(file)) { dev.off(); invisible(file) } else invisible(NULL)
}
