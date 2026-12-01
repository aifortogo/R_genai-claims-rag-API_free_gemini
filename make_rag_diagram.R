# Diagram of what each section of rag.R does, drawn in R (grid only).
# Numbers 1-15 are the numbered sections of rag.R ("----- 1." ... "----- 14.").
# Usage: source("R/make_rag_diagram.R"); draw_rag("docs/rag_steps.png")
#        in a notebook chunk (fig.width = 16, fig.height = 13.4):  draw_rag()
library(grid)

draw_rag <- function(file = NULL, width = 16, height = 13.4, dpi = 150) {
  invisible(Sys.setlocale("LC_ALL", "C.UTF-8"))
  BG <- "#fcfcfb"; INK <- "#0b0b0b"; INK2 <- "#52514e"; LINE <- "#d9d8d3"; SURF <- "#f0efec"
  BLUE <- "#2a78d6"; ORANGE <- "#eb6834"; GREEN <- "#1baf7a"; NAVY <- "#10233b"

  if (!is.null(file)) png(file, width = width * dpi, height = height * dpi, res = dpi, bg = BG, type = "cairo")
  grid.newpage()
  pushViewport(viewport(xscale = c(0, width), yscale = c(0, height)))
  grid.rect(gp = gpar(fill = BG, col = NA))

  # ---- drawing helpers (coordinates in inches, origin bottom-left)
  txt <- function(x, y, s, size = 10, col = INK, face = "plain", family = "sans", just = c("left", "center"), lh = 1.15)
    grid.text(s, unit(x, "native"), unit(y, "native"), just = just,
              gp = gpar(fontsize = size, col = col, fontface = face, fontfamily = family, lineheight = lh))
  rbox <- function(x, y, w, h, fill = "#ffffff", line = LINE, lwd = 1.4)
    grid.roundrect(unit(x, "native"), unit(y, "native"), unit(w, "native"), unit(h, "native"), just = c("left", "bottom"),
                   r = unit(0.1, "native"), gp = gpar(fill = fill, col = line, lwd = lwd))
  arr <- function(x, y, col = INK2, lwd = 1.8)   # polyline with an arrow head at the last point
    grid.lines(unit(x, "native"), unit(y, "native"), gp = gpar(col = col, fill = col, lwd = lwd),
               arrow = arrow(length = unit(0.11, "inches"), type = "closed"))
  wrap <- function(s, n) paste(strwrap(s, n), collapse = "\n")
  lines_at <- function(x, ytop, v, size = 9.3, gap = 0.27, col = INK2)   # one text line per element, top-down
    for (i in seq_along(v)) txt(x, ytop - (i - 1) * gap, v[i], size = size, col = col)

  # ---- grid of boxes: 5 columns, each lane has its own y
  W <- 2.9; H <- 1.6; X0 <- 0.3; STEP <- 3.15
  cx <- function(col) X0 + col * STEP          # left edge of a column
  node <- function(col, ybot, num, name, desc, color, h = H, name_lines = 1) {
    x <- cx(col)
    rbox(x, ybot, W, h)
    grid.rect(unit(x, "native"), unit(ybot + h, "native"), unit(0.09, "native"), unit(h, "native"),
              just = c("left", "top"), gp = gpar(fill = color, col = NA))
    grid.circle(unit(x + 0.42, "native"), unit(ybot + h - 0.38, "native"), r = unit(0.2, "native"), gp = gpar(fill = color, col = NA))
    txt(x + 0.42, ybot + h - 0.38, as.character(num), size = 11, col = "white", face = "bold", just = c("center", "center"))
    txt(x + 0.75, ybot + h - 0.38 - (name_lines - 1) * 0.08, name, size = 10.5, face = "bold", family = "mono", lh = 1)
    txt(x + 0.2, ybot + (h - 0.55 - name_lines * 0.18) / 2 + 0.02, wrap(desc, 38), size = 9.3, col = INK2, just = c("left", "center"))
  }
  lane_label <- function(x, y, s, color) {
    grid.rect(unit(x, "native"), unit(y - 0.02, "native"), unit(0.09, "native"), unit(0.3, "native"), just = c("left", "center"), gp = gpar(fill = color, col = NA))
    txt(x + 0.18, y, s, size = 10.5, col = color, face = "bold")
  }

  # ---- title
  txt(0.3, height - 0.4, "What each section of rag.R does", size = 19, face = "bold")
  txt(0.3, height - 0.85, "Numbers are the numbered sections of the script (14 appears twice in the file: here 14 = simulated_llm, 15 = run_pipeline).", size = 11, col = INK2)

  # ---- lane A: prepare once (y: 9.1 to 10.7)
  yA <- 9.9
  lane_label(0.3, yA + H + 0.3, "A   PREPARE ONCE: normalisation rules (1-3) and clause index (4, 8)", BLUE)
  node(0, yA, 1, "fromJSON()", "Loads the French rules from shared/lexicon.json: accents table, stop words, suffixes, irregular plurals.", BLUE)
  node(1, yA, 2, "stem()", "Reduces a word to an approximate stem: known irregular plural, else the first suffix that keeps enough letters.", BLUE)
  node(2, yA, 3, "tokenize()", "No accents, lower case, split, drop stop words, stem. Same function for clauses and queries.", BLUE)
  node(3, yA, 4, "load_chunks()", "Reads conditions_generales.md and cuts it into passages: 34 clauses = 34 passages.", BLUE)
  node(4, yA, 8, "build_index()", "Word counts per passage, BM25 and TF-IDF weights. to_clause() keeps the best passage of each clause.", BLUE)
  arr(c(cx(0) + W, cx(1)), rep(yA + H / 2, 2)); arr(c(cx(1) + W, cx(2)), rep(yA + H / 2, 2))
  txt(cx(2) + W + (STEP - W) / 2, yA + H / 2, "+", size = 16, col = BLUE, face = "bold", just = c("center", "center"))
  arr(c(cx(3) + W, cx(4)), rep(yA + H / 2, 2))

  # ---- lane B: for each claim, understand the text (y: 6.9 to 8.5)
  yB <- 7.3
  lane_label(0.3, yB + H + 0.3, "B   FOR EACH CLAIM: read the text", ORANGE)
  node(0, yB, 6, "extract_fields()", "Applies the regexes to the original text: amount, delay, severity, supporting documents. No LLM.", ORANGE)
  node(1, yB, 5, "*_RE patterns", "Regular expressions for an amount (AMT), a delay (DELAY), a severity word (SEV) and documents (JUSTIF).", ORANGE, name_lines = 1)
  node(2, yB, 7, "clean_query()", "Drops the sentences with an amount, documents or a delay: they would pollute the search.", ORANGE)
  arr(c(cx(1), cx(0) + W), rep(yB + H / 2, 2)); arr(c(cx(1) + W, cx(2)), rep(yB + H / 2, 2))
  # note box (cols 3-4)
  rbox(cx(3), yB, W * 2 + (STEP - W) - 0.5, H, SURF, LINE)
  txt(cx(3) + 0.2, yB + H - 0.35, "Two paths for each claim", size = 10.5, face = "bold")
  lines_at(cx(3) + 0.2, yB + H - 0.75, c("The original text goes to extract_fields (6): structured fields.", "The cleaned text goes to the search (9-12): the clauses.", "The fields come back at 14, with the top-1 clause."))

  # ---- lane C: retrieve (y: 3.3 to 5.9)
  yC <- 3.9; hS <- 1.4
  lane_label(0.3, yC + 2 * hS + 0.1 + 0.3, "C   RETRIEVE: find the closest clauses", GREEN)
  node(2, yC + hS + 0.1, 9, "bm25_scores()", "Rare words weigh more, repeated words saturate, long passages are normalised.", GREEN, h = hS)
  node(2, yC, 10, "tfidf_scores()", "Cosine similarity between the weighted query and each passage vector.", GREEN, h = hS)
  yMid <- yC + hS + 0.05
  node(3, yMid - H / 2, 11, "ranks_desc()", "Rank of each clause by decreasing score; ties broken by position.", GREEN)
  node(4, yMid - H / 2, 12, "search()", "Keeps the clauses of the contract's product, then fuses the two ranks: RRF = 1/(60 + rank BM25) + 1/(60 + rank TF-IDF).", GREEN)
  # 7 -> 9 and 10 (bracket on the left of the stack)
  arr(c(cx(2) + W / 2, cx(2) + W / 2), c(yB, yC + 2 * hS + 0.1))
  txt(cx(2) + W / 2 + 0.12, (yB + yC + 2 * hS + 0.1) / 2, "clean query", size = 9, col = INK2)
  # 9, 10 -> 11
  arr(c(cx(2) + W, cx(3)), rep(yC + hS + 0.1 + hS / 2, 2)); arr(c(cx(2) + W, cx(3)), rep(yC + hS / 2, 2))
  arr(c(cx(3) + W, cx(4)), rep(yMid, 2))
  # 8 -> 12 (vertical along column 4)
  arr(c(cx(4) + W - 0.25, cx(4) + W - 0.25), c(yA, yMid + H / 2)); txt(cx(4) + W - 0.37, (yA + yB + H) / 2, "index", size = 9, col = INK2, just = c("right", "center"))
  # note box cols 0-1
  rbox(cx(0), yC, W * 2 + (STEP - W), 2 * hS + 0.1, SURF, LINE)
  txt(cx(0) + 0.2, yC + 2 * hS + 0.1 - 0.35, "Inside search() (12)", size = 10.5, face = "bold")
  lines_at(cx(0) + 0.2, yC + 2 * hS + 0.1 - 0.75,
           c("1   tokenize(query)", "2   BM25 and TF-IDF score of every clause", "3   keep only the clauses of the product (HAB or AUTO)",
             "4   RRF fusion of the two ranks", "5   sort: best clause first"))
  lines_at(cx(0) + 0.2, yC + 0.75, c("Returns the clause order, the scores, and the raw BM25", "scores (reused for the confidence)."))

  # ---- lane D: generate and decide (y: 0.9 to 2.5)
  yD <- 1.45
  lane_label(0.3, yD + H + 0.3, "D   GENERATE AND DECIDE", NAVY)
  node(4, yD, 13, "DECISION", "Clause type to decision: coverage, deductible, ceiling = covered; exclusion = excluded; conditional, procedure = to verify.", NAVY)
  node(3, yD, 14, "simulated_llm()", "Top-1 clause gives coverage, cited clause, decision. Fields (6) give priority and flag. Simulated, not a real LLM.", NAVY)
  node(2, yD, 15, "run_pipeline()", "Runs 7, 12, 14 for every claim; adds confidence = (b1 - b2) / b1 on the BM25 scores of the top 2; returns one row per claim.", NAVY)
  arr(c(cx(4) + W / 2, cx(4) + W / 2), c(yMid - H / 2, yD + H))
  arr(c(cx(4), cx(3) + W), rep(yD + H / 2, 2)); arr(c(cx(3), cx(2) + W), rep(yD + H / 2, 2))
  # note box cols 0-1: how the confidence is used
  rbox(cx(0), yD, W * 2 + (STEP - W), H, SURF, LINE)
  txt(cx(0) + 0.2, yD + H - 0.35, "How the output is used", size = 10.5, face = "bold")
  lines_at(cx(0) + 0.2, yD + H - 0.68, gap = 0.25, v = c("Confidence at or above a threshold: automatic processing.", "Below the threshold: human review.", "The threshold is tuned on the dev set and applied to", "the test set in run_eval.R."))

  # ---- worked example strip
  yE <- 0.1
  rbox(0.3, yE, 15.4, 1.1, "#ffffff", LINE)
  txt(0.5, yE + 0.88, "Real example (test claim, product AUTO)", size = 10, face = "bold")
  lines_at(0.5, yE + 0.62, c(
    "Claim:  \"Accident en roulant sans permis valable, mon permis \u00e9tait suspendu, l'autre v\u00e9hicule est endommag\u00e9. Co\u00fbt approximatif : 2.350 euros.\"",
    "Cleaned query: second sentence removed.   Fields: amount 2350, no delay, no severity, no documents.   Top 3: AUTO-RC-X, AUTO-RC-C, AUTO-COL-C",
    "Output:  cited clause AUTO-RC-X (exclusion), decision exclu, priority moyenne, flag 0, confidence 0.29   (expected: AUTO-RC-X, exclu)"),
    size = 8.8, gap = 0.24)

  popViewport()
  if (!is.null(file)) { dev.off(); invisible(file) } else invisible(NULL)
}
