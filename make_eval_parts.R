# What each section of run_eval.R does: 4 readable pictures, drawn in R (grid only).
# Usage: source("R/make_eval_parts.R"); draw_eval_part(1, "docs/eval_part1.png")  # parts 1..4
#        notebook chunk (fig.width = 12, fig.height = eval_part_height(k)): draw_eval_part(k)
library(grid)

eval_part_height <- function(part) c(7.3, 7.2, 7.4, 8.6)[part]

draw_eval_part <- function(part, file = NULL, dpi = 150) {
  invisible(Sys.setlocale("LC_ALL", "C.UTF-8"))
  width <- 12; height <- eval_part_height(part)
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
  top0 <- height - 1.3
  wide <- 2 * STEP + W - STEP   # width of a note spanning 2 columns
  full <- 3 * STEP - 0.3        # width of a note spanning 3 columns

  if (part == 1) {
    head("A", "Setup and metric tools (data and index, metric functions)", "Everything the evaluation needs before any number is computed.")
    y0 <- top0 - 2.1
    node(0, y0, "D", "data and index", "Reads claims.csv and the clauses. Builds the index on the clauses alone. Splits the claims: dev 176, test 262.", COL[["A"]])
    node(1, y0, "M", "metric functions", "Small functions defined once, used by every section below. Listed in the box underneath.", COL[["A"]])
    note(cx(2), y0, W, 2.1, "Golden rule", c("Tuned on dev: threshold,", "baseline. Reported on", "test: every metric."))
    harr(0, 1, y0 + 1.05)
    yN <- y0 - 0.5 - 3.0
    note(cx(0), yN, full, 3.0, "The metric functions",
         c("macro_f1(y, p): mean F1 over the classes, each class weighs the same.",
           "sdiv(a, b): division that returns 0 when the denominator is 0.",
           "binary_metrics(): accuracy, precision, recall, specificity, NPV, balanced accuracy, MCC.",
           "multiclass_metrics(): same metrics, overall and one-vs-rest per class.",
           "retrieval_metrics(): rank of the right clause: recall@1/3/5 and MRR.",
           "pipeline_metrics(): accuracy of coverage, decision, citation, amount, priority, flag."))
  }
  if (part == 2) {
    head("B", "Models compared on test (sections 1-3)", "Three retrieval methods, four ablation settings, and a supervised baseline without RAG.")
    y0 <- top0 - 2.1
    node(0, y0, 1, "retrieval + pipeline", "For bm25, tfidf and rrf: retrieval_metrics() and run_pipeline() on test, then pipeline_metrics().", COL[["B"]])
    node(1, y0, 2, "ablation (RRF)", "Four settings of (product filter, query cleaning). Gives figure 1. Writes predictions.csv.", COL[["B"]])
    node(2, y0, 3, "supervised baseline", "No clauses: TF-IDF + ridge multinomial regression, trained on dev only, one model each for coverage, decision, clause.", COL[["B"]], wr = 33)
    harr(0, 1, y0 + 1.05)
    yN <- y0 - 0.5 - 3.0
    note(cx(0), yN, full, 3.0, "Details",
         c("1  Same test claims for the three methods; only the retrieval changes.",
           "2  naif = no filter, no cleaning;  filtre_produit;  nettoyage_requete;  both = final pipeline.",
           "3  Vocabulary: words present in at least 2 dev claims. IDF computed on dev only.",
           "3  set.seed(1): the start of multinom is random, the seed makes it reproducible.",
           "The baseline is the 'old way, with labels': a benchmark the RAG is compared with."))
  }
  if (part == 3) {
    head("C", "Choosing a threshold, errors, detailed metrics (sections 4-6)", "What can be automated, where the pipeline fails, and the full classification metrics.")
    y0 <- top0 - 2.1
    node(0, y0, 4, "selective prediction", "Picks on dev the confidence threshold that reaches 90% accuracy with the most claims automated, then applies it to test.", COL[["C"]], wr = 33)
    node(1, y0, 5, "error analysis", "Confusion matrix of the decision on test, and the 12 most frequent confusions between clauses.", COL[["C"]])
    node(2, y0, 6, "classification metrics", "Accuracy, precision, recall, specificity, NPV, balanced accuracy, MCC: decision (RAG and baseline), flag (RAG).", COL[["C"]], wr = 33)
    harr(0, 1, y0 + 1.05); harr(1, 2, y0 + 1.05)
    yN <- y0 - 0.5 - 3.0
    note(cx(0), yN, full, 3.0, "Details",
         c("4  Claims with confidence >= tau are automated, the others go to a human.",
           "4  If the threshold transfers badly, test accuracy stays below 0.90: reported as is.",
           "5  Rows of the confusion matrix = expected decision, columns = predicted.",
           "6  Decision: 3 classes (couvert, exclu, a_verifier); flag: 2 classes, positive = 1.",
           "6  The flag and priority results are almost perfect by construction (simulated generator)."))
  }
  if (part == 4) {
    head("D", "Outputs and reading the results", "Everything is written to results/, then read back by the figures, the ROI and the notebook.")
    y0 <- top0 - 2.1
    node(0, y0, "W", "write_json()", "Writes all the metrics to results/metrics.json (full precision).", COL[["D"]])
    node(1, y0, "P", "cat(toJSON())", "Prints on screen: retrieval, baseline and selective prediction.", COL[["D"]])
    note(cx(2), y0, W, 2.1, "Read back by", c("make_figures.R", "roi.R", "the notebook"))
    harr(0, 1, y0 + 1.05)
    y1 <- y0 - 0.5 - 3.0
    note(cx(0), y1, wide, 3.0, "Files in results/",
         c("metrics.json", "predictions.csv", "selective_curve.csv", "confusion_decision.csv", "top_confusions.csv, classification_per_class.csv"))
    note(cx(2), y1, W, 3.0, "Test results", c("Decision acc.: RAG 0.76,", "baseline 0.91.", "MCC: RAG 0.60, baseline 0.85.", "Selective: 63% automated,", "accuracy 0.85 (target 0.90)."))
    y2 <- y1 - 0.5 - 1.0
    rbox(0.3, y2, 11.4, 1.0, "#ffffff", LINE)
    txt(0.55, y2 + 0.5, "Read honestly: on this synthetic data the supervised baseline beats the RAG on decisions.", size = 11.5, col = INK)
  }
  popViewport()
  if (!is.null(file)) { dev.off(); invisible(file) } else invisible(NULL)
}
