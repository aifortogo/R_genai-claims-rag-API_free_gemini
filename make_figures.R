# Figures pour les slides (ggplot2) à partir de results/metrics.json et selective_curve.csv
suppressPackageStartupMessages({library(jsonlite); library(ggplot2)})
invisible(Sys.setlocale("LC_ALL", "C.UTF-8"))
# Racine du projet : fonctionne avec Rscript ET avec source() depuis RStudio (dossier de travail = racine ou R/).
find_root <- function() {
  f <- sub("^--file=", "", grep("^--file=.+", commandArgs(FALSE), value = TRUE))
  cands <- c(if (length(f)) file.path(dirname(f[1]), ".."), getwd(), file.path(getwd(), ".."))
  for (d in cands) if (file.exists(file.path(d, "shared", "lexicon.json"))) return(normalizePath(d, winslash = "/"))
  stop("Racine du projet introuvable (fichier shared/lexicon.json absent). Utilise setwd() sur le dossier du projet, ou lance le script avec Rscript.")
}
ROOT <- find_root()
RES <- file.path(ROOT, "results"); FIG <- file.path(RES, "figures"); dir.create(FIG, showWarnings = FALSE)
m <- fromJSON(file.path(RES, "metrics.json"))
BLUE <- "#2a78d6"; ORANGE <- "#eb6834"; AQUA <- "#1baf7a"; INK <- "#0b0b0b"; INK2 <- "#52514e"; GRID <- "#e6e5e1"; SURF <- "#fcfcfb"
pct <- function(x) paste0(round(100 * x), " %")
th <- theme_minimal(base_size = 12) + theme(plot.background = element_rect(fill = SURF, colour = NA), panel.grid.minor = element_blank(),
  panel.grid.major.x = element_blank(), panel.grid.major.y = element_line(colour = GRID), axis.text = element_text(colour = INK2),
  axis.title = element_text(colour = INK2), plot.title = element_text(colour = INK, size = 12.5, hjust = 0), plot.title.position = "plot",
  legend.position = "bottom", legend.title = element_blank(), plot.margin = margin(10, 14, 10, 10))
n_test <- m$n_test

# ---- Fig 1 : ablation du retrieval
ab <- m$ablation_rrf
lab <- c(naif = "RAG naïf", filtre_produit = "+ filtre produit", nettoyage_requete = "+ nettoyage requête", `filtre_produit+nettoyage` = "+ les deux")
d1 <- do.call(rbind, lapply(names(lab), function(k) data.frame(etape = lab[[k]], metrique = c("Recall@1", "Recall@3", "Recall@5"),
                                                               v = c(ab[[k]][["recall@1"]], ab[[k]][["recall@3"]], ab[[k]][["recall@5"]]))))
d1$etape <- factor(d1$etape, levels = unname(lab))
p1 <- ggplot(d1, aes(etape, v, fill = metrique)) + geom_col(position = position_dodge(0.8), width = 0.74, colour = SURF, linewidth = 0.8) +
  geom_text(aes(label = pct(v)), position = position_dodge(0.8), vjust = -0.5, size = 3.3, colour = INK) +
  scale_fill_manual(values = c(`Recall@1` = BLUE, `Recall@3` = ORANGE, `Recall@5` = AQUA)) +
  scale_y_continuous(limits = c(0, 1.05), breaks = seq(0, 1, 0.25), labels = pct, expand = c(0, 0)) + labs(x = NULL, y = NULL,
  title = sprintf("La bonne clause est-elle dans le top-k ? (test, n=%d, fusion BM25+TF-IDF)", n_test)) + th
ggsave(file.path(FIG, "fig1_retrieval_ablation.png"), p1, width = 9, height = 4.6, dpi = 160)

# ---- Fig 2 : exactitude de la décision
d2 <- data.frame(modele = factor(c("RAG naïf (sans filtre ni nettoyage)", "RAG final (retrieval + générateur simulé)",
                                   sprintf("Baseline ML supervisée (%d sinistres étiquetés)", m$baseline_ml$n_train),
                                   "Plafond : lecteur parfait sur le top-3"), levels = rev(c("RAG naïf (sans filtre ni nettoyage)", "RAG final (retrieval + générateur simulé)",
                                   sprintf("Baseline ML supervisée (%d sinistres étiquetés)", m$baseline_ml$n_train), "Plafond : lecteur parfait sur le top-3"))),
                 v = c(ab$naif$decision_acc, m$pipeline$rrf$decision_acc, m$baseline_ml$decision_acc, m$pipeline$rrf$citation_in_top3),
                 g = c("rag", "rag", "ml", "borne"))
p2 <- ggplot(d2, aes(v, modele, fill = g)) + geom_col(width = 0.55) + geom_text(aes(label = pct(v)), hjust = -0.2, size = 3.8, colour = INK) +
  scale_fill_manual(values = c(rag = BLUE, ml = ORANGE, borne = "#c9c8c2"), guide = "none") +
  scale_x_continuous(limits = c(0, 1.05), breaks = seq(0, 1, 0.25), labels = pct, expand = c(0, 0)) +
  labs(x = NULL, y = NULL, title = sprintf("Décision de couverture : exactitude sur le jeu de test (n=%d)", n_test)) + th +
  theme(panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(colour = GRID))
ggsave(file.path(FIG, "fig2_decision_accuracy.png"), p2, width = 9, height = 3.9, dpi = 160)

# ---- Fig 3 : automatisation vs exactitude
cv <- read.csv(file.path(RES, "selective_curve.csv")); cv <- cv[order(cv$automation_rate), ]
s <- m$selective
p3 <- ggplot(cv, aes(automation_rate, accuracy_auto)) + geom_hline(yintercept = s$target_accuracy, linetype = "22", colour = INK2) +
  annotate("text", x = 0.99, y = s$target_accuracy + 0.012, label = "cible 90 % (fixée sur dev)", hjust = 1, size = 3.4, colour = INK2) +
  geom_line(colour = BLUE, linewidth = 0.9) +
  geom_point(data = data.frame(x = s$test_automation_rate, y = s$test_accuracy_auto), aes(x, y), colour = ORANGE, size = 3.6) +
  annotate("text", x = s$test_automation_rate - 0.02, y = s$test_accuracy_auto - 0.045, hjust = 1, size = 3.5, colour = INK,
           label = sprintf("seuil choisi sur dev :\n%s automatisé, %s exact (test)", pct(s$test_automation_rate), pct(s$test_accuracy_auto))) +
  scale_x_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.25), labels = pct) + scale_y_continuous(limits = c(0.7, 1), breaks = seq(0.7, 1, 0.1), labels = pct) +
  labs(x = "Part des dossiers traités automatiquement", y = "Exactitude sur ces dossiers", title = "Le seuil de confiance échange automatisation contre fiabilité (test)") + th
ggsave(file.path(FIG, "fig3_selective_prediction.png"), p3, width = 9, height = 4.4, dpi = 160)
cat("figures:", paste(list.files(FIG), collapse = ", "), "\n")
