# Modèle de ROI ILLUSTRATIF. Seuls les taux d'automatisation et d'erreur viennent des mesures (données synthétiques, générateur simulé) ;
# tous les autres paramètres sont des HYPOTHÈSES à remplacer par les chiffres de l'entreprise visée.
suppressPackageStartupMessages(library(jsonlite)); invisible(Sys.setlocale("LC_ALL", "C.UTF-8"))
# Racine du projet : fonctionne avec Rscript ET avec source() depuis RStudio (dossier de travail = racine ou R/).
find_root <- function() {
  f <- sub("^--file=", "", grep("^--file=.+", commandArgs(FALSE), value = TRUE))
  cands <- c(if (length(f)) file.path(dirname(f[1]), ".."), getwd(), file.path(getwd(), ".."))
  for (d in cands) if (file.exists(file.path(d, "shared", "lexicon.json"))) return(normalizePath(d, winslash = "/"))
  stop("Racine du projet introuvable (fichier shared/lexicon.json absent). Utilise setwd() sur le dossier du projet, ou lance le script avec Rscript.")
}
ROOT <- find_root()
s <- fromJSON(file.path(ROOT, "results", "metrics.json"))$selective
meas_auto <- s$test_automation_rate; meas_err <- 1 - s$test_accuracy_auto

COMMON <- list(volume = 40000, cost_h = 55, manual_min = 8, spot_check = 0.10, spot_min = 3, rework_min = 20, llm_cost = 0.02, run_cost = 60000, build = 90000)
SCEN <- list(prudent = list(auto = 0.40, err = 0.15, assisted_min = 6),
             `base (mesuré)` = list(auto = round(meas_auto, 3), err = round(meas_err, 3), assisted_min = 5),
             optimiste = list(auto = 0.70, err = 0.07, assisted_min = 4.5))
rows <- lapply(names(SCEN), function(n) {
  c <- c(COMMON, SCEN[[n]])
  new_min <- c$auto * c$spot_check * c$spot_min + (1 - c$auto) * c$assisted_min + c$auto * c$err * c$rework_min
  saved_h <- (c$manual_min - new_min) * c$volume / 60
  gross <- saved_h * c$cost_h
  net <- gross - c$llm_cost * c$volume - c$run_cost
  data.frame(scenario = n, automatisation = c$auto, erreur_auto = c$err, minutes_par_dossier = round(new_min, 2), heures_economisees = round(saved_h),
             gain_brut_eur = round(gross), gain_net_annuel_eur = round(net), retour_sur_investissement_mois = if (net > 0) round(12 * c$build / net, 1) else NA)
})
roi <- do.call(rbind, rows)
write.csv(roi, file.path(ROOT, "results", "roi.csv"), row.names = FALSE)
print(roi, row.names = FALSE)
