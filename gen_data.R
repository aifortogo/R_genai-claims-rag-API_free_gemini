# =====================================================================================================
#
#
# gen_data.R : génération des données synthétiques pour le « Triage de sinistres par RAG »
#
#
#
# =====================================================================================================
#
# OBJECTIF:
#
# Géneration de données synthétitiques(tout ce dont le pipeline RAG a besoin) :
#
#         1. une base documentaire : les conditions générales (34 clauses fictives, habitation et auto) ;
#
#         2. un jeu de déclarations de sinistre en texte libre, avec les réponses attendues (les « labels »),
#        pour pouvoir mesurer la qualité du retrieval et de la décision.
#
# ENTRÉES:
#         - R/corpus_source.R:   texte des clauses (objet `src$clauses`) et gabarits de déclarations (`src$scenarios`,
#                       listes de bruit, de montants, de délais...). Modifier ce fichier modifie les données.
#         - shared/lexicon.json: présent uniquement parce que `find_root()` s'en sert pour reconnaître la racine du projet.
#
# SORTIES: dans le folder data
#         - data/conditions_generales.md :  les clauses, une par « Article », avec une ligne de métadonnées
#         - data/claims.csv              :  une ligne par déclaration : texte + labels + colonne `split` (dev / test)
#
# =====================================================================================================


# ---- 0. Préparation :---------------------------------------------
#--------------------------------------------------------------------------------------------------------
#--------------------------------------------------------------------------------------------------------
#--------------------------------------------------------------------------------------------------------



# Trouve le dossier racine du projet, que le script soit lancé avec Rscript (le chemin du script est alors
# connu) ou avec source() depuis RStudio (il ne l'est pas : on teste le dossier de travail et son parent).
# La racine est reconnue par la présence de shared/lexicon.json.
find_root <- function() {
  f <- sub("^--file=", "", grep("^--file=.+", commandArgs(FALSE), value = TRUE))
  cands <- c(if (length(f)) file.path(dirname(f[1]), ".."), getwd(), file.path(getwd(), ".."))
  for (d in cands) if (file.exists(file.path(d, "shared", "lexicon.json"))) return(normalizePath(d, winslash = "/"))
  stop("Racine du projet introuvable (fichier shared/lexicon.json absent). Utilise setwd() sur le dossier du projet, ou lance le script avec Rscript.")
}
ROOT <- find_root()
invisible(Sys.setlocale("LC_ALL", "C.UTF-8"))   # accents et « € » lus et écrits correctement (UTF-8)
set.seed(42)                                     # graine : voir l'avertissement en tête de fichier

# Charge le corpus (texte des clauses et des scénarios). Le fichier définit l'objet `src`.
# Ta version appelait source("corpus_source.R"), qui ne marche que si le dossier de travail est R/. Ici on
# essaie d'abord l'emplacement normal (<racine>/R/), puis le dossier courant, et on s'arrête avec un message
# clair si le fichier est introuvable.
corpus_path <- c(file.path(ROOT, "R", "corpus_source.R"), "corpus_source.R")
corpus_path <- corpus_path[file.exists(corpus_path)][1]
if (is.na(corpus_path)) stop("corpus_source.R introuvable : place-le dans le dossier R/ du projet (", file.path(ROOT, "R"), ").")
source(corpus_path, encoding = "UTF-8")   # définit `src`

clauses <- src$clauses                                            # liste de 34 clauses (id, produit, garantie, type, titre, texte)
by_id <- setNames(clauses, vapply(clauses, `[[`, "", "id"))       # accès direct à une clause par son identifiant

# Règle qui fixe la réponse attendue : la décision dépend uniquement du TYPE de la clause qui s'applique.
#   couverture, franchise, plafond   -> le sinistre est couvert
#   exclusion                        -> le sinistre est exclu
#   conditionnelle, procedure        -> il faut vérifier (condition à remplir, formalité manquante...)
DECISION <- c(couverture = "couvert", franchise = "couvert", plafond = "couvert",
              exclusion = "exclu", conditionnelle = "a_verifier", procedure = "a_verifier")


# ---- 1. Conditions générales : écriture de data/conditions_generales.md ----------------------------
#--------------------------------------------------------------------------------------------------------
#--------------------------------------------------------------------------------------------------------
#--------------------------------------------------------------------------------------------------------

# Format voulu pour le RAG : un « ### Article <id> — <titre> » par clause, suivi d'une ligne de métadonnées
# [produit | garantie | type] puis du texte. Les clauses sont groupées sous « ## HABITATION » / « ## AUTOMOBILE ».
md <- c("# Conditions générales (synthétiques) — Habitation & Auto", "",
        "> Document fictif généré pour une démonstration. Aucune donnée réelle.", "")
for (p in list(c("HAB", "HABITATION"), c("AUTO", "AUTOMOBILE"))) {
  md <- c(md, paste0("## ", p[2]), "")
  for (c in Filter(function(x) x$produit == p[1], clauses))       # note : `c` désigne ici une clause (R retrouve quand même la fonction c())
    md <- c(md, paste0("### Article ", c$id, " — ", c$titre),
            sprintf("[produit: %s | garantie: %s | type: %s]", c$produit, c$garantie, c$type), c$texte, "")
}
writeLines(md, file.path(ROOT, "data", "conditions_generales.md"), useBytes = TRUE)


# ---- 2. Déclarations : fonctions d'aide ----------------------------------------------------------------
#--------------------------------------------------------------------------------------------------------
#--------------------------------------------------------------------------------------------------------
#--------------------------------------------------------------------------------------------------------

# Tire un élément au hasard dans une liste ou un vecteur (un tirage).
pick <- function(x) x[[sample.int(length(x), 1)]]

# Écrit un montant (nombre) sous l'une de 5 formes, tirée au hasard, comme le feraient de vrais clients :
#   "2350 €", "2350€", "2.350 euros", "2 350 EUR", "environ 2350 euros".
# `big()` insère le séparateur de milliers (un point ou une espace) tous les 3 chiffres.
fmt_amount <- function(a) {
  big <- function(sep) gsub("(\\d)(?=(\\d{3})+$)", paste0("\\1", sep), format(a, scientific = FALSE, trim = TRUE), perl = TRUE)
  switch(sample(0:4, 1) + 1, paste0(a, " €"), paste0(a, "€"), paste0(big("."), " euros"), paste0(big(" "), " EUR"), paste0("environ ", a, " euros"))
}

# Introduit une faute de frappe dans un mot de 5 lettres ou plus : soit deux lettres voisines inversées,
# soit une lettre supprimée (jamais la première ni les deux dernières). Les mots courts restent intacts.
typo <- function(w) {
  n <- nchar(w); if (n < 5) return(w)
  i <- sample(1:(n - 3), 1); ch <- strsplit(w, "")[[1]]
  if (runif(1) < 0.5) { ch[c(i + 1, i + 2)] <- ch[c(i + 2, i + 1)]; paste(ch, collapse = "") } else paste(ch[-(i + 1)], collapse = "")
}

# Dégrade un texte pour le rendre moins propre, deux effets indépendants :
#   - 25 % des textes reçoivent des fautes de frappe (chaque mot a alors 5 % de chances d'être touché) ;
#   - 15 % des textes perdent leurs accents (saisie sur un clavier ou un téléphone sans accents).
# Ce bruit rend le retrieval volontairement plus difficile.
degrade <- function(text) {
  if (runif(1) < 0.25) text <- paste(vapply(strsplit(text, " ", fixed = TRUE)[[1]], function(w) if (runif(1) < 0.05) typo(w) else w, ""), collapse = " ")
  if (runif(1) < 0.15) text <- chartr("àâéèêëîïôùûüçÀÉÈ", "aaeeeeiiouuucAEE", text)
  text
}


# ---- 3. Déclarations : fabrication d'un sinistre -----------------------------------------------------
#--------------------------------------------------------------------------------------------------------
#--------------------------------------------------------------------------------------------------------
#--------------------------------------------------------------------------------------------------------




# Fabrique UNE déclaration pour la clause `cid` (son identifiant, par exemple "HAB-VOL-P") et renvoie une
# ligne de data.frame : le texte et tous ses labels. La déclaration est écrite pour illustrer cette clause ;
# la clause « attendue » du retrieval est donc connue par construction (colonne clause_id).
#
# Ordre de construction du texte (chaque morceau est ajouté à `parts`) :
#   ouverture (1 fois sur 2) -> phrase-type de la clause -> blessé ou logement inhabitable (rare, clauses
#   concernées uniquement) -> montant (4 fois sur 5) -> justificatifs (si montant >= 3000, 1 fois sur 2)
#   -> délai de déclaration (20 % des cas) -> 0 à 2 phrases de bruit.
# Les marqueurs {ct} (n° de contrat), {a} (montant), {n} (jours) des gabarits sont remplacés par leur valeur.

build_claim <- function(cid) {
  sc <- src$scenarios[[cid]]; cl <- by_id[[cid]]     # sc : phrases-types et fourchette de montants ; cl : la clause
  ct <- sample(1000000:9999999, 1)                   # numéro de contrat fictif, à 7 chiffres
  parts <- character(0)
  
  # Ouverture : une formule de politesse, une fois sur deux.
  if (runif(1) < 0.5) parts <- c(parts, sub("{ct}", ct, pick(src$`open`), fixed = TRUE))
  # Cœur de la déclaration : une phrase-type propre à la clause.
  parts <- c(parts, pick(sc$textes))
  
  # Gravité : un blessé (clauses de responsabilité civile, collision, usage pro), ou un logement inhabitable
  # (incendie couvert). Elle fera passer la priorité à « haute ».
  severity <- 0
  if (cid %in% c("AUTO-RC-C", "AUTO-RC-X", "AUTO-COL-C", "AUTO-USA-X") && runif(1) < 0.25) { parts <- c(parts, pick(src$inj)); severity <- 1 }
  if (cid == "HAB-INC-C" && runif(1) < 0.35) { parts <- c(parts, src$inh[[1]]); severity <- 1 }
  
  # Montant : absent dans 20 % des cas ; sinon tiré dans la fourchette de la clause (lo, hi), arrondi à 50 €.
  amount <- NA_real_
  if (runif(1) > 0.2) {
    amount <- max(50, round(runif(1, sc$lo, sc$hi) / 50) * 50)
    parts <- c(parts, sub("{a}", fmt_amount(amount), pick(src$amt_t), fixed = TRUE))
  }
  
  # Justificatifs (« J'ai les factures et des photos ») : possibles seulement si le montant atteint 3000 €.
  justif <- 0
  if (!is.na(amount) && amount >= 3000 && runif(1) < 0.5) { parts <- c(parts, src$justif); justif <- 1 }
  
  # Délai de déclaration : 12 % de déclarations tardives (9 à 40 jours), 8 % très rapides (1 à 6 jours),
  # sinon aucun délai mentionné. Au-delà de 8 jours, la clause de déclaration (8 jours) n'est plus respectée.
  delay <- NA_real_
  r <- runif(1)
  if (r < 0.12) delay <- sample(9:40, 1) else if (r < 0.20) delay <- sample(1:6, 1)
  if (!is.na(delay)) parts <- c(parts, sub("{n}", delay, pick(src$delay), fixed = TRUE))
  
  # Bruit : 0, 1 ou 2 phrases sans rapport avec le sinistre (ancienneté du contrat, téléphone, politesse...).
  for (i in seq_len(sample(0:2, 1))) parts <- c(parts, sub("{ct}", ct, pick(src$noise), fixed = TRUE))
  
  # ---- Labels : calculés par des règles, jamais devinés -------------------------------------------------
  # Décision : fixée par le type de la clause (voir DECISION plus haut).
  decision <- unname(DECISION[cl$type])
  # Priorité : haute s'il y a un blessé / un logement inhabitable, un montant >= 8000 €, ou un incendie ;
  # sinon moyenne si le montant est inconnu ou >= 1500 € ; sinon basse.
  prio <- if (severity == 1 || (!is.na(amount) && amount >= 8000) || cl$garantie == "incendie") "haute" else if (is.na(amount) || amount >= 1500) "moyenne" else "basse"
  # Signal « à vérifier » (1/0) : décision à vérifier, ou délai de déclaration > 8 jours, ou montant >= 8000 €
  # sans justificatifs.
  flag <- as.integer(decision == "a_verifier" || (!is.na(delay) && delay > 8) || (!is.na(amount) && amount >= 8000 && justif == 0))
  
  # Les morceaux sont assemblés puis dégradés (fautes, accents) : le texte final est ce que verra le pipeline.
  data.frame(texte = degrade(paste(parts, collapse = " ")), produit = cl$produit, garantie = cl$garantie, clause_id = cid,
             decision = decision, priorite = prio, montant_eur = amount, delai_jours = delay, flag_verif = flag, stringsAsFactors = FALSE)
}


# ---- 4. Assemblage du jeu de données ------------------------------------------------------------------
#--------------------------------------------------------------------------------------------------------
#--------------------------------------------------------------------------------------------------------
#--------------------------------------------------------------------------------------------------------

# Pour chaque scénario (une clause), on fabrique 12 à 18 déclarations. Les 40 % premières vont dans le jeu
# de développement (`dev` : réglage du seuil et entraînement de la baseline), les autres dans le jeu de
# test (`test` : toutes les métriques finales). Le découpage est donc fait PAR CLAUSE : chaque clause est
# présente dans les deux jeux, pour que le test ne soit pas dominé par quelques clauses.
rows <- do.call(rbind, lapply(names(src$scenarios), function(cid) {
  n <- sample(12:18, 1)
  d <- do.call(rbind, lapply(seq_len(n), function(i) build_claim(cid)))
  d$split <- ifelse(seq_len(n) <= round(0.4 * n), "dev", "test")
  d
}))

# On mélange les lignes (pour ne pas laisser les déclarations groupées par clause) et on numérote : C0001...
rows <- rows[sample(nrow(rows)), ]
rows$claim_id <- sprintf("C%04d", seq_len(nrow(rows)))

# Colonnes dans l'ordre de lecture, puis écriture. Les montants et délais absents sont écrits vides (NA -> "").
#   claim_id, split          identifiant et jeu (dev / test)
#   texte                    la déclaration en texte libre
#   produit, garantie        contexte connu du dossier (HAB ou AUTO, garantie concernée)
#   clause_id                clause qui s'applique : la réponse attendue du retrieval
#   decision                 couvert / exclu / a_verifier : la réponse attendue de la décision
#   priorite                 haute / moyenne / basse
#   montant_eur, delai_jours montant déclaré et délai de déclaration (vides si non mentionnés)
#   flag_verif               1 si le dossier doit être revu par un humain
rows <- rows[, c("claim_id", "split", "texte", "produit", "garantie", "clause_id", "decision", "priorite", "montant_eur", "delai_jours", "flag_verif")]
write.csv(rows, file.path(ROOT, "data", "claims.csv"), row.names = FALSE, na = "", fileEncoding = "UTF-8")

# Récapitulatif affiché à la fin : « 34 clauses, 438 déclarations (dev=176, test=262) ».
cat(sprintf("%d clauses, %d déclarations (dev=%d, test=%d)\n", length(clauses), nrow(rows), sum(rows$split == "dev"), sum(rows$split == "test")))
