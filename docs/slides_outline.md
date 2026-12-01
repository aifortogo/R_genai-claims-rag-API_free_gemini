# Trame de slides (9 slides) — « Triage de sinistres par RAG, en R »

1. **Problème & enjeu** — Des gestionnaires lisent chaque déclaration et cherchent la clause applicable. Objectif : accélérer sans perdre la traçabilité. (Hypothèses métier à citer comme telles.)
2. **Solution** — Schéma : déclaration → nettoyage + filtre produit → retrieval (BM25 + TF-IDF + RRF) → génération structurée avec clause citée → seuil de confiance → humain ou automatique. Tout en R : base R + `ggplot2`, `nnet`, `ellmer` pour le LLM.
3. **Données & protocole** — 34 clauses, 438 déclarations synthétiques ; dev 176 / test 262 ; baseline et seuil réglés sur dev uniquement.
4. **Ce qui a amélioré le retrieval** — `fig1_retrieval_ablation.png` : recall@1 49 % → 60 %, recall@5 94 %. Message : le bruit administratif et la confusion entre produits étaient les vrais problèmes.
5. **RAG vs baseline supervisée** — `fig2_decision_accuracy.png` : 76 % vs 91 %. Message honnête : sur des données gabarits, un modèle entraîné gagne ; le RAG n'exige aucun label, cite ses sources et suit une clause modifiée sans réentraînement.
6. **Automatiser avec garde-fou** — `fig3_selective_prediction.png` : 63 % automatisés mais 85 % d'exactitude, sous la cible de 90 %. Message : le seuil réglé sur dev ne s'est pas transféré ; on le recalibre avec marge avant toute mise en production.
7. **Du prototype à un vrai LLM** — adaptateur `ellmer` à sortie structurée et garde-fou anti-citation inventée ; mesure sur le même jeu de test = prochaine étape.
8. **Business case (illustratif)** — `roi.csv` : gain net annuel de 52 k€ à 139 k€ selon le scénario, retour en 8 à 21 mois ; scénario « mesuré » à 88 k€ et 12 mois. Hypothèses affichées sur la slide.
9. **Limites & suite** — LLM simulé, données synthétiques, retrieval lexical. Suite : vrai LLM sur le top-5, embeddings + re-ranker (`ragnar`), calibration du seuil, test sur de vraies conditions générales.

**Questions probables** : pourquoi BM25 + TF-IDF ? (rapide, interprétable, sans GPU) · comment mesurer les hallucinations ? (citation exacte, citation ∈ top-k, garde-fou) · pourquoi le supervisé gagne ? (données gabarits, labels disponibles) · quand le RAG gagne-t-il ? (clauses qui changent, peu de labels, besoin d'audit) · pourquoi le seuil a échoué sur test ? (peu de dossiers dev, seuil au bord de la cible).
