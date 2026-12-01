# Vrai LLM en R via {ellmer} (sortie structurée, retries auto sur 503/429/timeouts, et sauvegarde progressive).
suppressPackageStartupMessages(library(ellmer))

claim_type <- type_object(
  "Analyse d'une déclaration de sinistre à partir des clauses fournies, et d'elles seules.",
  garantie = type_string("Identifiant de garantie, repris de la clause retenue"),
  decision = type_enum(c("couvert", "exclu", "a_verifier"), "Décision de couverture ; a_verifier si les clauses ne permettent pas de conclure"),
  clause_citee = type_string("Identifiant EXACT d'une clause fournie"),
  priorite = type_enum(c("haute", "moyenne", "basse")),
  montant_eur = type_number("Montant déclaré en euros", required = FALSE),
  delai_jours = type_number("Délai de déclaration en jours", required = FALSE),
  flag_verif = type_integer("1 si le dossier doit être revu par un humain, sinon 0")
)

gemini_llm <- function(model = Sys.getenv("GEMINI_MODEL", unset = "gemini-flash-lite-latest"), max_retries = 5) {
  force(model)
  force(max_retries)
  
  function(claim, hits, fields) {
    chat <- chat_google_gemini(
      model = model, 
      system_prompt = "Tu es un gestionnaire sinistres. Réponds uniquement à partir des clauses fournies."
    )
    ctx <- paste(sprintf("[%s] (%s, %s) %s", hits$clause_id, hits$garantie, hits$type, hits$titre), collapse = "\n")
    prompt <- paste0("CLAUSES :\n", ctx, "\n\nDÉCLARATION :\n", claim)
    
    # Boucle de retry automatique (503, 429, ou timeout réseau)
    out <- NULL
    for (attempt in seq_len(max_retries)) {
      out <- tryCatch(
        chat$chat_structured(prompt, type = claim_type),
        error = function(e) {
          msg <- conditionMessage(e)
          is_transient <- grepl("503|429|Service Unavailable|high demand|Too Many Requests|Resource has been exhausted|Timeout|timed out|Failed to perform HTTP request", msg, ignore.case = TRUE)
          if (is_transient && attempt < max_retries) {
            wait_sec <- 10 * (2 ^ (attempt - 1))
            message(sprintf("  -> Erreur temporaire/timeout (tentative %d/%d). Nouvelle tentative dans %ds...", attempt, max_retries, wait_sec))
            Sys.sleep(wait_sec)
            return(NULL)
          } else {
            stop(e)
          }
        }
      )
      if (!is.null(out)) break
    }
    
    # Garde-fou anti-hallucination
    if (!(out$clause_citee %in% hits$clause_id)) { 
      out$clause_citee <- hits$clause_id
      out$decision <- "a_verifier"
      out$flag_verif <- 1L 
    }
    out
  }
}

run_pipeline_llm <- function(ix, claims, llm = gemini_llm(), k = 5, sleep_sec = 4, checkpoint_file = "preds_checkpoint.rds") {
  n <- nrow(claims)
  
  done_df <- if (!is.null(checkpoint_file) && file.exists(checkpoint_file)) readRDS(checkpoint_file) else NULL
  done_ids <- if (!is.null(done_df)) done_df$claim_id else character(0)
  
  if (length(done_ids) > 0) {
    message(sprintf("Reprise détectée : %d/%d sinistres déjà traités.", sum(claims$claim_id %in% done_ids), n))
  }
  
  for (i in seq_len(n)) {
    cid <- claims$claim_id[i]
    if (cid %in% done_ids) next
    
    if (i > 1 && sleep_sec > 0) Sys.sleep(sleep_sec)
    message(sprintf("[%d/%d] Traitement du sinistre %s...", i, n, cid))
    
    r <- search(ix, clean_query(claims$texte[i]), "rrf", product = claims$produit[i])
    top <- r$order[seq_len(k)]
    out <- llm(claims$texte[i], ix$cl[top, ], extract_fields(claims$texte[i]))
    
    row_df <- data.frame(
      claim_id = cid, 
      pred_garantie = out$garantie, 
      pred_decision = out$decision, 
      pred_clause = out$clause_citee,
      pred_priorite = out$priorite, 
      pred_montant = out$montant_eur %||% NA_real_, 
      pred_delai = out$delai_jours %||% NA_real_,
      pred_flag = out$flag_verif, 
      top3 = paste(ix$clause_ids[top[1:3]], collapse = ";"),
      stringsAsFactors = FALSE
    )
    
    done_df <- rbind(done_df, row_df)
    if (!is.null(checkpoint_file)) saveRDS(done_df, checkpoint_file)
  }
  
  done_df
}
