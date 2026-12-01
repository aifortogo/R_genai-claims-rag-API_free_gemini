# Test sans clé : le spécifie de sortie structurée se construit et le client signale proprement l'absence de clé.
.f <- sub("^--file=", "", grep("^--file=.+", commandArgs(FALSE), value = TRUE))
.rdir <- if (length(.f)) dirname(.f[1]) else if (file.exists("R/rag.R")) "R" else "."
source(file.path(.rdir, "rag.R")); source(file.path(.rdir, "llm_ellmer.R"))
stopifnot(inherits(claim_type, "ellmer::TypeObject") || is.object(claim_type))
res <- tryCatch({ Sys.unsetenv("ANTHROPIC_API_KEY"); claude_llm()("test", data.frame(clause_id = "X", garantie = "g", type = "couverture", titre = "t"), list()) },
                error = function(e) conditionMessage(e))
cat("type de sortie structurée : OK\nappel sans clé ->", substr(res, 1, 120), "\n")
