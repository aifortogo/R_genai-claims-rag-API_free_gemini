setwd("E:/data/Projects/Gen_AI_business_case_with_RAG/Triage_et_extraction_de_sinistre/genai-claims-rag/R_genai-claims-rag-API-free")     # the project folder
library(curl)
h <- new_handle(username = Sys.getenv("MAIL_USER"), password = Sys.getenv("MAIL_PASS"),
                use_ssl = 3L, customrequest = "UID SEARCH UNSEEN")
rawToChar(curl_fetch_memory(Sys.getenv("IMAP_URL"), h)$content)
# "* SEARCH 12 13"  -> IMAP works (an empty list is fine)

send_mail(Sys.getenv("MAIL_USER"), "your.own@address.com",
          "Subject: SMTP test\r\n\r\nIt works.", smtp_server = Sys.getenv("SMTP_URL"),
          username = Sys.getenv("MAIL_USER"), password = Sys.getenv("MAIL_PASS"))
