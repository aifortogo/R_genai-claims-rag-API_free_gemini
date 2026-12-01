usethis::edit_r_environ()
GEMINI_API_KEY="AIzaSyACrw5nA7GhlgcIcX3P-ELPaVRHJ8-4akY"

# Inside R/llm_ellmer.R
chat <- ellmer::chat_google_gemini(
  model = "gemini-2.5-flash", # Fast, accurate, and supports structured output on the free tier
  system_prompt = your_existing_system_prompt # Keep whatever system prompt you already have
)
claims[claims$split == "test", ]
# Add a 4-second pause between calls (keeps you safely under 15 requests/minute)
Sys.sleep(4)


# Reload your updated function
source("llm_ellmer.R")

# Run the pipeline on the test split
preds <- run_pipeline_llm(ix, claims[claims$split == "test", ], k = 5)
