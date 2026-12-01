usethis::proj_activate("E:/data/Projects/Gen_AI_business_case_with_RAG/Triage_et_extraction_de_sinistre/genai-claims-rag/R_genai-claims-rag-API_free_gemini/")

usethis::proj_get()   # check you are in the right folder

#3. Initialise Git and commit
usethis::use_git()    # accept the first commit

#4. Check which GitHub account R uses
usethis::git_sitrep()

#5. Create the repo and upload everything
usethis::use_github()

#7. Finish the repo page

usethis::use_readme_md()
usethis::use_mit_license("AI for Togo")
