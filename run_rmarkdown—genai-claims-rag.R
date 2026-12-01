


# check for installed packages and install them if they are not installed


rm(list = ls())
library("viridisLite")
#library("viridis")
library('versions')
library("data.table")
library("stringr")
library("ggplot2")
library("rmarkdown")
library("pander")
library("knitr")
library("caret") 
library("tidyr")
library("gridExtra")
library("grid")
library("VIF")
require("cvTools")
require("marmap")
library("htmltools")
library("vembedr")



htmlFileName <- "Claims_genai-rag_en_gemini_en.html"
rmarkdown::render('E:/data/Projects/Gen_AI_business_case_with_RAG/Triage_et_extraction_de_sinistre/genai-claims-rag/R_genai-claims-rag-API_free_gemini/genai-claims-rag_en_gemini.Rmd',  
                  encoding = 'UTF-8',
                  output_file=htmlFileName,
                  output_dir="E:/data/Projects/Gen_AI_business_case_with_RAG/Triage_et_extraction_de_sinistre/genai-claims-rag/R_genai-claims-rag-API_free_gemini/Data_Out/")


