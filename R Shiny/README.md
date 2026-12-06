# Midday Tips — R Shiny app with RAG (Step 3)

## Files
| File | What it does |
|---|---|
| `00_prepare_app_data.R` | Re-runs the `TaxiTipping_2012.Rmd` pipeline (import, clean, insights, `lm` model) and saves small results to `data/app_data.rds`. ~5 min. |
| `01_build_knowledge_base.R` | Writes the RAG knowledge base (`knowledge_base/*.md`), pulling every number from `app_data.rds`. |
| `02_evaluate_rag.R` | Scores the RAG feature (Hit Rate@3, MRR, key-fact recall, faithfulness, refusal rate, latency) and compares TF-IDF vs MiniLM vs hybrid search. Printed to the console; not shown in the app. ~4 min, needs Ollama. |
| `R/rag.R` | The RAG pipeline: an R port of `Armstrong_Unit12_FLS.ipynb` (read, chunk, embed, flat L2 index, top-k = 3, generate). |
| `R/rag_eval.R` | Evaluation metrics: Hit Rate@k, MRR, key-fact recall, faithfulness, out-of-scope refusal, latency. |
| `app.R` | The dashboard: Overview, Insights (3 insights + Explore filters), Model (tip meter + checks), Ask the analysis (RAG). |
| `www/styles.css` | Visual design. |

## Run order (from this folder)
```r
setwd(".../Project 2/R Shiny")
source("00_prepare_app_data.R")
source("01_build_knowledge_base.R")
source("02_evaluate_rag.R")   # optional; results already saved
shiny::runApp()
```

For written answers, start the local LLM first in a terminal with `ollama serve` (model `llama3.1:8b`).
Without it, the app still works and returns the retrieved passages, like Part 1 of the class notebook.

Search is hybrid: 50% TF-IDF + 50% all-MiniLM-L6-v2 (the Unit 12 model, `ollama pull all-minilm`). It beat either method alone on the test set and on 10 held-out reworded questions. Without all-minilm the app falls back to TF-IDF only.
